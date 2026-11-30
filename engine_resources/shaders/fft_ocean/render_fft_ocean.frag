#version 450
#extension GL_ARB_separate_shader_objects : enable
#extension GL_GOOGLE_include_directive : enable

#include "../common/scene_constants.glsl"
#include "../common/utility.glsl"
#include "../common/screen_space_raycast.glsl"
#include "render_fft_ocean_common.glsl"
#include "../common/shading.glsl"

layout (location = 0) in VERTEX_OUTPUT vs_output;

layout (location = 0) out vec4 fs_output;
layout (location = 1) out vec2 outVelocity;

void main()
{
    vec2 uv = vs_output.uvs.xy;
    vec2 screen_texcoord = (vs_output.proj_pos.xy / vs_output.proj_pos.w) * 0.5 + 0.5;
    vec2 clamped_screen_uv = clamp(screen_texcoord, vec2(0.001), vec2(0.999));
    float screen_fade = pow(vs_output.screen_fade, 100.0f);
    vec3 relative_pos = vs_output.relative_pos;
    vec3 world_pos = relative_pos + view_constants.CAMERA_POSITION.xyz;
    float dist = length(relative_pos);
    vec3 eye_vector = (0.0 < dist) ? (relative_pos / dist) : vec3(0.0, 1.0, 0.0);
    float vertex_noise = vs_output.vertex_noise;
    bool isUnderWater = view_constants.CAMERA_POSITION.y < scene_constants.SEA_HEIGHT;
    int ocean_quality = pushConstant._ocean_quality;

    // Write exact ocean surface motion vector to SceneVelocity (matches render_gbuffer, eliminates TAA/motion-blur ghosting)
    if (vs_output.proj_pos_prev.w > 1e-5)
    {
        vec2 curr_ndc = vs_output.proj_pos.xy / vs_output.proj_pos.w;
        vec2 prev_ndc = vs_output.proj_pos_prev.xy / vs_output.proj_pos_prev.w;
        outVelocity = (curr_ndc - prev_ndc) * 0.5 - view_constants.JITTER_DELTA;
    }
    else
    {
        outVelocity = vec2(2.0, 2.0);
    }

    // Reconstruct exact 3D opaque seabed position from SceneDepth (HierarchicalMinZ mip 0)
    float device_depth = textureLod(texture_depth, clamped_screen_uv, 0.0).x;
    bool has_scene_depth = device_depth > 0.0;
    vec3 scene_relative_pos = has_scene_depth
        ? relative_world_from_device_depth(
            view_constants.INV_VIEW_ORIGIN_PROJECTION_JITTER,
            clamped_screen_uv,
            device_depth
        ).xyz
        : (eye_vector * (dist + OCEAN_DEEP_WATER_DEPTH));
    float scene_dist = has_scene_depth ? length(scene_relative_pos) : (dist + OCEAN_DEEP_WATER_DEPTH);
    float ray_depth_unrefracted = has_scene_depth ? max(0.0, scene_dist - dist) : OCEAN_DEEP_WATER_DEPTH;
    float vertical_depth_unrefracted = has_scene_depth
        ? max(0.0, world_pos.y - (scene_relative_pos.y + view_constants.CAMERA_POSITION.y))
        : OCEAN_DEEP_WATER_DEPTH;

    vec3 sun_irradiance = vs_output.sun_irradiance;
    vec3 sky_irradiance = vs_output.sky_irradiance;

    // Depth-attenuated FFT wave slopes (quality-scaled cascade count & distance culling on finest ripples)
    float frag_atten_depth = isUnderWater ? OCEAN_ATTEN_MAX_DEPTH : min(vertical_depth_unrefracted, OCEAN_ATTEN_MAX_DEPTH);
    vec4 slope_atten = compute_wave_depth_attenuation(frag_atten_depth);
    slope_atten.w = mix(0.20, 1.0, slope_atten.w);

    vec2 slopes = vec2(0.0);
    if (ocean_quality >= OCEAN_QUALITY_HIGH)
    {
        slopes += texture(fftWavesSampler, vec3(uv / pushConstant._simulation_size.x, 1.0)).xy * slope_atten.x;
    }
    slopes += texture(fftWavesSampler, vec3(uv / pushConstant._simulation_size.y, 1.0)).zw * slope_atten.y;
    slopes += texture(fftWavesSampler, vec3(uv / pushConstant._simulation_size.z, 2.0)).xy * slope_atten.z;
    if (dist < 90.0)
    {
        slopes += texture(fftWavesSampler, vec3(uv / pushConstant._simulation_size.w, 2.0)).zw * slope_atten.w;
    }

    const vec3 V_raw = -eye_vector;
    // Mirror V vertically when viewing the underside of the ocean so lighting, Fresnel, and sky reflections match above-water
    const vec3 V = isUnderWater ? vec3(V_raw.x, abs(V_raw.y), V_raw.z) : V_raw;
    const vec3 vertex_normal = normalize(vs_output.vertex_normal);
    const vec3 N = normalize(vec3(-slopes.x, 1.0, -slopes.y) + vertex_normal * 0.15);
    const vec3 smooth_normal = normalize(vec3(-slopes.x * 0.5, 1.0, -slopes.y * 0.5) + vertex_normal * 0.35);
    const vec3 L = -light_data.LIGHT_DIRECTION.xyz;
    const vec3 H = normalize(V + L);
    const float NoL = dot(N, L);
    const float clampled_NoL = clamp(NoL, 0.0, 1.0);
    const float NoV = clamp(dot(N, V), 0.001, 1.0);
    const float NoH = clamp(dot(N, H), 0.001, 1.0);
    const float VoH = clamp(dot(H, V), 0.001, 1.0);
    // Incident view ray is -V; clamp upward slightly to avoid sampling below-horizon probe artifacts
    vec3 R = reflect(-V, N);
    vec3 smoothR = reflect(-V, smooth_normal);
    R = normalize(vec3(R.x, max(R.y, 0.02), R.z));
    smoothR = normalize(vec3(smoothR.x, max(smoothR.y, 0.02), smoothR.z));

    // Deep-water early-out: skip refraction depth/scene fetches when seabed transmittance is negligible
    const float REFRACT_CUTOFF_DIST = 26.0;
    const bool needs_refraction = isUnderWater || (has_scene_depth && ray_depth_unrefracted < REFRACT_CUTOFF_DIST);
    vec2 final_refract_uv = clamped_screen_uv;
    float optical_depth = ray_depth_unrefracted;
    float vertical_depth = vertical_depth_unrefracted;
    vec3 ground_pos = scene_relative_pos + view_constants.CAMERA_POSITION.xyz;

    if (needs_refraction)
    {
        float refract_strength = isUnderWater
            ? (0.025 / (1.0 + dist * 0.03))
            : (0.022 * smoothstep(0.05, 1.2, ray_depth_unrefracted) / (1.0 + dist * 0.035));
        vec2 refracted_screen_uv = clamp(clamped_screen_uv + N.xz * refract_strength, vec2(0.001), vec2(0.999));
        float refracted_device_depth = textureLod(texture_depth, refracted_screen_uv, 0.0).x;
        bool has_refracted_depth = refracted_device_depth > 0.0;
        vec3 refracted_scene_rel = has_refracted_depth
            ? relative_world_from_device_depth(
                view_constants.INV_VIEW_ORIGIN_PROJECTION_JITTER,
                refracted_screen_uv,
                refracted_device_depth
            ).xyz
            : (eye_vector * (dist + OCEAN_DEEP_WATER_DEPTH));
        float refracted_scene_dist = has_refracted_depth ? length(refracted_scene_rel) : (dist + OCEAN_DEEP_WATER_DEPTH);

        if (refracted_scene_dist > dist && has_refracted_depth)
        {
            final_refract_uv = refracted_screen_uv;
            optical_depth = max(0.0, refracted_scene_dist - dist);
            vertical_depth = max(0.0, world_pos.y - (refracted_scene_rel.y + view_constants.CAMERA_POSITION.y));
            ground_pos = refracted_scene_rel + view_constants.CAMERA_POSITION.xyz;
        }
    }

    // Per-pixel CSM/PCSS ocean surface shadow (follows RenderShadow option, skipped at night)
    const ivec2 screen_pos = ivec2(gl_FragCoord.xy);
    const float ocean_linear_depth = device_depth_to_linear_depth(
        view_constants.NEAR_FAR.x,
        view_constants.NEAR_FAR.y,
        clamp(gl_FragCoord.z, 0.0, 1.0)
    );
    const float sun_horizon_fade = smoothstep(0.0, 0.05, L.y);
    const bool enable_ocean_shadow = ((scene_constants.RENDER_OPTION & RenderOption_RenderShadow) != 0u)
        && (light_data.CSM_CASCADE_COUNT_ACTIVE > 0)
        && (L.y > 0.0);
    float raw_shadow_factor = 1.0;
    if (enable_ocean_shadow)
    {
        if (ocean_quality >= OCEAN_QUALITY_HIGH && ((scene_constants.RENDER_OPTION & RenderOption_RenderPCSS) != 0u))
        {
            raw_shadow_factor = get_shadow_factor_pcss_csm(
                scene_constants.TIME,
                screen_pos,
                world_pos,
                ocean_linear_depth,
                light_data,
                light_data.SHADOW_SAMPLES,
                SHADOW_BIAS,
                texture_shadow
            );
        }
        else
        {
            int ocean_shadow_samples = (ocean_quality <= OCEAN_QUALITY_LOW)
                ? 4
                : min(light_data.SHADOW_SAMPLES, (ocean_quality == OCEAN_QUALITY_MEDIUM) ? 8 : light_data.SHADOW_SAMPLES);
            raw_shadow_factor = get_shadow_factor_csm(
                scene_constants.TIME,
                screen_pos,
                world_pos,
                ocean_linear_depth,
                light_data,
                ocean_shadow_samples,
                SHADOW_BIAS,
                texture_shadow
            );
        }
    }

    // Direct sun & weather-aware sky lighting (consistent with composite_gbuffer / shading.glsl)
    float shadow_factor = saturate(raw_shadow_factor) * sun_horizon_fade;
    float sky_weather_scale = clamp(get_luminance(light_data.LIGHT_COLOR.xyz) / 1.2, 0.35, 1.0);
    float cloud_sky_dim = mix(1.0, 0.55, smoothstep(0.55, 1.0, atmosphere_constants.cloud_coverage));
    vec3 effective_sky_irradiance = sky_irradiance * min(sky_weather_scale, cloud_sky_dim);
    vec3 direct_sun_color = light_data.LIGHT_COLOR.xyz * sun_irradiance * sun_horizon_fade * shadow_factor;

    // Depth-based water volume scattering color (converges smoothly to deep ocean by ~5m)
    const vec3 shallow_scatter_color = vec3(0.008, 0.052, 0.062);
    const vec3 mid_scatter_color     = vec3(0.004, 0.028, 0.048);
    const vec3 deep_scatter_color    = vec3(0.002, 0.014, 0.036);

    float color_depth = isUnderWater ? dist : vertical_depth;
    float shallow_to_mid = saturate(1.0 - exp(-color_depth * 0.65));
    float mid_to_deep = saturate(1.0 - exp(-max(0.0, color_depth - 1.5) * 0.35));
    vec3 water_volume_color = mix(shallow_scatter_color, mid_scatter_color, shallow_to_mid);
    water_volume_color = mix(water_volume_color, deep_scatter_color, mid_to_deep);
    water_volume_color = mix(water_volume_color, deep_scatter_color, saturate(1.0 - exp(-dist * 0.012)) * 0.55);

    // Physical Beer-Lambert spectral absorption (clear in 0..1.5m shallows, deep ocean blue-teal offshore)
    const vec3 absorption_coeff = vec3(0.32, 0.11, 0.065);
    float absorption_dist = isUnderWater ? dist : optical_depth;
    float cutoff_fade = isUnderWater ? 1.0 : smoothstep(REFRACT_CUTOFF_DIST, REFRACT_CUTOFF_DIST - 8.0, absorption_dist);
    vec3 transmittance = needs_refraction
        ? exp(-absorption_coeff * absorption_dist) * cutoff_fade
        : vec3(0.0);

    // Refracted seabed (above water) or refracted sky/terrain (underwater looking up)
    vec3 under_water_color = vec3(0.0);
    if (needs_refraction)
    {
        if (isUnderWater && !has_scene_depth)
        {
            // Sky pixels are not yet rendered into SceneColor before render_atmosphere; sample sky probe directly
            vec3 sky_refract_dir = normalize(eye_vector + vec3(N.x, 0.0, N.z) * 0.15);
            under_water_color = textureLod(texture_probe, sky_refract_dir, 0.0).xyz;
        }
        else
        {
            under_water_color = textureLod(texture_scene, final_refract_uv, 0.0).xyz;
        }

        const bool enable_caustics = ((scene_constants.RENDER_OPTION & RenderOption_RenderOceanCaustics) != 0u);
        if (enable_caustics && !isUnderWater && has_scene_depth)
        {
            float caustic_depth_fade = smoothstep(0.15, 0.75, vertical_depth) * exp(-max(0.0, vertical_depth - 0.5) * 0.45);
            if (caustic_depth_fade > 0.001 && shadow_factor > 0.001)
            {
                vec3 caustic_uv = vec3((ground_pos - L * vertical_depth).xz * 0.30 + N.xz * 0.20, scene_constants.TIME * 0.55);
                vec3 caustic_pattern;
                if (ocean_quality >= OCEAN_QUALITY_HIGH)
                {
                    const float chroma_sep = 0.0015;
                    caustic_pattern.r = texture(texture_caustic, caustic_uv + vec3(0.0, chroma_sep, 0.0)).r;
                    caustic_pattern.g = texture(texture_caustic, caustic_uv + vec3(chroma_sep, 0.0, 0.0)).g;
                    caustic_pattern.b = texture(texture_caustic, caustic_uv - vec3(chroma_sep, chroma_sep, 0.0)).b;
                }
                else
                {
                    caustic_pattern = vec3(texture(texture_caustic, caustic_uv).r);
                }
                vec3 caustic_boost = caustic_pattern * (caustic_depth_fade * shadow_factor * screen_fade * 0.75);
                under_water_color *= (vec3(1.0) + caustic_boost);
            }
        }
    }

    // Subtle shoreline contact foam (0.02..0.28m) + deep-water breaking crest whitecaps
    float foam_amount = 0.0;
    const vec3 foam_albedo = vec3(0.62, 0.68, 0.72);
    if (!isUnderWater)
    {
        float shore_pulse = sin(pushConstant._t * 1.3 + vertex_noise * 8.0) * 0.035;
        float shore_foam_mask = (1.0 - smoothstep(0.03, 0.28, vertical_depth + shore_pulse))
            * smoothstep(0.01, 0.05, vertical_depth);

        float wave_height_norm = saturate((vs_output.wave_offset.y - 0.18) * 1.8);
        float wave_steepness = saturate((1.0 - N.y) * 3.5);
        float white_cap = saturate(
            pow(wave_height_norm * 0.7 + wave_steepness * 0.5, 4.0)
            * pushConstant._simulation_wind
            * smoothstep(2.5, 7.0, vertical_depth)
        );

        float foam_mask = saturate(shore_foam_mask * 0.45 + white_cap * 0.75);
        if (foam_mask > 0.001)
        {
            vec2 foam_uv1 = uv * 0.28 + vec2(pushConstant._t * 0.02, -pushConstant._t * 0.015) + vertex_noise * 0.18;
            vec2 foam_uv2 = uv * -0.11 + vec2(-pushConstant._t * 0.012, pushConstant._t * 0.018) + vertex_noise * 0.25;
            float foam_tex = 0.5 * (
                pow(texture(texture_foam, foam_uv1).x, 2.2)
                + pow(texture(texture_foam, foam_uv2).x, 2.2)
            );
            float foam_threshold = mix(0.65, 0.20, foam_mask);
            foam_amount = saturate((foam_tex - foam_threshold) / max(1.0 - foam_threshold, 0.08)) * foam_mask;
        }
    }

    // Physical water Fresnel (IOR = 1.333 -> F0 = 0.02) and glossy roughness
    const vec3 F0 = vec3(0.02);
    float fresnel = fresnelSchlick(clamp(dot(smooth_normal, V), 0.0, 1.0), F0).x;
    float water_roughness = mix(0.04, 0.16, saturate(dist / 250.0));
    float surface_roughness = mix(water_roughness, 0.75, foam_amount);

    // Optional Ocean Screen-Space Reflections (follows global RenderSSR option, HiZ raycast)
    vec4 scene_reflect_color = vec4(0.0);
    const bool enable_ocean_ssr = !isUnderWater
        && ((scene_constants.RENDER_OPTION & RenderOption_RenderSSR) != 0u)
        && (foam_amount < 0.85)
        && (dist < 140.0);
    if (enable_ocean_ssr)
    {
        int ssr_steps = (ocean_quality >= OCEAN_QUALITY_ULTRA)
            ? 28
            : ((ocean_quality >= OCEAN_QUALITY_HIGH) ? 16 : ((ocean_quality == OCEAN_QUALITY_MEDIUM) ? 12 : 8));
        float step_offset = fract(interleaved_gradient_noise(screen_pos) + float(scene_constants.ELAPSED_FRAME & 15u) * 0.61803398875) - 0.5;
        vec4 hit_uvz_time = RayCast(
            texture_depth,
            view_constants.VIEW_ORIGIN,
            view_constants.PROJECTION_JITTER,
            relative_pos + vec3(0.0, 0.06, 0.0),
            smoothR,
            surface_roughness,
            0.001,
            max(ocean_linear_depth * 0.02, 0.08),
            ssr_steps,
            step_offset
        );
        if (hit_uvz_time.w < 1.0)
        {
            vec2 hit_uv = hit_uvz_time.xy;
            if (hit_uv.x > 0.001 && hit_uv.x < 0.999 && hit_uv.y > 0.001 && hit_uv.y < 0.999)
            {
                float hit_depth = textureLod(texture_depth, hit_uv, 0.0).x;
                if (hit_depth > 0.0)
                {
                    vec3 hit_rel_pos = relative_world_from_device_depth(
                        view_constants.INV_VIEW_ORIGIN_PROJECTION_JITTER,
                        hit_uv,
                        hit_depth
                    ).xyz;
                    float hit_world_y = hit_rel_pos.y + view_constants.CAMERA_POSITION.y;
                    if (hit_world_y >= world_pos.y - 0.15)
                    {
                        vec2 hit_ndc = hit_uv * 2.0 - 1.0;
                        vec2 edge_vignette = clamp((abs(hit_ndc) - 0.75) / 0.25, 0.0, 1.0);
                        float edge_fade = saturate(1.0 - length(edge_vignette));
                        float dist_fade = smoothstep(140.0, 90.0, dist);
                        float ray_fade = smoothstep(0.0, 0.06, smoothR.y);
                        float ssr_weight = edge_fade * dist_fade * ray_fade * (1.0 - foam_amount);
                        vec3 hit_color = max(textureLod(texture_scene, hit_uv, 0.0).xyz, vec3(0.0));
                        scene_reflect_color = vec4(hit_color, ssr_weight);
                    }
                }
            }
        }
    }

    vec3 diffuse_light = vec3(0.0);
    vec3 specular_light = vec3(0.0);
    const float sky_visibility = 1.0;

    // Mask out stylized shadow tint & character rim light so water shadows and horizon reflections stay natural
    uint ocean_render_option = scene_constants.RENDER_OPTION & ~(RenderOption_RenderShadowTint | RenderOption_RenderRimLight);

    apply_image_based_lighting(
        ocean_render_option,
        texture_probe,
        scene_reflect_color,
        vec4(0.0),
        effective_sky_irradiance,
        water_volume_color,
        shadow_factor,
        NoL,
        1.0,
        sky_visibility,
        surface_roughness,
        F0,
        L,
        N,
        N,
        smoothR,
        NoV,
        diffuse_light,
        specular_light
    );

    // Moon Light
    float night_factor = smoothstep(0.15, -0.1, L.y);
    if (night_factor > 0.0)
    {
        vec3 moon_light_dir = -L;
        const float moon_NoL = max(0.0, dot(N, moon_light_dir));
        const vec3 moon_H = normalize(V + moon_light_dir);
        const float moon_NoH = clamp(dot(N, moon_H), 0.001, 1.0);
        const float moon_VoH = clamp(dot(moon_H, V), 0.001, 1.0);
        const vec3 moon_F = fresnelSchlick(moon_VoH, F0);
        diffuse_light += (moon_NoL * 0.5 + 0.15) * scene_constants.MOON_LIGHT_COLOR * night_factor;
        specular_light += cooktorrance_specular(moon_F, moon_NoL, NoV, moon_NoH, surface_roughness)
            * moon_NoL * scene_constants.MOON_LIGHT_COLOR * night_factor * 0.6;
    }

    // Direct Sun Light
    {
        const vec3 F = fresnelSchlick(VoH, F0);
        diffuse_light += diffuse_burley(surface_roughness, NoV, clampled_NoL, VoH) * clampled_NoL * direct_sun_color;
        specular_light += cooktorrance_specular(F, clampled_NoL, NoV, NoH, surface_roughness) * clampled_NoL * direct_sun_color;
    }

    // Wave-crest Subsurface Scattering
    float sss_back = pow(saturate(dot(V, -L + N * 0.45)), 4.0);
    float sss_crest = saturate(vs_output.wave_offset.y * 1.2 + 0.25) * smoothstep(0.8, 4.5, vertical_depth);
    float sss_view = pow(1.0 - NoV, 2.0);
    float sss_factor = (sss_back * 0.8 + 0.25 * sss_view) * sss_crest;
    const vec3 sss_tint = vec3(0.015, 0.18, 0.17);
    vec3 sss_radiance = direct_sun_color * sss_tint * sss_factor * 0.65;

    // Combine refracted seabed + in-scattered water volume + surface reflection + foam
    vec3 water_body = diffuse_light * water_volume_color + sss_radiance;
    vec3 refracted_and_volume = under_water_color * transmittance + water_body * (vec3(1.0) - transmittance);
    float shallow_reflect_fade = isUnderWater ? 1.0 : smoothstep(0.0, 0.22, ray_depth_unrefracted);
    vec3 water_surface = refracted_and_volume * (1.0 - fresnel * shallow_reflect_fade) + specular_light * shallow_reflect_fade;

    vec3 foam_lit = foam_albedo * diffuse_light;
    vec3 final_ocean = mix(water_surface, foam_lit, foam_amount);

    // Smoothly dissolve the exact 0..18cm water-ground contact edge into the unrefracted seabed
    float edge_blend = (isUnderWater ? 1.0 : smoothstep(0.0, 0.18, ray_depth_unrefracted)) * screen_fade;
    if (edge_blend < 0.999)
    {
        vec3 unrefracted_scene = textureLod(texture_scene, clamped_screen_uv, 0.0).xyz;
        fs_output.xyz = mix(unrefracted_scene, final_ocean, edge_blend);
    }
    else
    {
        fs_output.xyz = final_ocean;
    }
    fs_output.w = 1.0;
}
