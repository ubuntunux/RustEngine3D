#version 450
#extension GL_ARB_separate_shader_objects : enable
#extension GL_GOOGLE_include_directive : enable

#include "../common/scene_constants.glsl"
#include "../common/utility.glsl"
#include "render_fft_ocean_common.glsl"
#include "../common/shading.glsl"

layout (location = 0) in VERTEX_OUTPUT vs_output;

layout (location = 0) out vec4 fs_output;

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

    // Depth-attenuated FFT wave slopes (mipmapped to avoid distant specular aliasing)
    float frag_atten_depth = isUnderWater ? OCEAN_ATTEN_MAX_DEPTH : min(vertical_depth_unrefracted, OCEAN_ATTEN_MAX_DEPTH);
    vec4 slope_atten = compute_wave_depth_attenuation(frag_atten_depth);
    // Keep subtle surface ripples even in very shallow water so it reads as moving liquid
    slope_atten.w = mix(0.20, 1.0, slope_atten.w);

    vec2 slopes = vec2(0.0);
    slopes += texture(fftWavesSampler, vec3(uv / pushConstant._simulation_size.x, 1.0)).xy * slope_atten.x;
    slopes += texture(fftWavesSampler, vec3(uv / pushConstant._simulation_size.y, 1.0)).zw * slope_atten.y;
    slopes += texture(fftWavesSampler, vec3(uv / pushConstant._simulation_size.z, 2.0)).xy * slope_atten.z;
    slopes += texture(fftWavesSampler, vec3(uv / pushConstant._simulation_size.w, 2.0)).zw * slope_atten.w;

    const vec3 V = -eye_vector;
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
    // Incident view ray is -V (= eye_vector); clamp upward slightly to avoid sampling below-horizon probe artifacts
    vec3 R = reflect(-V, N);
    vec3 smoothR = reflect(-V, smooth_normal);
    if (!isUnderWater)
    {
        R = normalize(vec3(R.x, max(R.y, 0.02), R.z));
        smoothR = normalize(vec3(smoothR.x, max(smoothR.y, 0.02), smoothR.z));
    }

    // Depth-scaled screen-space refraction with foreground occluder rejection
    float refract_strength = 0.025 * saturate(ray_depth_unrefracted * 0.6) / (1.0 + dist * 0.03);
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

    bool use_refracted_uv = (refracted_scene_dist > dist);
    vec2 final_refract_uv = use_refracted_uv ? refracted_screen_uv : clamped_screen_uv;
    float optical_depth = use_refracted_uv
        ? (has_refracted_depth ? max(0.0, refracted_scene_dist - dist) : OCEAN_DEEP_WATER_DEPTH)
        : ray_depth_unrefracted;
    float vertical_depth = use_refracted_uv
        ? (has_refracted_depth ? max(0.0, world_pos.y - (refracted_scene_rel.y + view_constants.CAMERA_POSITION.y)) : OCEAN_DEEP_WATER_DEPTH)
        : vertical_depth_unrefracted;
    vec3 ground_pos = (use_refracted_uv ? refracted_scene_rel : scene_relative_pos) + view_constants.CAMERA_POSITION.xyz;
    float ground_device_depth = use_refracted_uv ? refracted_device_depth : device_depth;

    // Per-pixel CSM/PCSS ocean surface shadow (matches render_shadow_ao.frag: stable gl_FragCoord.xy, view-space linear depth, SHADOW_BIAS)
    const ivec2 screen_pos = ivec2(gl_FragCoord.xy);
    const float ocean_linear_depth = device_depth_to_linear_depth(
        view_constants.NEAR_FAR.x,
        view_constants.NEAR_FAR.y,
        clamp(gl_FragCoord.z, 0.0, 1.0)
    );
    const bool enable_shadow = ((scene_constants.RENDER_OPTION & RenderOption_RenderShadow) != 0u)
        && (light_data.CSM_CASCADE_COUNT_ACTIVE > 0);
    float raw_shadow_factor = 1.0;
    if (enable_shadow)
    {
        if ((scene_constants.RENDER_OPTION & RenderOption_RenderPCSS) != 0u)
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
            raw_shadow_factor = get_shadow_factor_csm(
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
    }

    // Direct sun & weather-aware sky lighting (consistent with composite_gbuffer / shading.glsl)
    float sun_horizon_fade = smoothstep(0.0, 0.05, L.y);
    float shadow_factor = saturate(raw_shadow_factor) * sun_horizon_fade;
    float sky_weather_scale = clamp(get_luminance(light_data.LIGHT_COLOR.xyz) / 1.2, 0.35, 1.0);
    float cloud_sky_dim = mix(1.0, 0.55, smoothstep(0.55, 1.0, atmosphere_constants.cloud_coverage));
    vec3 effective_sky_irradiance = sky_irradiance * min(sky_weather_scale, cloud_sky_dim);
    vec3 direct_sun_color = light_data.LIGHT_COLOR.xyz * sun_irradiance * sun_horizon_fade * shadow_factor;

    // Depth-based water volume scattering color (shallow turquoise -> mid coastal teal -> deep sapphire ocean)
    const vec3 shallow_scatter_color = vec3(0.035, 0.20, 0.22);
    const vec3 mid_scatter_color     = vec3(0.010, 0.085, 0.135);
    const vec3 deep_scatter_color    = vec3(0.004, 0.028, 0.068);

    float shallow_to_mid = saturate(1.0 - exp(-vertical_depth * 0.35));
    float mid_to_deep = saturate(1.0 - exp(-max(0.0, vertical_depth - 2.0) * 0.14));
    vec3 water_volume_color = mix(shallow_scatter_color, mid_scatter_color, shallow_to_mid);
    water_volume_color = mix(water_volume_color, deep_scatter_color, mid_to_deep);
    water_volume_color = mix(water_volume_color, deep_scatter_color, saturate(1.0 - exp(-dist * 0.008)) * 0.45);

    // Physical Beer-Lambert spectral absorption (red absorbs fastest, blue penetrates deepest)
    const vec3 absorption_coeff = vec3(0.42, 0.14, 0.09);
    float absorption_dist = isUnderWater ? dist : optical_depth;
    vec3 transmittance = exp(-absorption_coeff * absorption_dist);

    // Refracted seabed + sunlight-only depth-gated caustics
    vec3 under_water_color = textureLod(texture_scene, final_refract_uv, 0.0).xyz;
    if (!isUnderWater && has_scene_depth)
    {
        float caustic_depth_fade = smoothstep(0.0, 0.45, vertical_depth) * exp(-vertical_depth * 0.45);
        if (caustic_depth_fade > 0.001 && sun_horizon_fade > 0.001)
        {
            float seabed_shadow = 1.0;
            if (enable_shadow && ground_device_depth > 0.0)
            {
                float ground_linear_depth = device_depth_to_linear_depth(
                    view_constants.NEAR_FAR.x,
                    view_constants.NEAR_FAR.y,
                    ground_device_depth
                );
                seabed_shadow = get_shadow_factor_csm(
                    scene_constants.TIME,
                    screen_pos,
                    ground_pos,
                    ground_linear_depth,
                    light_data,
                    max(light_data.SHADOW_SAMPLES / 2, 8),
                    SHADOW_BIAS,
                    texture_shadow
                );
            }
            vec3 caustic_uv = vec3((ground_pos - L * vertical_depth).xz * 0.28 + N.xz * 0.25, scene_constants.TIME * 0.6);
            const float chroma_sep = 0.0012;
            vec3 caustic_color;
            caustic_color.r = texture(texture_caustic, caustic_uv + vec3(0.0, chroma_sep, 0.0)).r;
            caustic_color.g = texture(texture_caustic, caustic_uv + vec3(chroma_sep, 0.0, 0.0)).g;
            caustic_color.b = texture(texture_caustic, caustic_uv - vec3(chroma_sep, chroma_sep, 0.0)).b;
            caustic_color *= light_data.LIGHT_COLOR.xyz * sun_irradiance * (seabed_shadow * sun_horizon_fade);
            caustic_color *= caustic_depth_fade * screen_fade * 0.45;
            under_water_color += caustic_color;
        }
    }

    // Shoreline contact foam + deep-water wave crest whitecaps
    float foam_amount = 0.0;
    const vec3 foam_albedo = vec3(0.85, 0.90, 0.92);
    if (!isUnderWater)
    {
        float shore_pulse = sin(pushConstant._t * 1.4 + vertex_noise * 8.0) * 0.06;
        float shore_depth = vertical_depth + shore_pulse;
        float shore_foam_mask = (1.0 - smoothstep(0.05, 0.65, shore_depth)) * smoothstep(0.0, 0.04, vertical_depth);

        float wave_height_norm = saturate((vs_output.wave_offset.y - 0.15) * 1.6);
        float wave_steepness = saturate((1.0 - N.y) * 3.5);
        float white_cap = saturate(
            pow(wave_height_norm * 0.7 + wave_steepness * 0.5, 4.0)
            * pushConstant._simulation_wind
            * smoothstep(2.0, 6.0, vertical_depth)
        );

        vec2 foam_uv1 = uv * 0.28 + vec2(pushConstant._t * 0.02, -pushConstant._t * 0.015) + vertex_noise * 0.18;
        vec2 foam_uv2 = uv * -0.11 + vec2(-pushConstant._t * 0.012, pushConstant._t * 0.018) + vertex_noise * 0.25;
        float foam_tex = 0.5 * (
            pow(texture(texture_foam, foam_uv1).x, 2.2)
            + pow(texture(texture_foam, foam_uv2).x, 2.2)
        );
        float foam_mask = saturate(shore_foam_mask * 0.85 + white_cap * 0.75);
        float foam_threshold = mix(0.65, 0.15, foam_mask);
        foam_amount = saturate((foam_tex - foam_threshold) / max(1.0 - foam_threshold, 0.05)) * foam_mask;
    }

    // Physical water Fresnel (IOR = 1.333 -> F0 = 0.02) and glossy roughness
    const vec3 F0 = vec3(0.02);
    float fresnel = fresnelSchlick(clamp(dot(smooth_normal, V), 0.0, 1.0), F0).x;
    float water_roughness = mix(0.04, 0.16, saturate(dist / 250.0));
    float surface_roughness = mix(water_roughness, 0.75, foam_amount);

    vec3 diffuse_light = vec3(0.0);
    vec3 specular_light = vec3(0.0);
    vec4 scene_reflect_color = vec4(0.0);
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

    // Wave-crest Subsurface Scattering (emerald-turquoise glow in direct sunlight)
    float sss_back = pow(saturate(dot(V, -L + N * 0.45)), 4.0);
    float sss_crest = saturate(vs_output.wave_offset.y * 1.2 + 0.25) * smoothstep(0.5, 4.0, vertical_depth);
    float sss_view = pow(1.0 - NoV, 2.0);
    float sss_factor = (sss_back * 0.8 + 0.25 * sss_view) * sss_crest;
    const vec3 sss_tint = vec3(0.05, 0.45, 0.42);
    vec3 sss_radiance = direct_sun_color * sss_tint * sss_factor * 0.75;

    // Combine refracted seabed + in-scattered water volume + surface reflection + foam
    vec3 water_body = diffuse_light * water_volume_color + sss_radiance;
    vec3 refracted_and_volume = under_water_color * transmittance + water_body * (vec3(1.0) - transmittance);
    vec3 water_surface = refracted_and_volume * (1.0 - fresnel) + specular_light;

    vec3 foam_lit = foam_albedo * diffuse_light;
    vec3 final_ocean = mix(water_surface, foam_lit, foam_amount);

    // Feather-blend the exact 0..6cm water edge into the unrefracted shoreline for a seamless transition
    float shore_edge_fade = isUnderWater ? 1.0 : smoothstep(0.0, 0.06, ray_depth_unrefracted);
    vec3 unrefracted_scene = textureLod(texture_scene, clamped_screen_uv, 0.0).xyz;
    fs_output.xyz = mix(unrefracted_scene, final_ocean, shore_edge_fade * screen_fade);
    fs_output.w = 1.0;
}
