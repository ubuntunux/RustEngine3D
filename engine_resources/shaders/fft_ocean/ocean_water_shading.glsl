#ifndef _OCEAN_WATER_SHADING_GLSL_
#define _OCEAN_WATER_SHADING_GLSL_

// Shared physical water shading core used by both infinite FFT ocean (`render_fft_ocean.frag`)
// and localized water meshes / cave pools / waterfalls (`render_water.frag`).
//
// Caller must declare/alias the following before including this header:
//   scene_constants, view_constants, light_data, point_lights, atmosphere_constants,
//   fftWavesSampler, texture_scene, texture_depth, texture_shadow, texture_probe,
//   texture_caustic, texture_foam, texture_foam_normal, ocean_ripple_data
// and include common/scene_constants.glsl, common/utility.glsl,
// common/screen_space_raycast.glsl, common/shading.glsl.

#ifndef OCEAN_CONSTANTS_DEFINED
const int OCEAN_QUALITY_LOW = 0;
const int OCEAN_QUALITY_MEDIUM = 1;
const int OCEAN_QUALITY_HIGH = 2;
const int OCEAN_QUALITY_ULTRA = 3;
const float OCEAN_ATTEN_MAX_DEPTH = 20.0;
const float OCEAN_DEEP_WATER_DEPTH = 100.0;
#endif

struct OCEAN_WATER_PARAMS
{
    vec3 world_pos;
    vec3 relative_pos;
    vec3 vertex_normal;
    vec2 sample_uv;            // world XZ for ocean/pools, scaled flowing UV for waterfalls
    vec2 waterfall_uv;         // [0..1] across width (x) and top-to-bottom (y)
    vec2 screen_uv;
    vec2 inv_viewport_size;
    float screen_fade;
    vec4 sim_sizes;
    float sim_time;
    float sim_wind;
    float wave_disp_y;
    float wave_disp_xz_len;
    float vertex_noise;
    vec3 sun_irradiance;
    vec3 sky_irradiance;
    vec3 shallow_scatter_color;
    vec3 deep_scatter_color;
    float refract_scale;
    float foam_scale;
    float wave_slope_scale;
    float rain_ripple_weight;
    float ambient_sky_floor;
    float sky_visibility;
    float waterfall_flow_speed;
    bool is_under_water;
    bool is_waterfall;
    int ocean_quality;
    uint render_option;
    bool spec_has_ripples;
    bool spec_enable_shadow;
    bool spec_enable_pcss;
    bool spec_enable_caustics;
    bool spec_enable_ssr;
};

vec4 evaluate_ocean_water_shading(const OCEAN_WATER_PARAMS p)
{
    vec2 clamped_screen_uv = clamp(p.screen_uv, vec2(0.001), vec2(0.999));
    float dist = length(p.relative_pos);
    vec3 eye_vector = (0.0 < dist) ? (p.relative_pos / dist) : vec3(0.0, 1.0, 0.0);
    const vec3 vertex_normal = normalize(p.vertex_normal);
    const ivec2 screen_pos = ivec2(gl_FragCoord.xy);
    const float ocean_linear_depth = device_depth_to_linear_depth(
        view_constants.NEAR_FAR.x,
        view_constants.NEAR_FAR.y,
        clamp(gl_FragCoord.z, 0.0, 1.0)
    );

    // Reconstruct exact 3D opaque seabed/rock position from SceneDepth (HierarchicalMinZ mip 0)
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
        ? max(0.0, p.world_pos.y - (scene_relative_pos.y + view_constants.CAMERA_POSITION.y))
        : OCEAN_DEEP_WATER_DEPTH;

    vec3 sun_irradiance = p.sun_irradiance;
    vec3 sky_irradiance = p.sky_irradiance * (0.5 + 0.5 * vertex_normal.y);

    // Flow UV offset for waterfalls; zero for horizontal ocean/pool surfaces
    float flow_t = p.sim_time * p.waterfall_flow_speed;
    vec2 uv = p.is_waterfall
        ? (p.sample_uv + vec2(0.0, -flow_t * 2.2))
        : p.sample_uv;

    // Depth-attenuated FFT wave slopes
    float frag_atten_depth = (p.is_under_water || p.is_waterfall)
        ? OCEAN_ATTEN_MAX_DEPTH
        : min(vertical_depth_unrefracted, OCEAN_ATTEN_MAX_DEPTH);
    vec4 slope_atten = vec4(
        smoothstep(3.0, 18.0, frag_atten_depth),
        smoothstep(1.2, 8.0, frag_atten_depth),
        smoothstep(0.25, 3.0, frag_atten_depth),
        mix(0.20, 1.0, smoothstep(0.02, 0.75, frag_atten_depth))
    );

    vec2 slopes = vec2(0.0);
    if (p.ocean_quality >= OCEAN_QUALITY_HIGH)
    {
        slopes += texture(fftWavesSampler, vec3(uv / p.sim_sizes.x, 1.0)).xy * slope_atten.x;
    }
    slopes += texture(fftWavesSampler, vec3(uv / p.sim_sizes.y, 1.0)).zw * slope_atten.y;
    slopes += texture(fftWavesSampler, vec3(uv / p.sim_sizes.z, 2.0)).xy * slope_atten.z;
    const float fine_ripple_cutoff = (p.ocean_quality <= OCEAN_QUALITY_LOW)
        ? 45.0
        : ((p.ocean_quality == OCEAN_QUALITY_MEDIUM) ? 75.0 : 90.0);
    if (dist < fine_ripple_cutoff)
    {
        slopes += texture(fftWavesSampler, vec3(uv / p.sim_sizes.w, 2.0)).zw * slope_atten.w;
    }
    slopes *= p.wave_slope_scale;

    // Dynamic circular water ripples & wake rings (shared across ocean and cave pools)
    float ripple_foam_mask = 0.0;
    if (p.spec_has_ripples && !p.is_under_water && !p.is_waterfall && ocean_ripple_data.RIPPLE_COUNT > 0 && dist < 80.0)
    {
        int ripple_count = min(ocean_ripple_data.RIPPLE_COUNT, MAX_OCEAN_RIPPLES);
        for (int i = 0; i < ripple_count; ++i)
        {
            vec4 r_pos_age = ocean_ripple_data.RIPPLES[i];
            vec4 r_meta = ocean_ripple_data.RIPPLE_META[i];
            float age = r_pos_age.z;
            float lifetime = max(r_pos_age.w, 0.01);
            float life = saturate(age / lifetime);
            if (life >= 1.0)
            {
                continue;
            }

            float expand_speed = r_meta.y;
            float initial_radius = r_meta.z;
            float wave_radius = initial_radius + age * expand_speed;
            float sigma = mix(0.28, 0.65, life);
            float max_reach = wave_radius + sigma * 3.0;

            vec2 delta = p.world_pos.xz - r_pos_age.xy;
            float dist_sq = dot(delta, delta);
            if (dist_sq > max_reach * max_reach || dist_sq < 1e-6)
            {
                continue;
            }

            float d = sqrt(dist_sq);
            float dr = d - wave_radius;
            float env = exp(-(dr * dr) / (2.0 * sigma * sigma));
            float birth_fade = smoothstep(0.0, 0.10, age);
            float death_fade = pow(1.0 - life, 1.35);
            float spread_atten = 1.0 / (1.0 + d * 0.32);
            float amp = env * birth_fade * death_fade * spread_atten * r_meta.x;

            float phase = dr * 8.8;
            float dh_dr = -sin(phase) * amp * 0.38;
            vec2 radial_dir = delta / d;
            slopes += radial_dir * dh_dr;

            float ring_crest = pow(saturate(cos(phase) * 0.5 + 0.5), 2.8);
            float foam_life = pow(1.0 - life, 1.75);
            ripple_foam_mask = max(ripple_foam_mask, ring_crest * env * birth_fade * foam_life * r_meta.w);
        }
    }

    // Procedural raindrop surface ripples during rainfall (two staggered world-XZ cell layers)
    if (!p.is_under_water && !p.is_waterfall && p.rain_ripple_weight > 0.001 && scene_constants.RAIN_INTENSITY > 0.01 && dist < 55.0)
    {
        float rain_weight = saturate(scene_constants.RAIN_INTENSITY) * p.rain_ripple_weight * smoothstep(55.0, 10.0, dist);
        vec2 rain_slopes = vec2(0.0);
        float rain_ring_crest = 0.0;
        const float cell_sizes[2] = float[2](0.70, 1.15);
        const float speeds[2] = float[2](1.35, 0.95);
        const vec2 offsets[2] = vec2[2](vec2(0.0, 0.0), vec2(17.3, 31.7));

        for (int layer = 0; layer < 2; ++layer)
        {
            vec2 rp = p.sample_uv / cell_sizes[layer] + offsets[layer];
            vec2 cell = floor(rp);
            vec2 f = fract(rp);
            float h1 = fract(sin(dot(cell, vec2(127.1, 311.7))) * 43758.5453);
            float h2 = fract(sin(dot(cell, vec2(269.5, 183.3))) * 43758.5453);
            float h3 = fract(sin(dot(cell, vec2(419.2, 371.9))) * 43758.5453);
            vec2 drop_center = mix(vec2(0.2), vec2(0.8), vec2(h1, h2));
            float t = fract(scene_constants.TIME * speeds[layer] + h3);
            float ring_radius = t * 0.42;
            vec2 delta = f - drop_center;
            float d = length(delta);
            if (d > 1e-4)
            {
                float dr = d - ring_radius;
                float sigma = mix(0.035, 0.065, t);
                float env = exp(-(dr * dr) / (2.0 * sigma * sigma));
                float fade = smoothstep(0.0, 0.08, t) * pow(1.0 - t, 1.4);
                float phase = dr * 48.0;
                float amp = env * fade;
                rain_slopes += (delta / d) * (-sin(phase) * amp * 0.24);
                float crest = pow(saturate(cos(phase) * 0.5 + 0.5), 3.0) * amp;
                rain_ring_crest = max(rain_ring_crest, crest);
            }
        }
        slopes += rain_slopes * rain_weight;
        ripple_foam_mask = max(ripple_foam_mask, rain_ring_crest * 0.18 * rain_weight);
    }

    const vec3 V_raw = -eye_vector;
    const vec3 V = p.is_under_water ? vec3(V_raw.x, abs(V_raw.y), V_raw.z) : V_raw;
    vec3 N;
    vec3 smooth_normal;
    if (p.is_waterfall)
    {
        // Build tangent basis around the curved waterfall normal
        vec3 ref_up = (abs(vertex_normal.y) < 0.95) ? vec3(0.0, 1.0, 0.0) : vec3(0.0, 0.0, 1.0);
        vec3 T = safe_normalize(cross(ref_up, vertex_normal));
        vec3 B = safe_normalize(cross(vertex_normal, T));
        N = safe_normalize(vertex_normal - T * (slopes.x * 1.15) - B * (slopes.y * 0.85));
        smooth_normal = safe_normalize(vertex_normal - T * (slopes.x * 0.5) - B * (slopes.y * 0.35));
    }
    else
    {
        N = normalize(vec3(-slopes.x, 1.0, -slopes.y) + vertex_normal * 0.15);
        smooth_normal = normalize(vec3(-slopes.x * 0.5, 1.0, -slopes.y * 0.5) + vertex_normal * 0.35);
    }

    const vec3 L = -light_data.LIGHT_DIRECTION.xyz;
    const vec3 H = normalize(V + L);
    const float NoL = dot(N, L);
    const float clampled_NoL = clamp(NoL, 0.0, 1.0);
    const float NoV = clamp(dot(N, V), 0.001, 1.0);
    const float NoH = clamp(dot(N, H), 0.001, 1.0);
    const float VoH = clamp(dot(H, V), 0.001, 1.0);
    vec3 smoothR = reflect(-V, smooth_normal);
    smoothR = normalize(vec3(smoothR.x, max(smoothR.y, 0.02), smoothR.z));

    // Refraction fetch against SceneColorOpaqueCopy
    const float REFRACT_CUTOFF_DIST = 26.0;
    const bool needs_refraction = p.is_under_water || p.is_waterfall || (has_scene_depth && ray_depth_unrefracted < REFRACT_CUTOFF_DIST);
    vec2 final_refract_uv = clamped_screen_uv;
    float optical_depth = ray_depth_unrefracted;
    float vertical_depth = p.is_waterfall ? max(0.35, min(ray_depth_unrefracted, 3.0)) : vertical_depth_unrefracted;
    vec3 ground_pos = scene_relative_pos + view_constants.CAMERA_POSITION.xyz;

    if (needs_refraction)
    {
        float refract_strength = p.is_under_water
            ? (0.025 / (1.0 + dist * 0.03))
            : (p.is_waterfall
                ? (0.020 / (1.0 + dist * 0.04))
                : (0.022 * smoothstep(0.05, 1.2, ray_depth_unrefracted) / (1.0 + dist * 0.035)));
        refract_strength *= p.refract_scale;
        vec2 refract_offset = p.is_waterfall ? (slopes * refract_strength * 2.2) : (N.xz * refract_strength);
        vec2 refracted_screen_uv = clamp(clamped_screen_uv + refract_offset, vec2(0.001), vec2(0.999));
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
            if (!p.is_waterfall)
            {
                vertical_depth = max(0.0, p.world_pos.y - (refracted_scene_rel.y + view_constants.CAMERA_POSITION.y));
            }
            ground_pos = refracted_scene_rel + view_constants.CAMERA_POSITION.xyz;
        }
    }

    // Per-pixel CSM/PCSS surface shadow
    const float sun_horizon_fade = smoothstep(0.0, 0.05, L.y);
    float raw_shadow_factor = 1.0;
    if (p.spec_enable_shadow && (light_data.CSM_CASCADE_COUNT_ACTIVE > 0) && (L.y > 0.0))
    {
        if (p.spec_enable_pcss)
        {
            raw_shadow_factor = get_shadow_factor_pcss_csm(
                scene_constants.TIME,
                screen_pos,
                p.world_pos,
                ocean_linear_depth,
                light_data,
                light_data.SHADOW_SAMPLES,
                SHADOW_BIAS,
                texture_shadow
            );
        }
        else if (p.ocean_quality <= OCEAN_QUALITY_LOW)
        {
            raw_shadow_factor = get_shadow_factor_csm_fast(
                p.world_pos,
                ocean_linear_depth,
                light_data,
                texture_shadow
            );
        }
        else if (p.ocean_quality == OCEAN_QUALITY_MEDIUM)
        {
            raw_shadow_factor = get_shadow_factor_csm(
                scene_constants.TIME,
                screen_pos,
                p.world_pos,
                ocean_linear_depth,
                light_data,
                4,
                SHADOW_BIAS,
                texture_shadow
            );
        }
        else
        {
            raw_shadow_factor = get_shadow_factor_csm(
                scene_constants.TIME,
                screen_pos,
                p.world_pos,
                ocean_linear_depth,
                light_data,
                light_data.SHADOW_SAMPLES,
                SHADOW_BIAS,
                texture_shadow
            );
        }
    }

    // Direct sun & weather-aware sky lighting
    float shadow_factor = saturate(raw_shadow_factor) * sun_horizon_fade;
    float sky_weather_scale = clamp(get_luminance(light_data.LIGHT_COLOR.xyz) / 1.2, p.ambient_sky_floor, 1.0);
    float cloud_sky_dim = mix(1.0, 0.55, smoothstep(0.55, 1.0, atmosphere_constants.cloud_coverage));
    vec3 effective_sky_irradiance = sky_irradiance * min(sky_weather_scale, cloud_sky_dim);
    vec3 direct_sun_color = light_data.LIGHT_COLOR.xyz * sun_irradiance * sun_horizon_fade * shadow_factor;

    // Depth-based volume scattering color (Pacific Ocean / clear spring turquoise-cobalt)
    vec3 mid_scatter_color = mix(p.shallow_scatter_color, p.deep_scatter_color, 0.55);
    vec3 abyss_scatter_color = p.deep_scatter_color * 0.72;

    float color_depth = p.is_under_water ? dist : vertical_depth;
    float shallow_to_mid = saturate(1.0 - exp(-color_depth * 0.65));
    float mid_to_deep = saturate(1.0 - exp(-max(0.0, color_depth - 1.2) * 0.42));
    float deep_to_abyss = saturate(1.0 - exp(-max(0.0, color_depth - 4.0) * 0.25));
    vec3 water_volume_color = mix(p.shallow_scatter_color, mid_scatter_color, shallow_to_mid);
    water_volume_color = mix(water_volume_color, p.deep_scatter_color, mid_to_deep);
    water_volume_color = mix(water_volume_color, abyss_scatter_color, deep_to_abyss);
    water_volume_color = mix(water_volume_color, abyss_scatter_color, saturate(1.0 - exp(-dist * 0.010)) * 0.40);

    // Physical two-way Beer-Lambert spectral absorption + refracted seabed/rock
    vec3 transmittance = vec3(0.0);
    vec3 raw_under_water_color = vec3(0.0);
    vec3 under_water_color = vec3(0.0);
    if (needs_refraction)
    {
        const vec3 absorption_coeff = vec3(0.50, 0.26, 0.11);
        float absorption_dist = p.is_under_water
            ? dist
            : (p.is_waterfall ? 0.85 : (optical_depth + vertical_depth * 0.45));
        float cutoff_fade = (p.is_under_water || p.is_waterfall)
            ? 1.0
            : smoothstep(REFRACT_CUTOFF_DIST, REFRACT_CUTOFF_DIST - 8.0, optical_depth);
        transmittance = exp(-absorption_coeff * absorption_dist) * cutoff_fade;

        if (p.is_under_water && !has_scene_depth)
        {
            vec3 sky_refract_dir = normalize(eye_vector + vec3(N.x, 0.0, N.z) * 0.15);
            raw_under_water_color = textureLod(texture_probe, sky_refract_dir, 0.0).xyz;
        }
        else
        {
            raw_under_water_color = textureLod(texture_scene, final_refract_uv, 0.0).xyz;
        }
        under_water_color = raw_under_water_color;

        if (p.spec_enable_caustics && !p.is_under_water && !p.is_waterfall && has_scene_depth)
        {
            float caustic_depth_fade = smoothstep(0.02, 0.24, vertical_depth)
                * exp(-max(0.0, vertical_depth - 0.6) * 0.36);
            if (caustic_depth_fade > 0.001)
            {
                // In caves with low direct sun, still show subtle shimmering caustics driven by ambient/point glow
                float caustic_light_gate = max(shadow_factor, saturate(p.ambient_sky_floor < 0.2 ? 0.28 : 0.0));
                if (caustic_light_gate > 0.001)
                {
                    vec2 caustic_proj = ground_pos.xz - L.xz * (vertical_depth / max(L.y, 0.25));
                    vec3 caustic_uv_a = vec3(caustic_proj * 0.26 + N.xz * 0.16, scene_constants.TIME * 0.35);
                    vec3 caustic_rgb;
                    if (p.ocean_quality >= OCEAN_QUALITY_HIGH)
                    {
                        const float chroma_sep = 0.003;
                        vec3 caustic_a;
                        caustic_a.r = texture(texture_caustic, caustic_uv_a + vec3(0.0, chroma_sep, 0.0)).r;
                        caustic_a.g = texture(texture_caustic, caustic_uv_a + vec3(chroma_sep, 0.0, 0.0)).g;
                        caustic_a.b = texture(texture_caustic, caustic_uv_a - vec3(chroma_sep, chroma_sep, 0.0)).b;

                        vec3 caustic_uv_b = vec3(
                            caustic_proj * 0.43 - N.xz * 0.12 + vec2(0.37, 0.71),
                            scene_constants.TIME * 0.27 + 0.5
                        );
                        float caustic_b = texture(texture_caustic, caustic_uv_b).r;
                        caustic_rgb = caustic_a + vec3(caustic_b) * 0.40;
                    }
                    else
                    {
                        caustic_rgb = vec3(texture(texture_caustic, caustic_uv_a).r);
                    }

                    float caustic_weight = caustic_depth_fade * caustic_light_gate * p.screen_fade;
                    vec3 sun_caustic_light = min(light_data.LIGHT_COLOR.xyz * sun_irradiance * (1.0 / PI), vec3(1.5));
                    vec3 cave_caustic_boost = (p.ambient_sky_floor < 0.2) ? (p.shallow_scatter_color * 2.2) : vec3(0.0);
                    under_water_color += (under_water_color * 1.45 + (sun_caustic_light + cave_caustic_boost) * 0.17) * caustic_rgb * caustic_weight;
                }
            }
        }
    }

    // Stylized ocean / waterfall foam using shared `texture_foam` & `texture_foam_normal`
    float foam_amount = 0.0;
    float waterfall_edge_alpha = 1.0;
    const vec3 foam_albedo = vec3(0.80, 0.85, 0.90);
    if (p.is_waterfall)
    {
        float wu = clamp(p.waterfall_uv.x, 0.0, 1.0);
        float wv = clamp(p.waterfall_uv.y, 0.0, 1.0);
        waterfall_edge_alpha = smoothstep(0.0, 0.14, wu) * smoothstep(1.0, 0.86, wu)
            * smoothstep(0.0, 0.06, wv) * smoothstep(1.0, 0.92, wv);

        // Dual downward-flowing distorted foam textures for organic aerated waterfall streaks
        vec2 dist_uv1 = vec2(wu * 2.2, wv * 1.8 - flow_t * 1.65);
        vec2 dist_uv2 = vec2(wu * 1.3 + 0.37, wv * 1.2 - flow_t * 1.15);
        vec2 f_distort = ((texture(texture_foam_normal, dist_uv1).xy * 2.0 - 1.0) * 0.65
            + (texture(texture_foam_normal, dist_uv2).xy * 2.0 - 1.0) * 0.35) * 0.065;

        vec2 wf_uv1 = vec2(wu * 2.8, wv * 1.6 - flow_t * 2.15) + f_distort;
        vec2 wf_uv2 = vec2(wu * 1.4 + 0.51, wv * 0.95 - flow_t * 1.45) + f_distort * 0.6;
        float f1 = texture(texture_foam, wf_uv1).r;
        float f2 = texture(texture_foam, wf_uv2).r;
        float streak_pattern = f1 * 0.72 + f2 * 0.28;

        // Vertical cascade streaks + frothy crest lip at top + aerated plunge burst at bottom
        float top_lip = exp(-pow(wv / 0.14, 2.0)) * 0.85;
        float mid_break = smoothstep(0.32, 0.78, streak_pattern) * 0.72;
        float plunge_burst = smoothstep(0.70, 0.96, wv) * (0.65 + 0.35 * f2);
        float center_stream = smoothstep(0.0, 0.35, wu) * smoothstep(1.0, 0.65, wu);
        foam_amount = saturate(max(max(top_lip * center_stream, mid_break), plunge_burst) * p.foam_scale);
    }
    else if (!p.is_under_water)
    {
        float swash = 0.0;
        float swash_sub = 0.0;
        bool has_swash = false;
        float shore_t = 1.0;
        float shore_opacity = 0.0;
        if (vertical_depth < 0.75)
        {
            float swash_phase = p.sim_time * 0.95 + p.vertex_noise * 5.0 + sin(p.sample_uv.x * 0.08 + p.sample_uv.y * 0.07) * 1.2;
            swash = sin(swash_phase);
            swash_sub = sin(swash_phase * 0.61 + 1.8);
            has_swash = true;
            float swash_reach = swash * 0.5 + 0.5;

            float base_shore_width = mix(0.32, 0.48, p.vertex_noise);
            float shore_width = base_shore_width * mix(0.75, 1.35, swash_reach);
            shore_t = saturate((vertical_depth - 0.01) / max(shore_width - 0.01, 0.05));
            float land_fade = smoothstep(0.005, 0.085, vertical_depth);
            float inv_shore = 1.0 - smoothstep(0.0, 1.0, shore_t);
            float sea_fade = inv_shore * sqrt(max(inv_shore, 0.0));
            shore_opacity = land_fade * sea_fade * mix(0.78, 1.0, swash_reach);
        }

        float crest_height = smoothstep(0.14, 0.36, p.wave_disp_y);
        float crest_sharpness = smoothstep(0.10, 0.42, length(slopes) + p.wave_disp_xz_len * 0.55);
        float white_cap = saturate(
            crest_height
            * crest_sharpness
            * p.sim_wind
            * smoothstep(0.8, 3.0, vertical_depth)
        );

        if (max(max(shore_opacity, white_cap), ripple_foam_mask) > 0.001)
        {
            if (!has_swash)
            {
                float swash_phase = p.sim_time * 0.95 + p.vertex_noise * 5.0 + sin(p.sample_uv.x * 0.08 + p.sample_uv.y * 0.07) * 1.2;
                swash = sin(swash_phase);
                swash_sub = sin(swash_phase * 0.61 + 1.8);
            }

            vec2 distort_uv1 = p.sample_uv * 0.14 + vec2(p.sim_time * 0.045, -p.sim_time * 0.032) * 5.0;
            vec2 normal_distort1 = texture(texture_foam_normal, distort_uv1).xy * 2.0 - 1.0;
            vec2 foam_normal_distort;
            if (p.ocean_quality <= OCEAN_QUALITY_LOW)
            {
                foam_normal_distort = normal_distort1 * 0.075;
            }
            else
            {
                vec2 distort_uv2 = p.sample_uv * 0.08 + vec2(-p.sim_time * 0.028, p.sim_time * 0.038) * 5.0;
                vec2 normal_distort2 = texture(texture_foam_normal, distort_uv2).xy * 2.0 - 1.0;
                foam_normal_distort = (normal_distort1 * 0.65 + normal_distort2 * 0.35) * 0.075;
            }

            vec2 swash_uv1 = vec2(swash * 0.14 + swash_sub * 0.05, -swash * 0.11 + swash_sub * 0.06);
            vec2 swash_uv2 = vec2(-swash * 0.09 + swash_sub * 0.08, swash * 0.10 + swash_sub * 0.05);
            vec2 foam_uv1 = p.sample_uv * 0.28 + swash_uv1 + foam_normal_distort + N.xz * 0.06;
            vec2 foam_uv2 = p.sample_uv * 0.14 + swash_uv2 + foam_normal_distort * 0.65 + p.vertex_noise * 0.25;
            float foam_cells = texture(texture_foam, foam_uv1).r;
            float foam_macro = texture(texture_foam, foam_uv2).r;
            float foam_pattern = foam_cells * 0.78 + foam_macro * 0.22;

            float shore_cutoff = mix(0.34, 0.68, smoothstep(0.0, 1.0, shore_t));
            float shore_soft = mix(0.055, 0.14, shore_t);
            float shore_stylized = smoothstep(shore_cutoff - shore_soft, shore_cutoff + shore_soft, foam_pattern);
            float shore_alpha = shore_stylized * shore_opacity * 0.56;

            float crest_cutoff = mix(0.76, 0.34, white_cap);
            float crest_stylized = smoothstep(crest_cutoff - 0.06, crest_cutoff + 0.06, foam_pattern);
            float crest_alpha = crest_stylized * smoothstep(0.0, 0.45, white_cap) * 0.65;

            float ripple_alpha = 0.0;
            if (p.spec_has_ripples && ripple_foam_mask > 0.001)
            {
                float ripple_cutoff = mix(0.58, 0.24, saturate(ripple_foam_mask));
                float ripple_lacy = smoothstep(ripple_cutoff - 0.12, ripple_cutoff + 0.12, foam_pattern * 0.65 + 0.35);
                ripple_alpha = ripple_lacy * saturate(ripple_foam_mask) * 0.34;
            }

            foam_amount = saturate(max(max(shore_alpha, crest_alpha), ripple_alpha) * p.foam_scale);
        }
    }

    // Physical water Fresnel (IOR = 1.333 -> F0 = 0.02) and glossy roughness
    const vec3 F0 = vec3(0.02);
    float fresnel = fresnelSchlick(clamp(dot(smooth_normal, V), 0.0, 1.0), F0).x;
    float water_roughness = mix(0.04, 0.16, saturate(dist / 250.0));
    float surface_roughness = mix(water_roughness, 0.75, foam_amount);

    // Optional Screen-Space Reflections
    vec4 scene_reflect_color = vec4(0.0);
    if (p.spec_enable_ssr && !p.is_under_water && !p.is_waterfall && (foam_amount < 0.85) && (dist < 140.0))
    {
        const int ssr_steps = (p.ocean_quality >= OCEAN_QUALITY_ULTRA)
            ? 28
            : ((p.ocean_quality >= OCEAN_QUALITY_HIGH) ? 16 : ((p.ocean_quality == OCEAN_QUALITY_MEDIUM) ? 12 : 8));
        float step_offset = fract(interleaved_gradient_noise(screen_pos) + float(scene_constants.ELAPSED_FRAME & 15u) * 0.61803398875) - 0.5;
        vec4 hit_uvz_time = RayCast(
            texture_depth,
            view_constants.VIEW_ORIGIN,
            view_constants.PROJECTION_JITTER,
            p.relative_pos + vec3(0.0, 0.06, 0.0),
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
                    if (hit_world_y >= p.world_pos.y - 0.15)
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
    const uint ocean_render_option = p.render_option & ~(RenderOption_RenderShadowTint | RenderOption_RenderRimLight);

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
        p.sky_visibility,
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

    if (p.sky_visibility < 0.5)
    {
        float cave_env_scale = mix(0.20, 1.0, p.sky_visibility * 2.0);
        diffuse_light *= cave_env_scale;
        // Preserve SSR reflections of actual cave walls/crystals; suppress outdoor sky cubemap reflections
        specular_light *= mix(cave_env_scale, 1.0, scene_reflect_color.a);
    }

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

    // Point Lights (torches, campfires, cave entrance bounce lights, crystals shimmer realistically on water)
    const int point_light_count = min(MAX_POINT_LIGHTS, scene_constants.RENDER_POINT_LIGHT_COUNT);
    for (int i = 0; i < point_light_count; ++i)
    {
        const float pl_radius = point_lights.point_light_data[i].RADIUS;
        vec3 to_pl = point_lights.point_light_data[i].LIGHT_POSITION - p.world_pos;
        const float pl_dist = length(to_pl);
        if (pl_dist <= pl_radius && pl_dist > 0.0001)
        {
            vec3 pl_dir = to_pl / pl_dist;
            const float raw_pl_NoL = dot(N, pl_dir);
            if (raw_pl_NoL > 0.0)
            {
                const float dist_ratio = pl_dist / max(pl_radius, 0.001);
                float window = saturate(1.0 - dist_ratio * dist_ratio * dist_ratio * dist_ratio);
                window *= window;
                const float pl_atten = window / (1.0 + pl_dist * pl_dist * 0.25);
                const vec3 pl_color = point_lights.point_light_data[i].LIGHT_COLOR * pl_atten;
                const vec3 pl_half = normalize(V + pl_dir);
                const float pl_NoL = saturate(raw_pl_NoL);
                const float pl_NoH = clamp(dot(N, pl_half), 0.001, 1.0);
                const float pl_VoH = clamp(dot(V, pl_half), 0.001, 1.0);
                const vec3 pl_F = fresnelSchlick(pl_VoH, F0);
                diffuse_light += diffuse_burley(surface_roughness, NoV, pl_NoL, pl_VoH) * pl_NoL * pl_color;
                specular_light += cooktorrance_specular(pl_F, pl_NoL, NoV, pl_NoH, surface_roughness) * pl_NoL * pl_color;
            }
        }
    }

    // Wave-crest & volume Subsurface Scattering
    float sss_back_base = saturate(dot(V, -L + N * 0.50));
    float sss_back = sss_back_base * sss_back_base * sss_back_base;
    float sss_side_base = 1.0 - NoV;
    float sss_side = (sss_side_base * sss_side_base) * (0.45 + 0.55 * saturate(NoL * 0.5 + 0.5));
    float sss_crest = p.is_waterfall ? 0.65 : (saturate(p.wave_disp_y * 1.8 + 0.32) * smoothstep(0.6, 3.5, vertical_depth));
    float sss_factor = (sss_back * 1.35 + sss_side * 0.55) * sss_crest;
    const vec3 sss_tint = vec3(0.012, 0.115, 0.20);
    vec3 sss_radiance = direct_sun_color * sss_tint * sss_factor * 0.55;

    // Translucent internal wrap-scattering keeps shaded wave slopes luminous deep blue instead of crushed black
    vec3 internal_scatter = (direct_sun_color * (0.28 + 0.22 * saturate(NoL * 0.5 + 0.5)) + effective_sky_irradiance * 0.35)
        * water_volume_color;

    // Combine refracted seabed + in-scattered water volume + surface reflection
    vec3 water_body = diffuse_light * water_volume_color + internal_scatter + sss_radiance;
    vec3 refracted_and_volume = under_water_color * transmittance + water_body * (vec3(1.0) - transmittance);
    float shallow_reflect_fade = (p.is_under_water || p.is_waterfall) ? 1.0 : smoothstep(0.0, 0.22, ray_depth_unrefracted);
    vec3 water_surface = refracted_and_volume * (1.0 - fresnel * shallow_reflect_fade) + specular_light * shallow_reflect_fade;

    vec3 foam_lit = foam_albedo * diffuse_light;
    if (p.is_waterfall)
    {
        vec3 wf_color = mix(water_surface, foam_lit, foam_amount * 0.88);
        float wf_alpha = clamp((0.55 + 0.42 * foam_amount) * waterfall_edge_alpha, 0.0, 1.0);
        return vec4(wf_color, wf_alpha);
    }

    // Smoothly dissolve the exact 0..14cm water-ground contact edge, preserving crisp shoreline contact foam on top
    float water_edge_blend = (p.is_under_water ? 1.0 : smoothstep(0.0, 0.14, ray_depth_unrefracted)) * p.screen_fade;
    vec3 blended_water = water_surface;
    if (water_edge_blend < 0.999)
    {
        vec3 unrefracted_scene = (needs_refraction && !p.is_under_water && ray_depth_unrefracted < 0.15)
            ? raw_under_water_color
            : textureLod(texture_scene, clamped_screen_uv, 0.0).xyz;
        blended_water = mix(unrefracted_scene, water_surface, water_edge_blend);
    }

    float foam_edge_blend = (p.is_under_water ? 0.0 : smoothstep(0.005, 0.070, ray_depth_unrefracted)) * p.screen_fade;
    return vec4(mix(blended_water, foam_lit, foam_amount * foam_edge_blend), 1.0);
}

#endif
