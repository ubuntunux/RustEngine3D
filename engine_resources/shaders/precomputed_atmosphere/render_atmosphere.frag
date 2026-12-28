#version 450
#extension GL_ARB_separate_shader_objects : enable
#extension GL_GOOGLE_include_directive : enable

#include "../common/scene_constants.glsl"
#include "../common/blending.glsl"
#include "../common/utility.glsl"
#include "precomputed_atmosphere_common.glsl"
#include "atmosphere_common.glsl"
#include "render_atmosphere_common.glsl"

layout(constant_id = 0) const uint SPEC_RENDER_OPTION = 0xffffffffu;
const uint ATM_QUALITY_TIER = (SPEC_RENDER_OPTION >> 28u) & 3u;

layout(location = 0) in VERTEX_OUTPUT vs_output;

layout(location = 0) out vec4 out_color;
layout(location = 1) out vec4 out_inscatter;

// Ray-sphere intersection for sphere centered at origin (all distances in km).
// Returns vec2(-1.0) on miss.
vec2 IntersectSphere(vec3 ro, vec3 rd, float radius)
{
    float b = dot(ro, rd);
    float c = dot(ro, ro) - radius * radius;
    float disc = b * b - c;
    if (disc < 0.0)
    {
        return vec2(-1.0);
    }
    float s = sqrt(disc);
    return vec2(-b - s, -b + s);
}

// https://www.astro.umd.edu/~jph/HG_note.pdf HG, g in [-1,1]
float HenyeyGreensteinPhaseFunction(float cos_theta, float g)
{
    float g2 = g * g;
    return (1.0 / (4.0 * PI)) * (1.0 - g2) / pow(max(1.0 + g2 - 2.0 * g * cos_theta, 0.0001), 1.5);
}

// Dual-lobe HG phase normalized around ~1.0 (4*PI * HG), preserving forward silver lining without clipping at 1.0
float eval_cloud_phase(float cos_theta, float g_fwd, float g_back)
{
    float fwd = HenyeyGreensteinPhaseFunction(cos_theta, g_fwd);
    float bck = HenyeyGreensteinPhaseFunction(cos_theta, g_back);
    return min(mix(fwd, bck, 0.28) * 4.0 * PI, 5.5);
}

// Asymmetric cumulus height profile: crisp flat condensation base + billowing tapered domes on top
float cloud_height_profile(float height_ratio, float coverage)
{
    float bottom_round = smoothstep(0.0, 0.14, height_ratio);
    float top_taper_start = mix(0.38, 0.64, saturate(coverage));
    float top_taper = smoothstep(1.0, top_taper_start, height_ratio);
    return bottom_round * top_taper;
}

// Low-frequency 2D macro weather modulation (~22 km cells) breaks periodic 3D tiling across the sky dome.
// Evaluated once per primary raymarch step and reused across the entire light march.
float compute_local_coverage(vec2 pos_xz_m, vec2 wind_offset_xz, float cov_param)
{
    vec2 weather_pos = (pos_xz_m + wind_offset_xz * 0.45) * 0.000045;
    float macro_w = value_noise_2d(weather_pos);
    if (ATM_QUALITY_TIER >= 2u)
    {
        macro_w = macro_w * 0.65 + value_noise_2d(weather_pos * 2.13 + vec2(17.4, 9.2)) * 0.35;
    }
    float cov_env = smoothstep(0.02, 0.20, cov_param) * (1.0 - smoothstep(0.82, 0.98, cov_param));
    return saturate(cov_param + (macro_w - 0.5) * 0.28 * cov_env);
}

float get_cloud_density_ground(
    vec3 cloud_scale,
    vec3 noise_scale,
    vec3 pos_m,
    float relative_alt_m,
    float height_ratio,
    vec2 wind_dir,
    vec2 wind_offset_xz,
    float rain_intensity,
    float local_coverage,
    bool sample_detail,
    bool dual_octave_detail
)
{
    float cov_param = atmosphere_constants.cloud_coverage;
    if (cov_param <= 0.001)
    {
        return 0.0;
    }

    float height_grad = cloud_height_profile(height_ratio, local_coverage);
    if (height_grad <= 0.001)
    {
        return 0.0;
    }

    // Altitude-dependent wind shear tilts cumulus towers naturally with the prevailing wind
    vec2 sheared_xz = pos_m.xz + wind_dir * (relative_alt_m * 0.22);
    vec3 macro_uvw = vec3(sheared_xz + wind_offset_xz, relative_alt_m) * cloud_scale;
    float raw_cloud = textureLod(texture_cloud, macro_uvw, 0.0).x;

    // Smooth coverage response: 0.0 = clear sky, 0.25 = sparse fair-weather cumulus, 0.58 = scattered cumulus, 0.96+ = full overcast
    float eff_cov = mix(0.18, 1.08, local_coverage) * smoothstep(0.0, 0.06, cov_param);
    float base_cloud = saturate(Contrast(raw_cloud - 1.0 + eff_cov, atmosphere_constants.cloud_contrast));
    base_cloud *= height_grad;

    // Early-out before high-frequency 3D detail lookup (prevents 0/0 NaN and eliminates empty-space fetches)
    if (base_cloud <= 0.002)
    {
        return 0.0;
    }

    if (!sample_detail)
    {
        return base_cloud * 0.78;
    }

    // High-frequency detail erosion (wispy bases, billowy cauliflower tops)
    vec3 detail_uvw = vec3(sheared_xz + wind_offset_xz * 1.15, relative_alt_m - scene_constants.WIND_TIME * 10.0) * noise_scale;
    float d0 = textureLod(texture_noise, detail_uvw, 0.0).x;
    float detail_raw = d0;
    if (dual_octave_detail)
    {
        float d1 = textureLod(texture_noise, detail_uvw * 2.17 + vec3(0.37, 0.71, 0.19), 0.0).x;
        detail_raw = d0 * 0.68 + d1 * 0.32;
    }
    float detail_fbm = saturate((detail_raw - 0.24) / 0.54);
    float detail_mod = mix(detail_fbm, 1.0 - detail_fbm, saturate(height_ratio * 1.25));

    float erosion_strength = mix(0.46, 0.30, rain_intensity) * saturate(atmosphere_constants.noise_contrast);
    float omb = 1.0 - base_cloud;
    float omb_pow = mix(omb, sqrt(omb), 0.30);
    float erosion = detail_mod * erosion_strength * omb_pow;
    return saturate((base_cloud - erosion) / max(1.0 - erosion, 0.1));
}

float get_cloud_density_spherical(vec3 n_sphere, float height_ratio, float spin_angle, float rain_intensity, bool sample_detail)
{
    float cov_param = atmosphere_constants.cloud_coverage;
    if (cov_param <= 0.001)
    {
        return 0.0;
    }

    float height_grad = cloud_height_profile(height_ratio, cov_param);
    if (height_grad <= 0.001)
    {
        return 0.0;
    }

    // Rotate spherical lookup around Earth's spin axis so orbital cloud bands drift naturally along latitudes
    float cs = cos(spin_angle);
    float sn = sin(spin_angle);
    vec3 n_rot = vec3(n_sphere.x * cs - n_sphere.z * sn, n_sphere.y, n_sphere.x * sn + n_sphere.z * cs);

    vec3 macro_uvw = n_rot * 2.3 + vec3(0.0, height_ratio * 0.14, 0.0);
    float raw_cloud = textureLod(texture_cloud, macro_uvw, 0.0).x;
    float eff_cov = mix(0.18, 1.08, cov_param) * smoothstep(0.0, 0.06, cov_param);
    float base_cloud = saturate(Contrast(raw_cloud - 1.0 + eff_cov, atmosphere_constants.cloud_contrast));
    base_cloud *= height_grad;

    if (base_cloud <= 0.002)
    {
        return 0.0;
    }

    if (!sample_detail)
    {
        return base_cloud * 0.78;
    }

    vec3 detail_uvw = n_rot * 9.5 + vec3(0.0, height_ratio * 0.36, 0.0);
    float d0 = textureLod(texture_noise, detail_uvw, 0.0).x;
    float detail_fbm = saturate((d0 - 0.24) / 0.54);
    float omb = 1.0 - base_cloud;
    float omb_pow = mix(omb, sqrt(omb), 0.30);
    float erosion = (1.0 - detail_fbm) * mix(0.42, 0.26, rain_intensity) * omb_pow;
    return saturate((base_cloud - erosion) / max(1.0 - erosion, 0.1));
}

float sample_cloud_density(
    vec3 ray_pos_km,
    float relative_alt_m,
    float height_ratio,
    float space_factor,
    vec3 cloud_scale,
    vec3 noise_scale,
    vec2 wind_dir,
    vec2 wind_offset_xz,
    float spin_angle,
    float rain_intensity,
    float local_coverage,
    bool sample_detail,
    bool dual_octave_detail
)
{
    float density = 0.0;
    if (space_factor < 0.999)
    {
        // Convert planet-centered km back to world-space meters around the playable origin
        vec3 pos_m = (ray_pos_km + atmosphere_constants.earth_center) / ATMOSPHERE_RATIO;
        density = get_cloud_density_ground(
            cloud_scale,
            noise_scale,
            pos_m,
            relative_alt_m,
            height_ratio,
            wind_dir,
            wind_offset_xz,
            rain_intensity,
            local_coverage,
            sample_detail,
            dual_octave_detail
        );
    }
    if (space_factor > 0.001)
    {
        vec3 n_sphere = normalize(ray_pos_km);
        float sph_density = get_cloud_density_spherical(n_sphere, height_ratio, spin_angle, rain_intensity, sample_detail);
        density = (space_factor >= 0.999) ? sph_density : mix(density, sph_density, space_factor);
    }
    return density;
}

void main()
{
    out_color = vec4(0.0, 0.0, 0.0, 0.0);
    out_inscatter = vec4(0.0, 0.0, 0.0, 1.0);

    const bool is_render_light_probe_mode = 0 != pushConstant._render_light_probe_mode;
    const bool doLambertianReflectance = true;

    // Camera position in Earth-centered kilometers (1 world unit = 1 meter, ATMOSPHERE_RATIO = 0.001 km/m)
    vec3 p_cam_raw = view_constants.CAMERA_POSITION.xyz * ATMOSPHERE_RATIO - atmosphere_constants.earth_center;
    float p_cam_raw_r = length(p_cam_raw);
    vec3 p_cam = (p_cam_raw_r < ATMOSPHERE.bottom_radius + 0.01)
        ? normalize(p_cam_raw_r > 0.001 ? p_cam_raw : vec3(0.0, 1.0, 0.0)) * (ATMOSPHERE.bottom_radius + 0.01)
        : p_cam_raw;
    float p_cam_r = length(p_cam);
    float cam_alt_km = max(0.0, p_cam_r - ATMOSPHERE.bottom_radius);

    vec3 sun_direction = normalize(-light_data.LIGHT_DIRECTION.xyz);
    vec3 moon_direction = -sun_direction;
    vec3 eye_direction = normalize(vs_output.eye_ray);
    float VdotL = dot(eye_direction, sun_direction);
    float VdotM = dot(eye_direction, moon_direction);
    float weather_scale = clamp(get_luminance(light_data.LIGHT_COLOR.xyz) / 1.2, 0.25, 2.0);

    // Fade atmospheric ambient floor smoothly to 0 in outer space vacuum
    float atm_presence = 1.0 - smoothstep(35.0, 110.0, cam_alt_km);
    float space_factor = smoothstep(18.0, 80.0, cam_alt_km);
    float night_factor = smoothstep(0.08, -0.10, sun_direction.y);
    float moon_elevation = smoothstep(-0.08, 0.25, moon_direction.y);

    vec3 moon_light_sky_color = scene_constants.MOON_LIGHT_COLOR * 0.25 * mix(0.35, 1.0, moon_elevation);
    vec3 moon_light_color = moon_light_sky_color * 0.65 * atm_presence;

    float ign = interleaved_gradient_noise(ivec2(gl_FragCoord.xy));
    float temporal_phase = float(scene_constants.ELAPSED_FRAME % 64u) * 0.61803398875;
    float rand_unit = is_render_light_probe_mode ? 0.5 : fract(ign + temporal_phase);

    float device_depth = textureLod(texture_depth, vs_output.uv, 0.0).x;
    float scene_linear_depth = device_depth_to_linear_depth(view_constants.NEAR_FAR.x, view_constants.NEAR_FAR.y, device_depth);
    bool enable_atm_shadow = ((SPEC_RENDER_OPTION & RenderOption_RenderShadow) != 0u)
        && (ATM_QUALITY_TIER > 0u)
        && (light_data.CSM_CASCADE_COUNT_ACTIVE > 0);
    int atm_cascade_idx = clamp(min(light_data.CSM_CASCADE_COUNT_ACTIVE - 1, 2), 0, CSM_CASCADE_COUNT - 1);
    const int shadow_loop_count = (ATM_QUALITY_TIER >= 3u) ? 20 : ((ATM_QUALITY_TIER == 2u) ? 16 : 12);
    float scene_shadow_length = (is_render_light_probe_mode || cam_alt_km > 15.0 || !enable_atm_shadow) ? 0.0 : GetSceneShadowLengthAtlas(
        atmosphere_constants,
        scene_linear_depth,
        view_constants.NEAR_FAR.y,
        view_constants.CAMERA_POSITION.xyz,
        eye_direction,
        sun_direction,
        light_data.SHADOW_VIEW_PROJECTION,
        light_data.CSM_ATLAS_RECTS[atm_cascade_idx],
        texture_shadow,
        shadow_loop_count,
        rand_unit
    );

    // Sky & Atmospheric Limb Radiance
    vec3 transmittance;
    vec3 radiance = GetSkyRadiance(
        ATMOSPHERE,
        atmosphere_constants,
        transmittance_texture,
        scattering_texture,
        single_mie_scattering_texture,
        p_cam,
        eye_direction,
        scene_shadow_length,
        sun_direction,
        transmittance
    ) * weather_scale;
    float eclipse_totality = saturate(atmosphere_constants.eclipse_totality);
    float eclipse_day_dim = mix(1.0, 0.14, eclipse_totality * (1.0 - night_factor));
    radiance *= eclipse_day_dim;
    radiance = max(radiance, moon_light_color);

    // Subtle 360-degree twilight horizon glow during a total solar eclipse
    if (eclipse_totality > 0.02 && atm_presence > 0.01 && night_factor < 0.95)
    {
        float horizon_band = exp(-max(eye_direction.y, 0.0) * 9.5) * smoothstep(-0.08, 0.02, eye_direction.y);
        radiance += vec3(0.45, 0.18, 0.10) * horizon_band * eclipse_totality * atm_presence * (1.0 - night_factor) * 0.55;
    }

    // Subtle cool silver-blue Lunar Mie scattering glow around the Moon at night inside atmosphere
    if (night_factor > 0.01 && moon_direction.y > -0.05 && atm_presence > 0.01)
    {
        float lunar_mie = pow(saturate(VdotM), 10.0) * 0.16 + pow(saturate(VdotM), 64.0) * 0.24;
        float horizon_boost = mix(1.35, 0.85, saturate(eye_direction.y * 2.5));
        radiance += scene_constants.MOON_LIGHT_COLOR * lunar_mie * night_factor * moon_elevation * atm_presence * horizon_boost * 0.45;
    }

    // Light probe lower hemisphere ground bounce (physically based warm terrain reflection)
    if (is_render_light_probe_mode && eye_direction.y < 0.08)
    {
        vec3 ground_sky_irradiance = vec3(0.0);
        vec3 ground_sun_irradiance = GetSunAndSkyIrradiance(
            ATMOSPHERE,
            atmosphere_constants,
            transmittance_texture,
            irradiance_texture,
            p_cam,
            vec3(0.0, 1.0, 0.0),
            sun_direction,
            false,
            ground_sky_irradiance
        );
        vec3 ground_bounce_albedo = atmosphere_constants.ground_bounce_albedo;
        vec3 direct_ground = ground_sun_irradiance * max(sun_direction.y, 0.05) * light_data.LIGHT_COLOR.xyz;
        vec3 sky_ground = ground_sky_irradiance * weather_scale * 1.4;
        vec3 ground_radiance = (direct_ground + sky_ground) * (ground_bounce_albedo / PI);
        ground_radiance = max(ground_radiance, moon_light_color * 0.85);
        float ground_blend = smoothstep(0.08, -0.15, eye_direction.y);
        radiance = mix(radiance, ground_radiance, ground_blend);
    }

    // Spherical Earth planet surface for high-altitude / outer-space views
    vec2 earth_hit = IntersectSphere(p_cam, eye_direction, ATMOSPHERE.bottom_radius);
    bool hits_earth = (earth_hit.x > 0.0) && (device_depth == 0.0) && !is_render_light_probe_mode && (cam_alt_km > 1.5);
    if (hits_earth)
    {
        vec3 p_ground = p_cam + eye_direction * earth_hit.x;
        vec3 n_ground = normalize(p_ground);

        vec3 sph_uv = n_ground * 0.5 + 0.5;
        float c_macro = textureLod(texture_cloud, fract(sph_uv * 2.1 + vec3(0.13, 0.07, 0.29)), 0.0).x;
        float c_detail = textureLod(texture_noise, fract(sph_uv * 6.5 + vec3(0.41, 0.19, 0.05)), 0.0).x;
        float continent = c_macro * 0.72 + c_detail * 0.28;
        float lat = abs(n_ground.y);
        float polar_ice = smoothstep(0.76, 0.90, lat + (c_detail - 0.5) * 0.14);
        float land_mask = smoothstep(0.47, 0.53, continent);
        float desert_mask = smoothstep(0.55, 0.78, c_detail) * (1.0 - smoothstep(0.30, 0.58, lat));
        float mountain_mask = smoothstep(0.68, 0.84, continent);

        vec3 deep_ocean = vec3(0.012, 0.048, 0.125);
        vec3 shallow_ocean = vec3(0.025, 0.115, 0.210);
        vec3 ocean_albedo = mix(deep_ocean, shallow_ocean, smoothstep(0.36, 0.48, continent));

        vec3 forest_albedo = vec3(0.055, 0.135, 0.048);
        vec3 desert_albedo = vec3(0.26, 0.20, 0.12);
        vec3 mountain_albedo = vec3(0.18, 0.16, 0.14);
        vec3 land_albedo = mix(forest_albedo, desert_albedo, desert_mask);
        land_albedo = mix(land_albedo, mountain_albedo, mountain_mask * 0.65);

        vec3 surface_albedo = mix(ocean_albedo, land_albedo, land_mask);
        surface_albedo = mix(surface_albedo, vec3(0.62, 0.68, 0.74), polar_ice);

        vec3 earth_sky_irr = vec3(0.0);
        vec3 earth_sun_irr = GetSunAndSkyIrradiance(
            ATMOSPHERE,
            atmosphere_constants,
            transmittance_texture,
            irradiance_texture,
            p_ground,
            n_ground,
            sun_direction,
            true,
            earth_sky_irr
        );

        vec3 surface_lit = surface_albedo * (earth_sun_irr * light_data.LIGHT_COLOR.xyz + earth_sky_irr * weather_scale * 0.85) / PI;

        // Ocean specular sun glint
        float ocean_mask = (1.0 - land_mask) * (1.0 - polar_ice);
        vec3 H_earth = normalize(sun_direction - eye_direction);
        float NoL_earth = saturate(dot(n_ground, sun_direction));
        float glint = pow(saturate(dot(n_ground, H_earth)), 48.0) * ocean_mask * NoL_earth;
        surface_lit += earth_sun_irr * light_data.LIGHT_COLOR.xyz * glint * 0.45;

        // Subtle moonlight on Earth's night hemisphere
        float night_hem = saturate(dot(n_ground, moon_direction));
        surface_lit += surface_albedo * scene_constants.MOON_LIGHT_COLOR * night_hem * 0.04;

        vec3 earth_transmittance;
        vec3 earth_inscatter = GetSkyRadianceToPoint(
            ATMOSPHERE,
            atmosphere_constants,
            transmittance_texture,
            scattering_texture,
            single_mie_scattering_texture,
            p_cam,
            p_ground,
            0.0,
            sun_direction,
            earth_transmittance
        ) * weather_scale;

        vec3 planet_radiance = max(vec3(0.0), surface_lit * earth_transmittance + earth_inscatter);
        float earth_blend = smoothstep(1.5, 8.0, cam_alt_km);
        radiance = mix(radiance, planet_radiance, earth_blend);
    }

    // Spherical-shell Volumetric Clouds (works seamlessly from ground, inside clouds, above clouds, and outer space)
    bool render_cloud = ((SPEC_RENDER_OPTION & RenderOption_RenderSky) != 0u);
    vec3 cloud_color = vec3(0.0);
    float cloud_opacity = 0.0;
    float cloud_exposure_scale = max(atmosphere_constants.cloud_exposure * 10.0, 0.0);

    float cloud_alt_km = atmosphere_constants.cloud_altitude * ATMOSPHERE_RATIO;
    float cloud_height_km = max(atmosphere_constants.cloud_height * ATMOSPHERE_RATIO, 0.1);
    float R_cloud_bot = ATMOSPHERE.bottom_radius + cloud_alt_km;
    bool occluded_before_clouds = (device_depth > 0.0) && (p_cam_r < R_cloud_bot)
        && (scene_linear_depth * ATMOSPHERE_RATIO <= (R_cloud_bot - p_cam_r));

    if (render_cloud && cloud_exposure_scale > 0.001 && !occluded_before_clouds)
    {
        float rain_intensity = saturate(scene_constants.RAIN_INTENSITY);
        vec2 wind_dir = (length(scene_constants.WIND_DIRECTION) > 1e-4)
            ? normalize(scene_constants.WIND_DIRECTION)
            : vec2(0.85, 0.52);
        float cloud_speed_mps = atmosphere_constants.cloud_speed / max(atmosphere_constants.cloud_tiling, 1e-6);
        vec2 wind_offset_xz = wind_dir * (cloud_speed_mps * scene_constants.WIND_TIME * 1.5);
        float spin_angle = scene_constants.WIND_TIME * 0.00035;
        float R_cloud_top = R_cloud_bot + cloud_height_km;
        vec3 saved_cloud_sun_irradiance = vec3(0.0);
        vec3 saved_cloud_sky_irradiance = vec3(0.0);
        bool has_saved_cloud_irr = false;

        vec2 hit_bot = IntersectSphere(p_cam, eye_direction, R_cloud_bot);
        vec2 hit_top = IntersectSphere(p_cam, eye_direction, R_cloud_top);

        bool in_the_cloud = (p_cam_r >= R_cloud_bot) && (p_cam_r <= R_cloud_top);
        bool above_the_cloud = (p_cam_r > R_cloud_top);

        float t_enter = -1.0;
        float t_exit = -1.0;
        bool has_cloud_segment = false;

        if (in_the_cloud)
        {
            t_enter = view_constants.NEAR_FAR.x * ATMOSPHERE_RATIO;
            t_exit = (hit_bot.x > 0.0) ? hit_bot.x : hit_top.y;
            has_cloud_segment = (t_exit > t_enter);
        }
        else if (above_the_cloud)
        {
            if (hit_top.y > 0.0)
            {
                t_enter = max(0.0, hit_top.x);
                t_exit = (hit_bot.x > 0.0) ? hit_bot.x : hit_top.y;
                has_cloud_segment = (t_exit > t_enter);
            }
        }
        else
        {
            // Below cloud deck
            if (hit_bot.y > 0.0 && hit_top.y > hit_bot.y)
            {
                t_enter = hit_bot.y;
                t_exit = hit_top.y;
                has_cloud_segment = (earth_hit.x <= 0.0 || earth_hit.x > t_enter);
            }
        }

        if (has_cloud_segment)
        {
            if (earth_hit.x > 0.0)
            {
                t_exit = min(t_exit, earth_hit.x);
            }
            if (device_depth > 0.0)
            {
                t_exit = min(t_exit, scene_linear_depth * ATMOSPHERE_RATIO);
            }

            float max_enter_km = mix(115.0, 500000.0, space_factor);
            float max_chord_km = mix(28.0, 220.0, space_factor);
            t_exit = min(t_exit, t_enter + max_chord_km);

            if (t_enter < max_enter_km && t_exit > t_enter + 0.005)
            {
                vec3 p_cloud_mid = p_cam + eye_direction * mix(t_enter, t_exit, 0.35);
                vec3 n_cloud_mid = normalize(p_cloud_mid);
                float local_sun_elev = dot(n_cloud_mid, sun_direction);
                float local_moon_elev = dot(n_cloud_mid, moon_direction);

                // Pass upward normal n_cloud_mid with doLambertianReflectance=false so sky irradiance is not halved at sunset
                vec3 cloud_sky_irradiance = vec3(0.0);
                vec3 cloud_sun_irradiance = GetSunAndSkyIrradiance(
                    ATMOSPHERE,
                    atmosphere_constants,
                    transmittance_texture,
                    irradiance_texture,
                    p_cloud_mid,
                    n_cloud_mid,
                    sun_direction,
                    false,
                    cloud_sky_irradiance
                );

                cloud_sun_irradiance = max(vec3(0.0), cloud_sun_irradiance) / PI;
                cloud_sky_irradiance = max(vec3(0.0), cloud_sky_irradiance) / PI;
                saved_cloud_sun_irradiance = cloud_sun_irradiance;
                saved_cloud_sky_irradiance = cloud_sky_irradiance;
                has_saved_cloud_irr = true;

                // Terminator & Sunset / Twilight / Night lighting transition
                float sun_vis = smoothstep(-0.09, 0.14, local_sun_elev);
                float sunset_factor = smoothstep(-0.09, 0.03, local_sun_elev) * (1.0 - smoothstep(0.06, 0.28, local_sun_elev));
                float moon_vis = smoothstep(0.04, -0.08, local_sun_elev) * smoothstep(-0.06, 0.18, local_moon_elev);

                vec3 sunset_tint = mix(vec3(1.0), vec3(1.42, 0.72, 0.38), sunset_factor * 0.85);
                vec3 twilight_ambient_tint = mix(vec3(1.0), vec3(0.80, 0.68, 0.94), sunset_factor * 0.45);

                float atmosphere_lighting = mix(0.32, 1.0, saturate(local_sun_elev * 0.5 + 0.5));
                vec3 cloud_sun_light = cloud_sun_irradiance * light_data.LIGHT_COLOR.xyz * atmosphere_lighting * sunset_tint * sun_vis * 0.68;
                vec3 cloud_moon_light = scene_constants.MOON_LIGHT_COLOR * 0.45 * moon_vis;
                vec3 cloud_direct_light = cloud_sun_light + cloud_moon_light;

                vec3 cloud_ambient_floor = moon_light_sky_color * mix(1.0, 0.08, space_factor);
                vec3 cloud_sky_top = (max(cloud_sky_irradiance * weather_scale, cloud_ambient_floor) * 0.85
                    + radiance * (0.32 * (1.0 - space_factor))) * twilight_ambient_tint;
                // Subtle warm terrain bounce illuminating cloud undersides
                vec3 cloud_ground_bounce = (cloud_sun_light * 0.22 + cloud_sky_top * 0.55)
                    * mix(vec3(0.45), atmosphere_constants.ground_bounce_albedo * 1.35, 1.0 - space_factor);

                // Rainstorm nimbus darkening: denser absorption & cooler slate albedo
                vec3 cloud_albedo = mix(vec3(1.0), vec3(0.62, 0.66, 0.74), rain_intensity * 0.75);

                // Switch volumetric light march direction smoothly to Moon at night
                bool march_to_moon = (local_sun_elev < -0.04) && (local_moon_elev > 0.0);
                vec3 cloud_light_dir = march_to_moon ? moon_direction : sun_direction;
                float phase_cos = march_to_moon ? VdotM : VdotL;
                float g_fwd_base = march_to_moon ? 0.55 : mix(0.58, 0.78, sunset_factor);

                // Precompute 3-octave multi-scattering phase lobes outside the raymarch loop
                float phase_oct0 = eval_cloud_phase(phase_cos, g_fwd_base, -0.30);
                float phase_oct1 = eval_cloud_phase(phase_cos, g_fwd_base * 0.50, -0.15);
                float phase_oct2 = eval_cloud_phase(phase_cos, g_fwd_base * 0.25, -0.075);
                float powder_view_weight = saturate(-phase_cos * 0.5 + 0.5) * 0.55;

                vec3 cloud_scale = textureSize(texture_cloud, 0);
                cloud_scale = max(cloud_scale.x, max(cloud_scale.y, cloud_scale.z)) / cloud_scale;
                cloud_scale *= atmosphere_constants.cloud_tiling;

                vec3 noise_scale = textureSize(texture_noise, 0);
                noise_scale = max(noise_scale.x, max(noise_scale.y, noise_scale.z)) / noise_scale;
                noise_scale *= max(atmosphere_constants.noise_tiling, atmosphere_constants.cloud_tiling * 3.5);

                const int max_steps = is_render_light_probe_mode
                    ? 16
                    : ((ATM_QUALITY_TIER == 0u) ? 24 : ((ATM_QUALITY_TIER == 1u) ? 32 : ((ATM_QUALITY_TIER == 2u) ? 44 : 56)));
                const int light_march_count = is_render_light_probe_mode
                    ? 3
                    : ((ATM_QUALITY_TIER == 0u) ? 3 : ((ATM_QUALITY_TIER == 1u) ? 4 : ((ATM_QUALITY_TIER == 2u) ? 5 : 6)));
                const float light_fracs_3[3] = float[3](0.10, 0.36, 1.00);
                const float light_fracs_4[4] = float[4](0.07, 0.22, 0.54, 1.15);
                const float light_fracs_5[5] = float[5](0.06, 0.16, 0.36, 0.72, 1.25);
                const float light_fracs_6[6] = float[6](0.05, 0.13, 0.26, 0.48, 0.82, 1.35);

                // Physical extinction coefficient (km^-1)
                float sigma_t = atmosphere_constants.cloud_absorption * mix(46.0, 62.0, rain_intensity);
                float chord_km = t_exit - t_enter;
                float fine_step_km = chord_km / float(max_steps);
                float coarse_step_km = fine_step_km * 2.0;
                float light_span_km = cloud_height_km * 0.78;
                float cov_param = atmosphere_constants.cloud_coverage;

                // Golden-ratio temporal jitter on main view (deterministic center offset on Light Probe IBL since probes skip TAA)
                float light_jitter_bias = is_render_light_probe_mode ? 0.5 : mix(0.32, 0.68, fract(ign * 1.73 + temporal_phase * 0.5));

                float visibility = 1.0;
                float t_weighted_sum = 0.0;
                float t_weight_total = 0.0;
                float t_start = t_enter + rand_unit * fine_step_km;
                float t_cur = t_start;
                bool in_detail = is_render_light_probe_mode;
                int empty_fine_steps = 0;

                for (int i = 0; i < max_steps; ++i)
                {
                    if (t_cur > t_exit)
                    {
                        break;
                    }

                    vec3 ray_pos_km = p_cam + eye_direction * t_cur;
                    float rel_alt_km = length(ray_pos_km) - R_cloud_bot;
                    if (rel_alt_km < 0.0 || rel_alt_km > cloud_height_km)
                    {
                        t_cur += in_detail ? fine_step_km : coarse_step_km;
                        continue;
                    }

                    float height_ratio = saturate(rel_alt_km / cloud_height_km);
                    float rel_alt_m = rel_alt_km / ATMOSPHERE_RATIO;

                    // Hoist 2D macro weather evaluation once per primary step (22 km cells are invariant over light march)
                    float local_coverage = cov_param;
                    if (space_factor < 0.999 && cov_param > 0.001)
                    {
                        vec2 pos_xz_m = (ray_pos_km.xz + atmosphere_constants.earth_center.xz) / ATMOSPHERE_RATIO;
                        local_coverage = compute_local_coverage(pos_xz_m, wind_offset_xz, cov_param);
                    }

                    // Coarse empty-space skipping: advance 2x faster with base-only tap until hitting cloud volume
                    if (!in_detail)
                    {
                        float coarse_density = sample_cloud_density(
                            ray_pos_km,
                            rel_alt_m,
                            height_ratio,
                            space_factor,
                            cloud_scale,
                            noise_scale,
                            wind_dir,
                            wind_offset_xz,
                            spin_angle,
                            rain_intensity,
                            local_coverage,
                            false,
                            false
                        );
                        if (coarse_density <= 0.002)
                        {
                            t_cur += coarse_step_km;
                            continue;
                        }

                        // Step back into cloud entry (only if we advanced past t_start) and switch to fine detail stepping
                        in_detail = true;
                        empty_fine_steps = 0;
                        if (t_cur > t_start + 1e-4)
                        {
                            t_cur = max(t_start, t_cur - fine_step_km);
                            ray_pos_km = p_cam + eye_direction * t_cur;
                            rel_alt_km = length(ray_pos_km) - R_cloud_bot;
                            if (rel_alt_km < 0.0 || rel_alt_km > cloud_height_km)
                            {
                                t_cur += fine_step_km;
                                continue;
                            }
                            height_ratio = saturate(rel_alt_km / cloud_height_km);
                            rel_alt_m = rel_alt_km / ATMOSPHERE_RATIO;
                        }
                    }

                    bool use_dual_detail = !is_render_light_probe_mode
                        && ((ATM_QUALITY_TIER >= 3u && t_cur < 38.0) || (ATM_QUALITY_TIER == 2u && t_cur < 24.0));
                    float cloud_density = sample_cloud_density(
                        ray_pos_km,
                        rel_alt_m,
                        height_ratio,
                        space_factor,
                        cloud_scale,
                        noise_scale,
                        wind_dir,
                        wind_offset_xz,
                        spin_angle,
                        rain_intensity,
                        local_coverage,
                        true,
                        use_dual_detail
                    );

                    if (cloud_density <= 0.004)
                    {
                        empty_fine_steps += 1;
                        if (!is_render_light_probe_mode && empty_fine_steps >= 3)
                        {
                            in_detail = false;
                        }
                        t_cur += fine_step_km;
                        continue;
                    }
                    empty_fine_steps = 0;

                    // Exponential light march toward Sun/Moon (base-only density on Low..High avoids 3D detail cache thrashing)
                    float light_optical_depth = 0.0;
                    float prev_d = 0.0;
                    for (int j = 0; j < light_march_count; ++j)
                    {
                        float frac_end = (light_march_count == 3)
                            ? light_fracs_3[j]
                            : ((light_march_count == 4)
                                ? light_fracs_4[j]
                                : ((light_march_count == 5) ? light_fracs_5[j] : light_fracs_6[j]));
                        float d_end = frac_end * light_span_km;
                        float ds_light = d_end - prev_d;
                        float d_sample = prev_d + ds_light * light_jitter_bias;
                        prev_d = d_end;

                        vec3 light_pos_km = ray_pos_km + cloud_light_dir * d_sample;
                        float light_alt_km = length(light_pos_km) - R_cloud_bot;
                        if (light_alt_km < 0.0 || light_alt_km > cloud_height_km)
                        {
                            break;
                        }

                        float light_hr = saturate(light_alt_km / cloud_height_km);
                        bool light_detail = (ATM_QUALITY_TIER >= 3u) && (j == 0) && !is_render_light_probe_mode;
                        float light_density = sample_cloud_density(
                            light_pos_km,
                            light_alt_km / ATMOSPHERE_RATIO,
                            light_hr,
                            space_factor,
                            cloud_scale,
                            noise_scale,
                            wind_dir,
                            wind_offset_xz,
                            spin_angle,
                            rain_intensity,
                            local_coverage,
                            light_detail,
                            false
                        );
                        light_optical_depth += light_density * ds_light * sigma_t;
                        if (light_optical_depth > 8.0)
                        {
                            break;
                        }
                    }

                    // 3-octave multi-scattering approximation + powder-sugar crease depth (1 exp + 2 sqrt instead of 4 exp)
                    float t0 = exp(-light_optical_depth);
                    float t1 = sqrt(t0);
                    float t2 = sqrt(t1);
                    float ms_scatter = t0 * phase_oct0 + 0.44 * t1 * phase_oct1 + 0.19 * t2 * phase_oct2;
                    float powder = 1.0 - t0 * t0;
                    float powder_mod = mix(1.0, mix(0.45, 1.0, powder), powder_view_weight);
                    float direct_scatter = ms_scatter * powder_mod * 0.68;

                    // Energy-conserving Beer-Lambert step integration with gentle grazing regularizer
                    float effective_ds_km = min(fine_step_km, cloud_height_km * 0.35);
                    float step_transmittance = exp(-cloud_density * sigma_t * effective_ds_km);
                    float prev_visibility = visibility;
                    visibility *= step_transmittance;
                    float step_opacity = prev_visibility - visibility;
                    cloud_opacity = 1.0 - visibility;

                    t_weighted_sum += step_opacity * t_cur;
                    t_weight_total += step_opacity;

                    float ambient_height = mix(height_ratio, sqrt(height_ratio), 0.56);
                    float vertical_ao = mix(1.0, 0.68, saturate(cloud_density * 1.15) * (1.0 - height_ratio));
                    vec3 local_ambient = mix(cloud_ground_bounce, cloud_sky_top, mix(0.28, 1.0, ambient_height)) * vertical_ao;
                    vec3 sample_light = (cloud_direct_light * direct_scatter + local_ambient) * cloud_albedo * cloud_exposure_scale;
                    cloud_color += step_opacity * sample_light;

                    if (visibility <= 0.015)
                    {
                        cloud_opacity = 1.0;
                        visibility = 0.0;
                        break;
                    }

                    t_cur += fine_step_km;
                }

                // Exact aerial perspective evaluated at transmittance-weighted mean cloud distance
                if (cloud_opacity > 0.002)
                {
                    float t_cloud_eff = (t_weight_total > 1e-5) ? (t_weighted_sum / t_weight_total) : mix(t_enter, t_exit, 0.35);
                    vec3 p_cloud_eff = p_cam + eye_direction * t_cloud_eff;

                    vec3 cloud_transmittance = vec3(1.0);
                    vec3 cloud_inscatter = vec3(0.0);
                    if (!in_the_cloud)
                    {
                        cloud_inscatter = GetSkyRadianceToPoint(
                            ATMOSPHERE,
                            atmosphere_constants,
                            transmittance_texture,
                            scattering_texture,
                            single_mie_scattering_texture,
                            p_cam,
                            p_cloud_eff,
                            scene_shadow_length,
                            sun_direction,
                            cloud_transmittance
                        ) * weather_scale;
                    }

                    cloud_transmittance = max(vec3(0.0), cloud_transmittance);
                    cloud_inscatter = max(vec3(0.0), cloud_inscatter);

                    // Soft distance fade toward max_enter_km on ground (preserves crisp orbital cloud limb in space)
                    float dist_fade = mix(
                        1.0 - smoothstep(max_enter_km * 0.58, max_enter_km, t_cloud_eff),
                        1.0,
                        smoothstep(4.0, 20.0, cam_alt_km)
                    );
                    float horizon_soft = mix(
                        smoothstep(-0.01, 0.045, eye_direction.y),
                        1.0,
                        smoothstep(4.0, 20.0, cam_alt_km)
                    );
                    float edge_fade = dist_fade * horizon_soft;

                    cloud_opacity *= edge_fade;
                    cloud_color = (cloud_color * cloud_transmittance + cloud_inscatter * cloud_opacity * mix(0.55, 0.90, space_factor)) * edge_fade;
                }
            }
        }

        // High-altitude wispy Cirrus layer (~9.2 km) composited behind cumulus deck for sky depth & golden-hour color
        float cirrus_vis_env = (1.0 - space_factor) * (1.0 - rain_intensity * 0.85) * smoothstep(0.02, 0.18, atmosphere_constants.cloud_coverage);
        if (ATM_QUALITY_TIER > 0u && !is_render_light_probe_mode && !hits_earth && device_depth == 0.0 && cloud_opacity < 0.98 && cirrus_vis_env > 0.005 && eye_direction.y > 0.01)
        {
            float R_cirrus = ATMOSPHERE.bottom_radius + 9.2;
            vec2 hit_cirrus = IntersectSphere(p_cam, eye_direction, R_cirrus);
            float t_cirrus = (p_cam_r < R_cirrus) ? hit_cirrus.y : hit_cirrus.x;
            if (t_cirrus > 0.0 && t_cirrus < 165.0)
            {
                vec3 p_cirrus = p_cam + eye_direction * t_cirrus;
                vec3 pos_cirrus_m = (p_cirrus + atmosphere_constants.earth_center) / ATMOSPHERE_RATIO;
                vec2 wind_perp = vec2(-wind_dir.y, wind_dir.x);
                vec2 drift_xz = pos_cirrus_m.xz + wind_offset_xz * 1.65;
                // Stretch along jetstream wind direction for wispy cirrus filaments
                vec2 cirrus_uv = vec2(dot(drift_xz, wind_dir) * 0.000022, dot(drift_xz, wind_perp) * 0.000062);
                float warp = value_noise_2d(cirrus_uv * 2.2 + vec2(4.7, 11.3));
                float streak_a = textureLod(texture_noise, vec3(cirrus_uv * 1.45 + vec2(warp * 0.25, -warp * 0.18), 0.35), 0.0).x;
                float cirrus_field = (ATM_QUALITY_TIER >= 2u)
                    ? (streak_a * 0.72 + value_noise_2d(cirrus_uv * 5.2 + vec2(warp * 1.1, 2.3)) * 0.28)
                    : streak_a;
                float cirrus_density = smoothstep(0.56, 0.84, cirrus_field) * 0.28 * cirrus_vis_env;
                cirrus_density *= (1.0 - smoothstep(95.0, 165.0, t_cirrus)) * smoothstep(0.01, 0.09, eye_direction.y);

                if (cirrus_density > 0.002)
                {
                    vec3 n_cirrus = normalize(p_cirrus);
                    float c_sun_elev = dot(n_cirrus, sun_direction);
                    float c_moon_elev = dot(n_cirrus, moon_direction);
                    float c_sun_vis = smoothstep(-0.11, 0.12, c_sun_elev);
                    float c_sunset = smoothstep(-0.11, 0.02, c_sun_elev) * (1.0 - smoothstep(0.05, 0.26, c_sun_elev));
                    float c_moon_vis = smoothstep(0.04, -0.08, c_sun_elev) * smoothstep(-0.06, 0.18, c_moon_elev);

                    vec3 c_sunset_tint = mix(vec3(1.0), vec3(1.55, 0.68, 0.42), c_sunset * 0.90);
                    float c_phase = eval_cloud_phase(VdotL, mix(0.45, 0.72, c_sunset), -0.20) * 0.65;

                    vec3 cirrus_radiance;
                    if (ATM_QUALITY_TIER >= 2u)
                    {
                        vec3 c_sky_irr = vec3(0.0);
                        vec3 c_sun_irr = GetSunAndSkyIrradiance(
                            ATMOSPHERE,
                            atmosphere_constants,
                            transmittance_texture,
                            irradiance_texture,
                            p_cirrus,
                            n_cirrus,
                            sun_direction,
                            false,
                            c_sky_irr
                        );
                        vec3 c_trans = vec3(1.0);
                        vec3 c_inscatter = GetSkyRadianceToPoint(
                            ATMOSPHERE,
                            atmosphere_constants,
                            transmittance_texture,
                            scattering_texture,
                            single_mie_scattering_texture,
                            p_cam,
                            p_cirrus,
                            0.0,
                            sun_direction,
                            c_trans
                        ) * weather_scale;

                        vec3 c_direct = (max(vec3(0.0), c_sun_irr) / PI) * light_data.LIGHT_COLOR.xyz * c_sunset_tint * c_sun_vis * c_phase * 0.52
                            + scene_constants.MOON_LIGHT_COLOR * 0.28 * c_moon_vis;
                        vec3 c_ambient = max(max(vec3(0.0), c_sky_irr) / PI * weather_scale, moon_light_sky_color) * 0.72;
                        cirrus_radiance = (c_direct + c_ambient) * cloud_exposure_scale * max(vec3(0.0), c_trans)
                            + max(vec3(0.0), c_inscatter) * 0.45;
                    }
                    else
                    {
                        // Medium tier: reuse cumulus irradiance without extra 4D scattering LUT lookups
                        vec3 approx_sun = has_saved_cloud_irr ? saved_cloud_sun_irradiance : vec3(0.5);
                        vec3 approx_sky = has_saved_cloud_irr ? saved_cloud_sky_irradiance : radiance;
                        vec3 c_direct = approx_sun * light_data.LIGHT_COLOR.xyz * c_sunset_tint * c_sun_vis * c_phase * 0.52
                            + scene_constants.MOON_LIGHT_COLOR * 0.28 * c_moon_vis;
                        vec3 c_ambient = max(approx_sky * weather_scale, moon_light_sky_color) * 0.72;
                        float dist_att = exp(-t_cirrus * 0.0045);
                        cirrus_radiance = (c_direct + c_ambient) * cloud_exposure_scale * dist_att
                            + radiance * (1.0 - dist_att) * 0.45;
                    }

                    float behind_cumulus = 1.0 - cloud_opacity;
                    float cirrus_contrib = cirrus_density * behind_cumulus;
                    cloud_color += cirrus_radiance * cirrus_contrib;
                    cloud_opacity = saturate(cloud_opacity + cirrus_contrib);
                }
            }
        }
    }

    out_color.xyz = max(vec3(0.0), cloud_color + radiance * (1.0 - cloud_opacity));
    out_color.w = clamp(cloud_opacity, 0.0, 1.0);

    // Inscattering (only for scene geometry, never double-add onto sky or light probe)
    if (0.0 == device_depth || is_render_light_probe_mode)
    {
        out_inscatter.xyz = vec3(0.0);
    }
    else
    {
        vec3 far_point = p_cam + eye_direction * max(view_constants.NEAR_FAR.x, scene_linear_depth) * ATMOSPHERE_RATIO;
        vec3 scene_transmittance;
        vec3 scene_inscatter = GetSkyRadianceToPoint(
            ATMOSPHERE,
            atmosphere_constants,
            transmittance_texture,
            scattering_texture,
            single_mie_scattering_texture,
            p_cam,
            far_point,
            scene_shadow_length,
            sun_direction,
            scene_transmittance
        ) * weather_scale;

        out_inscatter.xyz = max(vec3(0.0), scene_inscatter);
    }
}
