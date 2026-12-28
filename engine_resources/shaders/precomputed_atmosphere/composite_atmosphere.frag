#version 450
#extension GL_ARB_separate_shader_objects : enable
#extension GL_GOOGLE_include_directive : enable

#include "../common/scene_constants.glsl"
#include "../common/utility.glsl"
#include "precomputed_atmosphere_common.glsl"
#include "atmosphere_common.glsl"
#include "render_atmosphere_common.glsl"

layout (location = 0) in VERTEX_OUTPUT vs_output;

layout (location = 0) out vec4 fs_output;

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

// Atmospheric transmittance from p_cam along eye_dir to outer space (handles inside-atmosphere & space limb rays)
vec3 ComputeCelestialTransmittance(vec3 p_cam, vec3 eye_dir)
{
    float r = length(p_cam);
    float rmu = dot(p_cam, eye_dir);
    if (r <= ATMOSPHERE.top_radius)
    {
        float mu = ClampCosine(rmu / max(r, 1e-4));
        if (RayIntersectsGround(ATMOSPHERE, r, mu))
        {
            return vec3(0.0);
        }
        return GetTransmittanceToTopAtmosphereBoundary(ATMOSPHERE, transmittance_texture, ClampRadius(ATMOSPHERE, r), mu);
    }

    float disc_top = rmu * rmu - r * r + ATMOSPHERE.top_radius * ATMOSPHERE.top_radius;
    if (disc_top > 0.0)
    {
        float d_top = -rmu - sqrt(disc_top);
        if (d_top > 0.0)
        {
            vec3 p_entry = p_cam + eye_dir * d_top;
            float r_e = ATMOSPHERE.top_radius;
            float mu_e = ClampCosine(dot(p_entry, eye_dir) / r_e);
            if (RayIntersectsGround(ATMOSPHERE, r_e, mu_e))
            {
                return vec3(0.0);
            }
            return GetTransmittanceToTopAtmosphereBoundary(ATMOSPHERE, transmittance_texture, r_e, mu_e);
        }
    }
    return vec3(1.0);
}

void main()
{
    vec2 texcoord = vs_output.uv.xy;
    float device_depth = textureLod(texture_depth, texcoord, 0.0).x;
    vec4 color = max(textureLod(texture_atmosphere, texcoord, 0.0), vec4(0.0));

    vec3 eye_dir = normalize(vs_output.eye_ray);
    // Compute angular pixel footprint in strictly uniform control flow before per-pixel branches
    // so AMD quad-shuffle derivatives never read inactive neighbor VGPRs across sky/cone boundaries.
    float pixel_angular_size = max(length(dFdx(eye_dir)), length(dFdy(eye_dir)));
    float sun_aa = clamp(pixel_angular_size, 0.0006, 0.01);
    float moon_aa = clamp(pixel_angular_size, 0.0008, 0.01);

    vec3 sun_dir = normalize(-light_data.LIGHT_DIRECTION.xyz);
    vec3 moon_dir = -sun_dir;
    float cave_sky_fade = smoothstep(0.08, 0.20, get_luminance(light_data.LIGHT_COLOR.xyz));

    // Camera position in Earth-centered km (consistent with render_atmosphere.frag)
    vec3 p_cam_raw = view_constants.CAMERA_POSITION.xyz * ATMOSPHERE_RATIO - atmosphere_constants.earth_center;
    float p_cam_raw_r = length(p_cam_raw);
    vec3 p_cam = (p_cam_raw_r < ATMOSPHERE.bottom_radius + 0.01)
        ? normalize(p_cam_raw_r > 0.001 ? p_cam_raw : vec3(0.0, 1.0, 0.0)) * (ATMOSPHERE.bottom_radius + 0.01)
        : p_cam_raw;
    float cam_alt_km = max(0.0, length(p_cam) - ATMOSPHERE.bottom_radius);

    // Sky / Outer-Space pixels (depth == 0.0 in Reverse-Z): composite crisp full-res Sun, Textured Moon & Milky Way behind atmosphere & clouds
    if (device_depth == 0.0)
    {
        // Sky-depth-aware 5-tap bilateral upsample of half-res atmosphere/clouds: eliminates foreground silhouette halos while keeping clouds crisp
        float cloud_smooth = 1.0 - smoothstep(15.0, 60.0, cam_alt_km);
        if (cloud_smooth > 0.005)
        {
            vec2 atm_texel = 0.5 / max(vec2(textureSize(texture_atmosphere, 0)), vec2(1.0));
            vec2 uv_l = clamp(texcoord + vec2(-atm_texel.x, 0.0), vec2(0.0), vec2(1.0));
            vec2 uv_r = clamp(texcoord + vec2( atm_texel.x, 0.0), vec2(0.0), vec2(1.0));
            vec2 uv_u = clamp(texcoord + vec2(0.0, -atm_texel.y), vec2(0.0), vec2(1.0));
            vec2 uv_d = clamp(texcoord + vec2(0.0,  atm_texel.y), vec2(0.0), vec2(1.0));

            float w_l = (textureLod(texture_depth, uv_l, 0.0).x == 0.0) ? 0.1125 : 0.0;
            float w_r = (textureLod(texture_depth, uv_r, 0.0).x == 0.0) ? 0.1125 : 0.0;
            float w_u = (textureLod(texture_depth, uv_u, 0.0).x == 0.0) ? 0.1125 : 0.0;
            float w_d = (textureLod(texture_depth, uv_d, 0.0).x == 0.0) ? 0.1125 : 0.0;
            float w_c = 0.55;
            float w_sum = w_c + w_l + w_r + w_u + w_d;

            vec4 c_l = max(textureLod(texture_atmosphere, uv_l, 0.0), vec4(0.0));
            vec4 c_r = max(textureLod(texture_atmosphere, uv_r, 0.0), vec4(0.0));
            vec4 c_u = max(textureLod(texture_atmosphere, uv_u, 0.0), vec4(0.0));
            vec4 c_d = max(textureLod(texture_atmosphere, uv_d, 0.0), vec4(0.0));
            vec4 smooth_color = (color * w_c + c_l * w_l + c_r * w_r + c_u * w_u + c_d * w_d) / max(w_sum, 1e-5);
            color = mix(color, smooth_color, cloud_smooth);
        }
        const bool is_light_probe = (0 != pushConstant._render_light_probe_mode);
        vec2 earth_hit = IntersectSphere(p_cam, eye_dir, ATMOSPHERE.bottom_radius);
        bool occluded_by_earth = (earth_hit.x > 0.0) && (cam_alt_km > 1.5) && !is_light_probe;

        if (!occluded_by_earth)
        {
            vec3 T_atm = ComputeCelestialTransmittance(p_cam, eye_dir);
            float cloud_vis = 1.0 - saturate(color.a);
            float space_vis = smoothstep(25.0, 90.0, cam_alt_km);
            float night_vis = 1.0 - smoothstep(-0.10, 0.08, sun_dir.y);

            // Precompute Moon disc occlusion mask so Milky Way stars never shine through the Moon body
            const float MOON_ANGULAR_RADIUS = 0.042;
            float VdotM = dot(eye_dir, moon_dir);
            float moon_angle = acos(clamp(VdotM, -1.0, 1.0));
            float moon_disc_geom = (!is_light_probe && VdotM > 0.90)
                ? (1.0 - smoothstep(MOON_ANGULAR_RADIUS - moon_aa, MOON_ANGULAR_RADIUS + moon_aa, moon_angle))
                : 0.0;

            float eclipse_progress = atmosphere_constants.eclipse_progress;
            float eclipse_totality = saturate(atmosphere_constants.eclipse_totality);
            bool eclipse_active = (abs(eclipse_progress) < 1.25)
                && (eclipse_totality > 0.001 || abs(eclipse_progress) < 1.15);

            // 1. Milky Way & Deep-Space Stars (Equirectangular 4K panorama behind atmosphere, clouds, and Moon)
            if (!is_light_probe && cloud_vis > 0.005)
            {
                float sky_luma = get_luminance(color.rgb);
                float eclipse_star_vis = smoothstep(0.60, 0.96, eclipse_totality) * 0.85;
                float star_vis = max(max(night_vis, eclipse_star_vis) * exp(-sky_luma * 6.5), space_vis * exp(-sky_luma * 2.0));
                if (star_vis > 0.005)
                {
                    float phi = atan(eye_dir.z, eye_dir.x);
                    float theta = asin(clamp(eye_dir.y, -1.0, 1.0));
                    vec2 mw_uv = vec2(phi * (1.0 / TWO_PI) + 0.5, 0.5 - theta * (1.0 / PI));
                    // Explicit mip 0 avoids atan() wraparound derivative seam and keeps pinpoint stars crisp
                    vec3 mw_srgb = textureLod(texture_milky_way, mw_uv, 0.0).rgb;
                    vec3 mw_linear = pow(max(mw_srgb, vec3(0.0)), vec3(2.2));

                    // Calm atmospheric scintillation (fades out in space vacuum)
                    float twinkle_phase = dot(floor(eye_dir * 420.0), vec3(12.9898, 78.233, 37.719));
                    float twinkle = mix(0.88 + 0.12 * sin(scene_constants.TIME * 2.4 + twinkle_phase), 1.0, space_vis);

                    // Natural lunar glare dimming around the Moon and atmospheric horizon extinction on the ground
                    float moon_glare_fade = mix(1.0 - exp(-moon_angle * 4.5) * 0.78, 1.0, space_vis);
                    float horizon_star_fade = mix(smoothstep(0.01, 0.20, eye_dir.y), 1.0, space_vis);

                    vec3 star_trans = mix(T_atm, vec3(1.0), space_vis * step(0.999, T_atm.r));
                    color.rgb += mw_linear * twinkle * star_vis * star_trans * cloud_vis * (1.0 - moon_disc_geom)
                        * moon_glare_fade * horizon_star_fade * mix(0.75, 1.25, space_vis) * cave_sky_fade;
                }
            }

            // 2. Full-Resolution HDR Sun Disc + Solar Corona (drives Karis Bloom & God Rays)
            const float SUN_CORONA_MIN_COS = 0.50;
            const float SUN_CORONA_FADE_END_COS = 0.95;
            const float SUN_DISC_GUARD_COS = 0.99;
            float VdotS = dot(eye_dir, sun_dir);
            if (VdotS > SUN_CORONA_MIN_COS && cloud_vis > 0.005)
            {
                const float SUN_ANGULAR_RADIUS = 0.022;
                float sun_angle = acos(clamp(VdotS, -1.0, 1.0));
                float sun_disc_mask = (VdotS > SUN_DISC_GUARD_COS)
                    ? (1.0 - smoothstep(SUN_ANGULAR_RADIUS - sun_aa, SUN_ANGULAR_RADIUS + sun_aa, sun_angle))
                    : 0.0;

                vec3 sun_disc_contrib = vec3(0.0);
                if (sun_disc_mask > 0.001)
                {
                    float sun_r = min(sun_angle / SUN_ANGULAR_RADIUS, 1.0);
                    float mu_sun = sqrt(max(0.0, 1.0 - sun_r * sun_r));
                    float mu_sun_limb = (mu_sun > 1e-6) ? pow(mu_sun, 0.45) : 0.0;
                    vec3 limb_tint = mix(vec3(1.0, 0.80, 0.56), vec3(1.0, 0.99, 0.96), mu_sun_limb);
                    float sun_core_intensity = is_light_probe ? 2.2 : 18.0;
                    sun_disc_contrib = sun_disc_mask * limb_tint * sun_core_intensity;
                }

                float sun_corona_fade = smoothstep(SUN_CORONA_MIN_COS, SUN_CORONA_FADE_END_COS, VdotS);
                float sun_corona = (exp(-sun_angle * 22.0) * 0.90 + exp(-sun_angle * 6.5) * 0.18) * sun_corona_fade;
                float corona_scale = is_light_probe ? 0.35 : 1.0;

                vec3 sun_color = light_data.LIGHT_COLOR.xyz * T_atm;
                vec3 eclipse_corona_contrib = vec3(0.0);
                if (!is_light_probe && eclipse_active)
                {
                    vec3 s_up_ref = (abs(sun_dir.y) < 0.98) ? vec3(0.0, 1.0, 0.0) : vec3(1.0, 0.0, 0.0);
                    vec3 sun_right = normalize(cross(s_up_ref, sun_dir));
                    vec3 sun_up = cross(sun_dir, sun_right);
                    vec2 sun_plane = vec2(dot(eye_dir, sun_right), dot(eye_dir, sun_up));
                    vec2 eclipse_axis = normalize(vec2(1.0, 0.35));
                    const float ECLIPSE_MOON_RADIUS = SUN_ANGULAR_RADIUS * 1.045;
                    vec2 eclipse_moon_center = eclipse_axis * (eclipse_progress * SUN_ANGULAR_RADIUS * 2.05);
                    vec2 from_eclipse_moon = sun_plane - eclipse_moon_center;
                    float eclipse_moon_dist = length(from_eclipse_moon);
                    float eclipse_moon_mask = 1.0 - smoothstep(ECLIPSE_MOON_RADIUS - sun_aa, ECLIPSE_MOON_RADIUS + sun_aa, eclipse_moon_dist);

                    sun_disc_contrib *= (1.0 - eclipse_moon_mask);
                    sun_corona *= mix(1.0, 0.10, eclipse_totality);

                    // Luminous Solar Corona & Chromosphere during totality (driven by T_atm, not dimmed sun light)
                    float totality_corona = smoothstep(0.72, 0.99, eclipse_totality);
                    if (totality_corona > 0.001)
                    {
                        float radial_out = max(0.0, eclipse_moon_dist - ECLIPSE_MOON_RADIUS);
                        float ang = atan(from_eclipse_moon.y, from_eclipse_moon.x);
                        float streamer = 0.62 + 0.38 * pow(abs(cos(ang - 0.32)), 2.2)
                            + 0.16 * sin(ang * 5.0 + 0.7) * exp(-radial_out * 14.0);
                        vec3 chromo_ring = vec3(1.25, 0.78, 0.88) * exp(-radial_out * 115.0) * 2.2;
                        vec3 outer_corona = vec3(0.84, 0.91, 1.06)
                            * (exp(-radial_out * 24.0) * 1.35 + exp(-radial_out * 7.5) * 0.28)
                            * max(streamer, 0.35);
                        eclipse_corona_contrib = (chromo_ring + outer_corona) * (1.0 - eclipse_moon_mask) * totality_corona * T_atm;
                    }

                    // Diamond Ring flash right before and after totality
                    float diamond_window = smoothstep(0.82, 0.93, eclipse_totality)
                        * (1.0 - smoothstep(0.965, 0.998, eclipse_totality));
                    if (diamond_window > 0.001)
                    {
                        vec2 bead_dir = -sign(eclipse_progress) * eclipse_axis;
                        vec2 bead_pos = bead_dir * SUN_ANGULAR_RADIUS;
                        float bead_dist = length(sun_plane - bead_pos);
                        float bead_flash = (exp(-bead_dist * 170.0) * 14.0 + exp(-bead_dist * 38.0) * 1.6) * diamond_window;
                        eclipse_corona_contrib += vec3(1.0, 0.96, 0.88) * bead_flash * (1.0 - eclipse_moon_mask * 0.75) * T_atm;
                    }
                }
                vec3 sun_contrib = (sun_disc_contrib + sun_corona * vec3(1.0, 0.92, 0.78) * corona_scale) * sun_color
                    + eclipse_corona_contrib;
                color.rgb += sun_contrib * cloud_vis * cave_sky_fade;
            }

            // 3. Full-Resolution Textured Moon (15-day lunar phase terminator + earthshine) + Lunar Halo
            const float MOON_HALO_MIN_COS = 0.50;
            const float MOON_HALO_FADE_END_COS = 0.95;
            if (!is_light_probe && VdotM > MOON_HALO_MIN_COS && cloud_vis > 0.005)
            {
                float moon_phase = fract(atmosphere_constants.moon_phase);
                float phase_angle = moon_phase * 6.2831853;
                float moon_illum = 0.5 - 0.5 * cos(phase_angle);

                // Soft silver-blue Lunar Halo scaled by illuminated phase (dim at New Moon, bright at Full Moon)
                float halo_atm = mix(1.0, 0.20, space_vis);
                float moon_halo_fade = smoothstep(MOON_HALO_MIN_COS, MOON_HALO_FADE_END_COS, VdotM);
                float moon_halo = (exp(-moon_angle * 16.0) * 0.28 + exp(-moon_angle * 5.5) * 0.08)
                    * moon_halo_fade * halo_atm * max(night_vis, space_vis * 0.40)
                    * mix(0.10, 1.0, moon_illum);
                color.rgb += vec3(0.72, 0.82, 0.98) * T_atm * moon_halo * cloud_vis * cave_sky_fade;

                if (moon_disc_geom > 0.001)
                {
                    vec3 up_ref = (abs(moon_dir.y) < 0.98) ? vec3(0.0, 1.0, 0.0) : vec3(1.0, 0.0, 0.0);
                    vec3 moon_right = normalize(cross(up_ref, moon_dir));
                    vec3 moon_up = cross(moon_dir, moon_right);

                    vec2 moon_plane = vec2(dot(eye_dir, moon_right), dot(eye_dir, moon_up)) / sin(MOON_ANGULAR_RADIUS);
                    float moon_r2 = dot(moon_plane, moon_plane);

                    if (moon_r2 < 1.08)
                    {
                        vec2 moon_uv = clamp(moon_plane * 0.5 + 0.5, vec2(0.002), vec2(0.998));
                        vec2 moon_tex_size = max(vec2(textureSize(texture_moon, 0)), vec2(1.0));
                        float moon_texels_per_px = (pixel_angular_size / (2.0 * MOON_ANGULAR_RADIUS)) * max(moon_tex_size.x, moon_tex_size.y);
                        float moon_lod = max(log2(max(moon_texels_per_px, 1.0)), 0.0);
                        vec4 moon_tex = textureLod(texture_moon, moon_uv, moon_lod);
                        vec3 moon_albedo = pow(max(moon_tex.rgb, vec3(0.0)), vec3(2.2));

                        // Spherical limb darkening + lunar phase terminator; unlit side blends cleanly into atmosphere
                        float moon_z = sqrt(max(0.0, 1.0 - min(moon_r2, 1.0)));
                        vec3 moon_normal = normalize(vec3(moon_plane.x, moon_plane.y, moon_z));
                        vec3 moon_light_local = normalize(vec3(sin(phase_angle), 0.12, -cos(phase_angle)));
                        float ndl = dot(moon_normal, moon_light_local);
                        float lit_terminator = smoothstep(-0.06, 0.14, ndl);
                        float relief = mix(0.76, 1.12, saturate(ndl));
                        float crescent_factor = pow(clamp(1.0 - moon_illum, 0.0, 1.0), 3.0);
                        float earthshine = 0.0025 * crescent_factor * max(night_vis, space_vis * 0.5);
                        float moon_shade = lit_terminator * relief + earthshine;
                        float limb_dark = (moon_z > 1e-6) ? pow(moon_z, 0.28) : 0.0;

                        float moon_mask = moon_disc_geom * moon_tex.a;
                        float moon_brightness = mix(0.65, 2.35, max(night_vis, space_vis));
                        vec3 moon_tint = vec3(0.98, 0.97, 0.95);
                        vec3 moon_lit = moon_albedo * moon_shade * limb_dark * moon_tint * moon_brightness * T_atm;
                        // Additive composite over foreground atmospheric inscatter & halo (stars are already occluded above)
                        color.rgb += moon_lit * moon_mask * cloud_vis * cave_sky_fade;
                    }
                }
            }
        }

        color.rgb = mix(atmosphere_constants.fog_tint, color.rgb, cave_sky_fade);
        fs_output = vec4(max(color.rgb, vec3(0.0)), 1.0);
        return;
    }

    float linear_depth = device_depth_to_linear_depth(view_constants.NEAR_FAR.x, view_constants.NEAR_FAR.y, device_depth);
    float distance_ratio = clamp(linear_depth / view_constants.NEAR_FAR.y, 0.0, 1.0);
    float inscatter_factor = (distance_ratio > 0.0) ? pow(distance_ratio, atmosphere_constants.inscatter_power) : 0.0;
    vec3 inscatter_color = textureLod(texture_inscatter, texcoord, 0.0).xyz * inscatter_factor;

    // Near/mid-range Exponential Height Fog + Sun/Moon-Tinted Aerial Perspective (fades out at high altitude / space)
    vec4 relative_pos = relative_world_from_device_depth(view_constants.INV_VIEW_ORIGIN_PROJECTION, texcoord, device_depth);
    float ray_dist = length(relative_pos.xyz);
    float world_y = relative_pos.y + view_constants.CAMERA_POSITION.y;
    float height_above_sea = max(0.0, world_y - scene_constants.SEA_HEIGHT);
    float height_falloff = exp(-height_above_sea * 0.015);
    float alt_fog_fade = 1.0 - smoothstep(3.5, 16.0, cam_alt_km);

    const float FOG_MAX_OPACITY = 0.72;
    float fog_dist = max(0.0, ray_dist - atmosphere_constants.fog_start_distance);
    float fog_factor = clamp(1.0 - exp(-fog_dist * atmosphere_constants.fog_density * mix(0.45, 1.0, height_falloff)), 0.0, FOG_MAX_OPACITY) * alt_fog_fade;

    float sun_amount = saturate(dot(eye_dir, sun_dir));
    float moon_amount = saturate(dot(eye_dir, moon_dir));
    float sun_height = smoothstep(-0.08, 0.25, sun_dir.y);
    float sunset_factor = smoothstep(-0.08, 0.04, sun_dir.y) * (1.0 - smoothstep(0.08, 0.30, sun_dir.y));
    float night_factor = (1.0 - smoothstep(-0.10, 0.06, sun_dir.y)) * smoothstep(-0.04, 0.18, moon_dir.y);
    float weather_scale = clamp(get_luminance(light_data.LIGHT_COLOR.xyz) / 1.2, 0.25, 1.5);

    // Blend aerial fog toward sky color with warm sunset haze, sunlit Mie glow, and cool night moonlight glow
    // Smoothly gate sky haze across horizon and suppress outdoor sky bleed inside dark caves
    vec3 sunset_haze = vec3(1.10, 0.56, 0.32) * weather_scale * 0.55;
    float sky_haze_mix = smoothstep(-0.08, 0.12, eye_dir.y) * 0.65 * cave_sky_fade;
    vec3 base_fog_tint = atmosphere_constants.fog_tint * mix(1.0, 0.65 * weather_scale, cave_sky_fade);
    vec3 day_haze = mix(base_fog_tint, color.xyz * 0.85, sky_haze_mix);
    day_haze = mix(day_haze, sunset_haze, sunset_factor * 0.45 * cave_sky_fade);
    vec3 night_haze = mix(atmosphere_constants.fog_tint, scene_constants.MOON_LIGHT_COLOR * 0.35, cave_sky_fade);
    float sun_a2 = sun_amount * sun_amount;
    float moon_a2 = moon_amount * moon_amount;
    vec3 sun_glow = vec3(1.15, 0.88, 0.58) * light_data.LIGHT_COLOR.xyz * (sun_a2 * sun_a2 * sun_a2) * 0.45 * sun_height * cave_sky_fade;
    vec3 moon_glow = scene_constants.MOON_LIGHT_COLOR * (moon_a2 * moon_a2 * moon_a2) * 0.35 * night_factor * cave_sky_fade;
    vec3 aerial_fog_color = mix(night_haze, day_haze, sun_height) + sun_glow + moon_glow;

    float far_blend = saturate(distance_ratio * distance_ratio) * alt_fog_fade;
    float final_alpha = saturate(max(far_blend, fog_factor));

    // PreMultipliedAlpha blending: src_color * 1.0 + dst_color * (1.0 - src_alpha)
    vec3 far_sky_color = mix(atmosphere_constants.fog_tint, color.xyz, cave_sky_fade);
    vec3 fog_contribution = mix(aerial_fog_color, far_sky_color, far_blend) * final_alpha;
    vec3 out_rgb = fog_contribution + (inscatter_color * cave_sky_fade) * (1.0 - final_alpha);

    // Composite clouds that lie strictly in front of distant terrain (e.g., flying inside/above cloud deck)
    float fg_cloud_alpha = saturate(color.a) * smoothstep(0.5, 1.5, cam_alt_km);
    if (fg_cloud_alpha > 0.001)
    {
        out_rgb = color.xyz * fg_cloud_alpha + out_rgb * (1.0 - fg_cloud_alpha);
        final_alpha = saturate(fg_cloud_alpha + final_alpha * (1.0 - fg_cloud_alpha));
    }

    fs_output.xyz = out_rgb;
    fs_output.w = final_alpha;
}
