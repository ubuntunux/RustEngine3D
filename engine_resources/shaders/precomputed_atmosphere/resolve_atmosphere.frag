#version 450
#extension GL_ARB_separate_shader_objects : enable
#extension GL_GOOGLE_include_directive : enable

#include "../common/scene_constants.glsl"
#include "../common/utility.glsl"
#include "atmosphere_predefined.glsl"
#include "render_atmosphere_common.glsl"

layout(binding = 0) uniform SceneConstants
{
    SCENE_CONSTANTS scene_constants;
};
layout(binding = 1) uniform ViewConstants
{
    VIEW_CONSTANTS view_constants;
};
layout(binding = 3) uniform AtmosphereConstants
{
    ATMOSPHERE_CONSTANTS atmosphere_constants;
};

layout(binding = 4) uniform sampler2D texture_scene_depth;
layout(binding = 5) uniform sampler2D texture_input;
layout(binding = 6) uniform sampler2D texture_prev_resolve;

layout(location = 0) in VERTEX_OUTPUT vs_output;
layout(location = 0) out vec4 outColor;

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

vec3 RGBToYCoCg(vec3 rgb)
{
    float Y  = dot(rgb, vec3( 0.25,  0.50,  0.25));
    float Co = dot(rgb, vec3( 0.50,  0.00, -0.50));
    float Cg = dot(rgb, vec3(-0.25,  0.50, -0.25));
    return vec3(Y, Co, Cg);
}

vec3 YCoCgToRGB(vec3 ycocg)
{
    float Y  = ycocg.x;
    float Co = ycocg.y;
    float Cg = ycocg.z;
    return max(vec3(Y + Co - Cg, Y + Cg, Y - Co - Cg), vec3(0.0));
}

vec3 ClipAABB(vec3 aabbMin, vec3 aabbMax, vec3 prevSample)
{
    vec3 p_clip = 0.5 * (aabbMax + aabbMin);
    vec3 e_clip = max(0.5 * (aabbMax - aabbMin), vec3(1e-5));

    vec3 v_clip = prevSample - p_clip;
    vec3 v_unit = v_clip / e_clip;
    vec3 a_unit = abs(v_unit);
    float ma_unit = max(a_unit.x, max(a_unit.y, a_unit.z));

    if (ma_unit > 1.0)
    {
        return p_clip + v_clip / ma_unit;
    }
    return prevSample;
}

// 5-tap bilinear Catmull-Rom history filter with anti-ringing neighborhood clamp
vec4 SampleHistoryCatmullRom(vec2 uv, vec2 tex_size, vec2 inv_tex_size)
{
    vec2 sample_pos = uv * tex_size;
    vec2 tex_pos1 = floor(sample_pos - 0.5) + 0.5;
    vec2 f = sample_pos - tex_pos1;

    vec2 w0 = f * (-0.5 + f * (1.0 - 0.5 * f));
    vec2 w1 = 1.0 + f * f * (-2.5 + 1.5 * f);
    vec2 w2 = f * (0.5 + f * (2.0 - 1.5 * f));
    vec2 w3 = f * f * (-0.5 + 0.5 * f);

    vec2 w12 = w1 + w2;
    vec2 offset12 = w2 / max(w12, vec2(1e-5));

    vec2 min_uv = 0.5 * inv_tex_size;
    vec2 max_uv = 1.0 - min_uv;
    vec2 tex_pos0 = clamp((tex_pos1 - 1.0) * inv_tex_size, min_uv, max_uv);
    vec2 tex_pos3 = clamp((tex_pos1 + 2.0) * inv_tex_size, min_uv, max_uv);
    vec2 tex_pos12 = clamp((tex_pos1 + offset12) * inv_tex_size, min_uv, max_uv);

    vec4 c0 = max(textureLod(texture_prev_resolve, vec2(tex_pos12.x, tex_pos0.y), 0.0), vec4(0.0));
    vec4 c1 = max(textureLod(texture_prev_resolve, vec2(tex_pos0.x, tex_pos12.y), 0.0), vec4(0.0));
    vec4 c2 = max(textureLod(texture_prev_resolve, vec2(tex_pos12.x, tex_pos12.y), 0.0), vec4(0.0));
    vec4 c3 = max(textureLod(texture_prev_resolve, vec2(tex_pos3.x, tex_pos12.y), 0.0), vec4(0.0));
    vec4 c4 = max(textureLod(texture_prev_resolve, vec2(tex_pos12.x, tex_pos3.y), 0.0), vec4(0.0));

    float cw0 = w12.x * w0.y;
    float cw1 = w0.x * w12.y;
    float cw2 = w12.x * w12.y;
    float cw3 = w3.x * w12.y;
    float cw4 = w12.x * w3.y;

    vec4 filtered = (c0 * cw0 + c1 * cw1 + c2 * cw2 + c3 * cw3 + c4 * cw4) / max(cw0 + cw1 + cw2 + cw3 + cw4, 1e-5);
    vec4 min_tap = min(c2, min(min(c0, c1), min(c3, c4)));
    vec4 max_tap = max(c2, max(max(c0, c1), max(c3, c4)));
    return clamp(filtered, min_tap, max_tap);
}

void main()
{
    vec2 uv = vs_output.uv;
    vec2 tex_size = max(vec2(textureSize(texture_input, 0)), vec2(1.0));
    vec2 inv_tex_size = 1.0 / tex_size;
    vec2 min_uv = 0.5 * inv_tex_size;
    vec2 max_uv = 1.0 - min_uv;

    vec4 center_rgba = max(textureLod(texture_input, uv, 0.0), vec4(0.0));
    center_rgba.rgb = min(center_rgba.rgb, vec3(65000.0));
    center_rgba.a = saturate(center_rgba.a);

    float center_depth = textureLod(texture_scene_depth, uv, 0.0).x;
    bool is_sky = (center_depth == 0.0);

    // Camera position in Earth-centered km (consistent with render_atmosphere.frag)
    vec3 p_cam_raw = view_constants.CAMERA_POSITION.xyz * ATMOSPHERE_RATIO - atmosphere_constants.earth_center;
    float p_cam_raw_r = length(p_cam_raw);
    vec3 p_cam = (p_cam_raw_r < ATMOSPHERE.bottom_radius + 0.01)
        ? normalize(p_cam_raw_r > 0.001 ? p_cam_raw : vec3(0.0, 1.0, 0.0)) * (ATMOSPHERE.bottom_radius + 0.01)
        : p_cam_raw;
    float cam_alt_km = max(0.0, length(p_cam) - ATMOSPHERE.bottom_radius);

    // Ground-level foreground pixels only carry smooth precomputed sky LUT radiance (no jittered clouds),
    // so skip temporal neighborhood/Catmull-Rom taps on the majority of the screen.
    if (!is_sky && cam_alt_km < 0.5)
    {
        outColor = center_rgba;
        return;
    }

    // Analytical reprojection for sky & spherical cloud shell (eliminates zero-velocity ghosting and foreground dilation bleed)
    vec3 eye_dir = normalize(vs_output.eye_ray);

    float reproj_dist_m = 50000.0;
    if (!is_sky)
    {
        reproj_dist_m = clamp(
            device_depth_to_linear_depth(view_constants.NEAR_FAR.x, view_constants.NEAR_FAR.y, center_depth),
            view_constants.NEAR_FAR.x,
            view_constants.NEAR_FAR.y
        );
    }
    else
    {
        float R_cloud_mid = ATMOSPHERE.bottom_radius
            + (atmosphere_constants.cloud_altitude + atmosphere_constants.cloud_height * 0.5) * ATMOSPHERE_RATIO;
        vec2 hit_mid = IntersectSphere(p_cam, eye_dir, R_cloud_mid);
        float t_km = (hit_mid.x > 0.0) ? hit_mid.x : hit_mid.y;
        if (t_km > 0.0)
        {
            reproj_dist_m = clamp(t_km / ATMOSPHERE_RATIO, 500.0, 500000.0);
        }
    }

    vec3 prev_rel = eye_dir * reproj_dist_m + (view_constants.CAMERA_POSITION.xyz - view_constants.CAMERA_POSITION_PREV.xyz);
    vec4 prev_clip = view_constants.VIEW_ORIGIN_PROJECTION_PREV * vec4(prev_rel, 1.0);
    vec2 prev_uv = (prev_clip.w > 1e-4) ? ((prev_clip.xy / prev_clip.w) * 0.5 + 0.5) : vec2(-1.0);
    bool offscreen = (prev_clip.w <= 1e-4) || any(lessThan(prev_uv, vec2(0.0))) || any(greaterThan(prev_uv, vec2(1.0)));

    if (offscreen || scene_constants.ELAPSED_FRAME <= 1u)
    {
        outColor = center_rgba;
        return;
    }

    // Class-matched 5-tap cross neighborhood statistics (reusing center tap) so foreground geometry does not pollute sky cloud AABB
    vec3 center_ycocg = RGBToYCoCg(center_rgba.rgb);
    vec3 m1 = center_ycocg;
    vec3 m2 = center_ycocg * center_ycocg;
    float stat_count = 1.0;
    float alpha_min = center_rgba.a;
    float alpha_max = center_rgba.a;

    const vec2 cross_offsets[4] = vec2[4](
        vec2(-1.0,  0.0),
        vec2( 1.0,  0.0),
        vec2( 0.0, -1.0),
        vec2( 0.0,  1.0)
    );
    for (int k = 0; k < 4; ++k)
    {
        vec2 tap_uv = clamp(uv + cross_offsets[k] * inv_tex_size, min_uv, max_uv);
        float tap_depth = textureLod(texture_scene_depth, tap_uv, 0.0).x;
        bool tap_is_sky = (tap_depth == 0.0);
        if (tap_is_sky != is_sky)
        {
            continue;
        }

        vec4 tap_rgba = max(textureLod(texture_input, tap_uv, 0.0), vec4(0.0));
        vec3 tap_rgb = min(tap_rgba.rgb, vec3(65000.0));
        float tap_alpha = saturate(tap_rgba.a);

        vec3 tap_ycocg = RGBToYCoCg(tap_rgb);
        m1 += tap_ycocg;
        m2 += tap_ycocg * tap_ycocg;
        stat_count += 1.0;

        alpha_min = min(alpha_min, tap_alpha);
        alpha_max = max(alpha_max, tap_alpha);
    }

    float inv_count = 1.0 / max(stat_count, 1.0);
    vec3 mu = m1 * inv_count;
    vec3 sigma = sqrt(max(m2 * inv_count - mu * mu, vec3(0.0)));

    float vel_px = length((uv - prev_uv) * tex_size);
    vec4 prev_rgba = (vel_px < 0.05)
        ? max(textureLod(texture_prev_resolve, prev_uv, 0.0), vec4(0.0))
        : SampleHistoryCatmullRom(prev_uv, tex_size, inv_tex_size);
    prev_rgba.a = saturate(prev_rgba.a);

    float motion_factor = saturate(vel_px / 24.0);
    float gamma = mix(1.35, 0.90, motion_factor);

    vec3 aabb_min = mu - gamma * sigma;
    vec3 aabb_max = mu + gamma * sigma;
    vec3 prev_ycocg = RGBToYCoCg(prev_rgba.rgb);
    vec3 clipped_ycocg = ClipAABB(aabb_min, aabb_max, prev_ycocg);
    vec3 clipped_prev = YCoCgToRGB(clipped_ycocg);

    float clip_delta = length(prev_ycocg - clipped_ycocg) / max(abs(mu.x) + 0.15, 0.15);
    float disocclusion = saturate(clip_delta * 0.45);

    // Stronger temporal accumulation on sky/clouds to integrate Golden-Ratio raymarch jitter cleanly
    float curr_blend = mix(0.09, 0.24, motion_factor);
    curr_blend = max(curr_blend, disocclusion * 0.42);
    // Reject history cleanly if current pixel is on a sky/foreground boundary with few same-class neighbors
    if (stat_count < 3.0)
    {
        curr_blend = max(curr_blend, 0.35);
    }
    float history_weight = saturate(1.0 - curr_blend);

    float w_curr = curr_blend / (1.0 + get_luminance(center_rgba.rgb));
    float w_prev = history_weight / (1.0 + get_luminance(clipped_prev));
    vec3 resolved_rgb = (center_rgba.rgb * w_curr + clipped_prev * w_prev) / max(w_curr + w_prev, 1e-5);
    float resolved_alpha = mix(center_rgba.a, clamp(prev_rgba.a, alpha_min, alpha_max), history_weight);

    outColor = vec4(max(resolved_rgb, vec3(0.0)), saturate(resolved_alpha));
}
