#version 450
#extension GL_ARB_separate_shader_objects : enable
#extension GL_GOOGLE_include_directive : enable

#include "scene_constants.glsl"
#include "utility.glsl"
#include "blending.glsl"
#include "render_quad_common.glsl"

layout(constant_id = 0) const uint SPEC_RENDER_OPTION = 0xffffffffu;

layout(binding = 0) uniform sampler2D textureColor;
layout(binding = 1) uniform sampler2D textureBloom0;
layout(binding = 2) uniform sampler2D textureColorGradingLut;
layout(binding = 3) uniform SceneConstants
{
    SCENE_CONSTANTS scene_constants;
};
layout(binding = 4) uniform ViewConstants
{
    VIEW_CONSTANTS view_constants;
};
layout(binding = 5) uniform LightData
{
    LIGHT_DATA light_data;
};
layout(binding = 6) uniform sampler2D textureSceneDepth;
layout(binding = 7) uniform sampler2D textureSceneNormal;
layout(binding = 8) uniform sampler2D textureSceneColor;

layout(push_constant) uniform PushConstant_RenderFinal
{
    uint _tone_mapping_mode;
    float _exposure;
    float _rcas_sharpness;
    float _color_grading_strength;
} pushConstant;

layout(location = 0) in VERTEX_OUTPUT vs_output;
layout(location = 0) out vec4 outColor;

#define TONEMAP_MODE_AGX 0u
#define TONEMAP_MODE_ACES_FILMIC 1u

// Compress HDR [0, inf) into [0, 1) so AMD RCAS operates cleanly without specular ringing
vec3 RcasCompress(vec3 hdr)
{
    vec3 c = max(hdr, vec3(0.0));
    return c / (1.0 + c);
}

vec3 RcasExpand(vec3 comp)
{
    vec3 c = clamp(comp, vec3(0.0), vec3(0.9999));
    return c / (1.0 - c);
}

// AMD FidelityFX RCAS (Robust Contrast Adaptive Sharpening) with noise suppression
vec3 SampleRCAS(vec2 texCoord, float sharpness)
{
    if (sharpness <= 0.001)
    {
        return max(textureLod(textureColor, texCoord, 0.0).rgb, vec3(0.0));
    }

    ivec2 tex_size = textureSize(textureColor, 0);
    ivec2 max_px = max(tex_size - ivec2(1), ivec2(0));
    ivec2 p = clamp(ivec2(texCoord * vec2(tex_size)), ivec2(0), max_px);

    vec3 b = RcasCompress(texelFetch(textureColor, clamp(p + ivec2( 0, -1), ivec2(0), max_px), 0).rgb);
    vec3 d = RcasCompress(texelFetch(textureColor, clamp(p + ivec2(-1,  0), ivec2(0), max_px), 0).rgb);
    vec3 e = RcasCompress(texelFetch(textureColor, p, 0).rgb);
    vec3 f = RcasCompress(texelFetch(textureColor, clamp(p + ivec2( 1,  0), ivec2(0), max_px), 0).rgb);
    vec3 h = RcasCompress(texelFetch(textureColor, clamp(p + ivec2( 0,  1), ivec2(0), max_px), 0).rgb);

    float bL = b.g * 0.5 + (b.r + b.b) * 0.25;
    float dL = d.g * 0.5 + (d.r + d.b) * 0.25;
    float eL = e.g * 0.5 + (e.r + e.b) * 0.25;
    float fL = f.g * 0.5 + (f.r + f.b) * 0.25;
    float hL = h.g * 0.5 + (h.r + h.b) * 0.25;

    float nz = 0.25 * (bL + dL + fL + hL) - eL;
    float luma_range = max(max(max(bL, dL), max(fL, hL)), eL) - min(min(min(bL, dL), min(fL, hL)), eL);
    nz = saturate(abs(nz) / max(luma_range, 1e-5));
    nz = -0.5 * nz + 1.0;

    vec3 mn4 = min(min(b, d), min(f, h));
    vec3 mx4 = max(max(b, d), max(f, h));
    vec3 mn = min(mn4, e);
    vec3 mx = max(mx4, e);

    vec3 hit_min = mn / max(4.0 * mx4, vec3(1e-5));
    vec3 hit_max = (1.0 - mx) / max(4.0 * (1.0 - mn4), vec3(1e-5));
    vec3 lobe_rgb = max(-hit_min, -hit_max);
    float lobe = max(lobe_rgb.r, max(lobe_rgb.g, lobe_rgb.b));

    const float FSR_RCAS_LIMIT = 0.1875;
    float w = clamp(lobe, -FSR_RCAS_LIMIT, 0.0) * saturate(sharpness) * nz;
    vec3 sharpened_comp = (e + w * (b + d + f + h)) / (1.0 + 4.0 * w);
    return RcasExpand(sharpened_comp);
}

// 3x3 tent filter sample for CoD Dual-Filter Bloom upsampling
vec3 SampleBloomTent(vec2 uv, float mip_level)
{
    vec2 mip_size = max(vec2(textureSize(textureBloom0, int(mip_level))), vec2(1.0));
    vec2 d = 1.0 / mip_size;
    vec3 c = textureLod(textureBloom0, uv, mip_level).rgb * 4.0;
    c += (textureLod(textureBloom0, uv + vec2(-d.x,  0.0), mip_level).rgb
        + textureLod(textureBloom0, uv + vec2( d.x,  0.0), mip_level).rgb
        + textureLod(textureBloom0, uv + vec2( 0.0, -d.y), mip_level).rgb
        + textureLod(textureBloom0, uv + vec2( 0.0,  d.y), mip_level).rgb) * 2.0;
    c += textureLod(textureBloom0, uv + vec2(-d.x, -d.y), mip_level).rgb
        + textureLod(textureBloom0, uv + vec2( d.x, -d.y), mip_level).rgb
        + textureLod(textureBloom0, uv + vec2(-d.x,  d.y), mip_level).rgb
        + textureLod(textureBloom0, uv + vec2( d.x,  d.y), mip_level).rgb;
    return max(c * (1.0 / 16.0), vec3(0.0));
}

// Center-weighted auto-focus far/near Bokeh Depth of Field (12-tap Vogel disk with foreground bleed rejection)
vec3 ApplyDepthOfField(vec2 texCoord, vec3 sharpColor, float dof_intensity)
{
    if (dof_intensity <= 0.001)
    {
        return sharpColor;
    }
    float center_raw = textureLod(textureSceneDepth, texCoord, 0.0).x;
    // Reverse-Z: sky / celestial bodies (stars, Moon, Sun, outer space) have depth == 0.0; never blur them with DoF
    if (center_raw <= 0.0)
    {
        return sharpColor;
    }
    float pixel_linear = device_depth_to_linear_depth(view_constants.NEAR_FAR.x, view_constants.NEAR_FAR.y, center_raw);

    // Stabilized 5-tap center-screen focus metering
    float focus_depth = 0.0;
    float focus_weight = 0.0;
    const vec2 focus_offsets[5] = vec2[5](
        vec2(0.0, 0.0), vec2(0.03, 0.0), vec2(-0.03, 0.0), vec2(0.0, 0.03), vec2(0.0, -0.03)
    );
    for (int i = 0; i < 5; ++i)
    {
        float fd = textureLod(textureSceneDepth, vec2(0.5) + focus_offsets[i], 0.0).x;
        if (fd > 0.0)
        {
            float fl = device_depth_to_linear_depth(view_constants.NEAR_FAR.x, view_constants.NEAR_FAR.y, fd);
            float w = (i == 0) ? 2.0 : 1.0;
            focus_depth += clamp(fl, 3.0, 45.0) * w;
            focus_weight += w;
        }
    }
    focus_depth = (focus_weight > 0.0) ? (focus_depth / focus_weight) : 16.0;

    float far_coc = smoothstep(focus_depth * 1.45 + 6.0, focus_depth * 4.0 + 45.0, pixel_linear);
    float near_coc = smoothstep(min(focus_depth * 0.45, 2.2), 0.5, pixel_linear) * 0.45;
    float coc = max(far_coc, near_coc);
    if (coc <= 0.01)
    {
        return sharpColor;
    }

    const int DOF_TAPS = 12;
    const float GOLDEN_ANGLE = 2.39996323;
    vec2 tex_size = max(vec2(textureSize(textureColor, 0)), vec2(1.0));
    vec2 max_radius_uv = (6.5 * coc * dof_intensity) / tex_size;
    float angle_offset = interleaved_gradient_noise(ivec2(gl_FragCoord.xy)) * TWO_PI;

    vec3 sum_color = sharpColor;
    float sum_weight = 1.0;
    for (int i = 0; i < DOF_TAPS; ++i)
    {
        float r = sqrt((float(i) + 0.5) / float(DOF_TAPS));
        float theta = float(i) * GOLDEN_ANGLE + angle_offset;
        vec2 sample_uv = clamp(texCoord + vec2(cos(theta), sin(theta)) * r * max_radius_uv, vec2(0.0), vec2(1.0));
        float sample_raw = textureLod(textureSceneDepth, sample_uv, 0.0).x;
        float sample_linear = (sample_raw > 0.0)
            ? device_depth_to_linear_depth(view_constants.NEAR_FAR.x, view_constants.NEAR_FAR.y, sample_raw)
            : 200.0;
        // Reject sharp foreground samples so silhouettes stay crisp against blurred backgrounds
        float sample_far_coc = smoothstep(focus_depth * 1.35 + 4.0, focus_depth * 3.8 + 40.0, sample_linear);
        float w = (sample_linear >= pixel_linear - 0.5) ? 1.0 : sample_far_coc;
        if (w > 0.01)
        {
            vec3 sample_rgb = max(textureLod(textureColor, sample_uv, 0.0).rgb, vec3(0.0));
            // Gentle Karis weighting keeps specular bokeh smooth
            w /= (1.0 + get_luminance(sample_rgb) * 0.15);
            sum_color += sample_rgb * w;
            sum_weight += w;
        }
    }
    return mix(sharpColor, sum_color / max(sum_weight, 1e-5), saturate(coc * clamp(dof_intensity, 0.0, 1.5)));
}

// Screen-Space Radial God Rays (Sun & Night Moon Light Shafts) occluded by SceneDepth
vec3 ComputeGodRays(vec2 texCoord, ivec2 noiseCoord)
{
    // Fade out atmospheric shafts in upper atmosphere / outer space and dark caves
    float cam_alt_fade = 1.0 - smoothstep(8000.0, 35000.0, max(view_constants.CAMERA_POSITION.y, 0.0));
    float cave_fade = smoothstep(0.08, 0.20, get_luminance(light_data.LIGHT_COLOR.xyz));
    cam_alt_fade *= cave_fade;
    if (cam_alt_fade <= 0.005)
    {
        return vec3(0.0);
    }

    vec3 sun_dir = normalize(-light_data.LIGHT_DIRECTION);
    vec3 moon_dir = -sun_dir;
    bool is_moon_shaft = (sun_dir.y <= -0.02);
    vec3 L = is_moon_shaft ? moon_dir : sun_dir;

    if (is_moon_shaft && moon_dir.y <= 0.04)
    {
        return vec3(0.0);
    }

    vec4 light_clip = view_constants.PROJECTION * view_constants.VIEW_ORIGIN * vec4(L, 0.0);
    if (light_clip.w <= 0.001)
    {
        return vec3(0.0);
    }

    vec2 light_uv = (light_clip.xy / light_clip.w) * 0.5 + 0.5;
    vec3 cam_forward = normalize(vec3(
        view_constants.VIEW_ORIGIN[0][2],
        view_constants.VIEW_ORIGIN[1][2],
        view_constants.VIEW_ORIGIN[2][2]
    ));
    float facing = saturate(dot(cam_forward, L));
    float elev_weight = is_moon_shaft
        ? (smoothstep(0.04, 0.20, moon_dir.y) * smoothstep(-0.02, -0.10, sun_dir.y))
        : smoothstep(-0.02, 0.12, sun_dir.y);
    float angle_weight = pow(facing, 1.8) * elev_weight * cam_alt_fade;
    if (angle_weight <= 0.005)
    {
        return vec3(0.0);
    }

    vec2 scene_size = max(vec2(textureSize(textureSceneDepth, 0)), vec2(1.0));
    float aspect = scene_size.x / scene_size.y;
    float pixel_dist_to_light = length((texCoord - light_uv) * vec2(aspect, 1.0));
    float pixel_radial_falloff = exp(-pixel_dist_to_light * 0.85);

    // Fade shafts smoothly to 0 before MAX_RAY_UV so the ray clamp never forms a circular dotted ring
    vec2 delta_to_light = light_uv - texCoord;
    float ray_len = length(delta_to_light);
    const float MAX_RAY_UV = 0.78;
    float ray_len_fade = 1.0 - smoothstep(MAX_RAY_UV * 0.45, MAX_RAY_UV, ray_len);
    float radial_env = saturate((pixel_radial_falloff - 0.01) / 0.99) * ray_len_fade;
    if (radial_env <= 0.002)
    {
        return vec3(0.0);
    }

    const int SHAFT_SAMPLES = 24;
    const float DENSITY = 0.92;
    const float DECAY = 0.945;
    vec2 step_uv = (delta_to_light * DENSITY) / float(SHAFT_SAMPLES);
    float jitter = interleaved_gradient_noise(noiseCoord);
    vec2 sample_uv = texCoord + step_uv * jitter;

    bool is_foreground = (textureLod(textureSceneDepth, texCoord, 0.0).x > 0.00001);
    float shaft_mip = min(3.0, float(max(textureQueryLevels(textureSceneColor) - 1, 0)));

    float illumination_decay = 1.0;
    vec3 shaft_accum = vec3(0.0);
    // Subtract ambient sky floor so bright Sun/corona (or Moon) drives crisp shafts without washing out distant shadows
    float sky_threshold = is_moon_shaft ? 0.04 : 0.75;

    for (int i = 0; i < SHAFT_SAMPLES; ++i)
    {
        if (sample_uv.x < 0.0 || sample_uv.x > 1.0 || sample_uv.y < 0.0 || sample_uv.y > 1.0)
        {
            break;
        }
        float d = textureLod(textureSceneDepth, sample_uv, 0.0).x;
        // Reverse-Z: sky has depth == 0.0
        if (d <= 0.00001)
        {
            // Sample coarser mip and cap HDR spikes so small Sun disc does not alias into speckled arcs
            vec3 sky_sample = clamp(textureLod(textureSceneColor, sample_uv, shaft_mip).rgb, vec3(0.0), vec3(4.0));
            float sample_luma = get_luminance(sky_sample);
            float excess = max(sample_luma - sky_threshold, 0.0) / max(sample_luma, 1e-4);
            float sample_dist = length((sample_uv - light_uv) * vec2(aspect, 1.0));
            float sun_radial = exp(-sample_dist * 2.2) * 0.75 + exp(-sample_dist * 0.9) * 0.25;
            vec2 edge_fade = smoothstep(vec2(0.0), vec2(0.08), sample_uv) * smoothstep(vec2(1.0), vec2(0.92), sample_uv);
            // Soft ramp on foreground pixels avoids dumping full-weight sky glow onto backlit object silhouettes
            float fg_ramp = is_foreground ? smoothstep(0.0, 3.0, float(i)) : 1.0;
            shaft_accum += (sky_sample * excess) * sun_radial * illumination_decay * edge_fade.x * edge_fade.y * fg_ramp;
        }
        illumination_decay *= DECAY;
        sample_uv += step_uv;
    }

    vec3 shaft_tint = is_moon_shaft
        ? mix(vec3(0.72, 0.84, 1.0), normalize(max(scene_constants.MOON_LIGHT_COLOR, vec3(0.1))) * 1.35, 0.45)
        : mix(vec3(1.0, 0.94, 0.82), normalize(max(light_data.LIGHT_COLOR, vec3(0.1))) * 1.4, 0.35);
    float moon_luma_scale = clamp(length(scene_constants.MOON_LIGHT_COLOR) / 0.22, 0.15, 1.25);
    float shaft_strength = is_moon_shaft ? (0.56 * moon_luma_scale) : 0.72;
    return (shaft_accum / float(SHAFT_SAMPLES)) * shaft_tint * angle_weight * radial_env * shaft_strength;
}

// Center-weighted Auto-Exposure (Eye Adaptation) using pre-downsampled SceneColor mip chain
float ComputeAutoExposureMultiplier()
{
    int mip_levels = textureQueryLevels(textureSceneColor);
    float meter_mip = float(max(mip_levels - 3, 0));

    const vec2 sample_uvs[9] = vec2[9](
        vec2(0.50, 0.50),
        vec2(0.32, 0.50), vec2(0.68, 0.50),
        vec2(0.50, 0.34), vec2(0.50, 0.66),
        vec2(0.25, 0.28), vec2(0.75, 0.28),
        vec2(0.25, 0.72), vec2(0.75, 0.72)
    );
    const float sample_weights[9] = float[9](
        2.5, 1.5, 1.5, 1.4, 1.6, 0.7, 0.7, 0.8, 0.8
    );

    float log_luma_sum = 0.0;
    float weight_sum = 0.0;
    for (int i = 0; i < 9; ++i)
    {
        // Cap extreme HDR spikes (e.g. Sun disc) during metering to prevent exposure pumping
        vec3 c = clamp(textureLod(textureSceneColor, sample_uvs[i], meter_mip).rgb, vec3(0.0), vec3(4.0));
        float lum = max(get_luminance(c), 0.015);
        log_luma_sum += log2(lum) * sample_weights[i];
        weight_sum += sample_weights[i];
    }

    float avg_luma = exp2(log_luma_sum / max(weight_sum, 1e-5));
    // Key value calibrated for StoneAge's stylized sunlit scenes (~0.32), dark cave interiors (~0.08),
    // and damped at night so evening/nocturnal scenes remain atmospheric rather than boosted to daylight.
    vec3 sun_dir = normalize(-light_data.LIGHT_DIRECTION);
    float night_factor = smoothstep(0.10, -0.26, sun_dir.y);
    float target_key = mix(0.32, 0.24, night_factor);
    float max_raw_mult = mix(1.80, 1.38, night_factor);
    float raw_mult = clamp(target_key / max(avg_luma, 0.045), 0.65, max_raw_mult);
    // Damped curve preserves deliberate mood contrast between caves and bright daylight
    return pow(raw_mult, 0.60);
}

// Stylized Depth + Normal Sobel Outline / Edge Highlight with distance fade and surface-tinted ink
vec3 ApplyStylizedOutline(vec2 texCoord, vec3 color)
{
    float center_raw = textureLod(textureSceneDepth, texCoord, 0.0).x;
    if (center_raw <= 0.0)
    {
        return color;
    }

    float center_linear = device_depth_to_linear_depth(view_constants.NEAR_FAR.x, view_constants.NEAR_FAR.y, center_raw);
    float dist_fade = 1.0 - smoothstep(18.0, 48.0, center_linear);
    if (dist_fade <= 0.005)
    {
        return color;
    }

    vec2 inv_depth_size = 1.0 / max(vec2(textureSize(textureSceneDepth, 0)), vec2(1.0));
    vec2 uvL = clamp(texCoord + vec2(-inv_depth_size.x, 0.0), vec2(0.0), vec2(1.0));
    vec2 uvR = clamp(texCoord + vec2( inv_depth_size.x, 0.0), vec2(0.0), vec2(1.0));
    vec2 uvU = clamp(texCoord + vec2(0.0, -inv_depth_size.y), vec2(0.0), vec2(1.0));
    vec2 uvD = clamp(texCoord + vec2(0.0,  inv_depth_size.y), vec2(0.0), vec2(1.0));

    float dL = textureLod(textureSceneDepth, uvL, 0.0).x;
    float dR = textureLod(textureSceneDepth, uvR, 0.0).x;
    float dU = textureLod(textureSceneDepth, uvU, 0.0).x;
    float dD = textureLod(textureSceneDepth, uvD, 0.0).x;

    float linL = (dL > 0.0) ? device_depth_to_linear_depth(view_constants.NEAR_FAR.x, view_constants.NEAR_FAR.y, dL) : center_linear * 2.5;
    float linR = (dR > 0.0) ? device_depth_to_linear_depth(view_constants.NEAR_FAR.x, view_constants.NEAR_FAR.y, dR) : center_linear * 2.5;
    float linU = (dU > 0.0) ? device_depth_to_linear_depth(view_constants.NEAR_FAR.x, view_constants.NEAR_FAR.y, dU) : center_linear * 2.5;
    float linD = (dD > 0.0) ? device_depth_to_linear_depth(view_constants.NEAR_FAR.x, view_constants.NEAR_FAR.y, dD) : center_linear * 2.5;

    // Silhouette depth edge normalized by pixel distance
    float depth_diff = (abs(linL - linR) + abs(linU - linD)) / max(center_linear, 1.0);
    float depth_edge = smoothstep(0.09, 0.24, depth_diff);

    // Crease normal discontinuity edge
    vec3 nL = normalize(textureLod(textureSceneNormal, uvL, 0.0).xyz * 2.0 - 1.0);
    vec3 nR = normalize(textureLod(textureSceneNormal, uvR, 0.0).xyz * 2.0 - 1.0);
    vec3 nU = normalize(textureLod(textureSceneNormal, uvU, 0.0).xyz * 2.0 - 1.0);
    vec3 nD = normalize(textureLod(textureSceneNormal, uvD, 0.0).xyz * 2.0 - 1.0);
    float normal_diff = (1.0 - dot(nL, nR)) + (1.0 - dot(nU, nD));
    float normal_edge = smoothstep(0.45, 0.95, normal_diff) * 0.45;

    float outline_strength = saturate(max(depth_edge, normal_edge)) * dist_fade;
    // Warm surface-tinted ink avoids harsh black lines on bright stylized colors
    vec3 ink_color = color * vec3(0.32, 0.28, 0.26);
    return mix(color, ink_color, outline_strength * 0.80);
}

vec3 agxDefaultContrastApprox(vec3 x)
{
    vec3 x2 = x * x;
    vec3 x4 = x2 * x2;
    return + 15.5     * x4 * x2
           - 40.14    * x4 * x
           + 31.96    * x4
           - 6.868    * x2 * x
           + 0.4298   * x2
           + 0.1191   * x
           - 0.00232;
}

vec3 agxLookPunchy(vec3 val)
{
    const vec3 lw = vec3(0.2126, 0.7152, 0.0722);
    float luma = dot(val, lw);
    val = pow(max(vec3(0.0), val), vec3(1.06));
    float sat = 1.22;
    return max(vec3(0.0), luma + sat * (val - luma));
}

// AgX tonemapper: returns linear sRGB for R8G8B8A8_SRGB swapchain output
vec3 AgXTonemap(vec3 hdrColor, float exposure)
{
    const mat3 agx_mat = mat3(
        0.842479062253094, 0.0423282422610123, 0.0423756549057051,
        0.0784335999999992, 0.878468636469772, 0.0784336,
        0.0792237451477643, 0.0791661274605434, 0.879142973793104
    );
    const mat3 agx_mat_inv = mat3(
         1.19687900512017,  -0.0528968517574562, -0.0529716355144438,
        -0.0980208811401368, 1.15190312990417,   -0.0980434501171241,
        -0.0990297440797205, -0.0989611768448433, 1.15107367264116
    );
    const float min_ev = -12.47393;
    const float max_ev = 4.026069;

    vec3 val = max(vec3(0.0), hdrColor * exposure);
    val = agx_mat * val;
    val = clamp(log2(max(val, vec3(1e-10))), min_ev, max_ev);
    val = (val - min_ev) / (max_ev - min_ev);
    val = agxDefaultContrastApprox(val);
    val = agxLookPunchy(val);
    val = agx_mat_inv * val;
    return pow(saturate(val), vec3(2.2));
}

// ACES Filmic tonemapper (Stephen Hill fit): returns linear sRGB for R8G8B8A8_SRGB swapchain output
vec3 ACESFilmicTonemap(vec3 hdrColor, float exposure)
{
    const mat3 aces_input = mat3(
        0.59719, 0.07600, 0.02840,
        0.35458, 0.90834, 0.13383,
        0.04823, 0.01566, 0.83777
    );
    const mat3 aces_output = mat3(
         1.60475, -0.10208, -0.00327,
        -0.53108,  1.10813, -0.07276,
        -0.07367, -0.00605,  1.07602
    );

    vec3 v = max(vec3(0.0), hdrColor * exposure * 0.6);
    v = aces_input * v;
    vec3 a = v * (v + 0.0245786) - 0.000090537;
    vec3 b = v * (0.983729 * v + 0.4329510) + 0.238081;
    v = a / b;
    v = aces_output * v;
    return saturate(v);
}

// 32x32x32 2D-strip (1024x32) color grading LUT lookup in perceptual sRGB space
vec3 ApplyColorGradingLUT(vec3 linearColor, float strength)
{
    if (strength <= 0.001)
    {
        return linearColor;
    }

    vec3 srgb = pow(saturate(linearColor), vec3(1.0 / 2.2));

    const float LUT_SIZE = 32.0;
    const float MAX_IDX = LUT_SIZE - 1.0;

    float b_scaled = srgb.b * MAX_IDX;
    float slice0 = floor(b_scaled);
    float slice1 = min(slice0 + 1.0, MAX_IDX);
    float b_frac = b_scaled - slice0;

    float u_in_slice = (0.5 + srgb.r * MAX_IDX) / LUT_SIZE;
    float v = (0.5 + srgb.g * MAX_IDX) / LUT_SIZE;

    float u0 = (slice0 + u_in_slice) / LUT_SIZE;
    float u1 = (slice1 + u_in_slice) / LUT_SIZE;

    vec3 c0 = textureLod(textureColorGradingLut, vec2(u0, v), 0.0).rgb;
    vec3 c1 = textureLod(textureColorGradingLut, vec2(u1, v), 0.0).rgb;
    vec3 graded_srgb = mix(c0, c1, b_frac);

    vec3 graded_linear = pow(saturate(graded_srgb), vec3(2.2));
    return mix(linearColor, graded_linear, saturate(strength));
}

float vignetting(vec2 uv, float inner_value, float outter_value)
{
    float f = smoothstep(0.0, 1.0, length(uv - vec2(0.5)));
    return mix(inner_value, outter_value, f * f);
}

const float RETRO_PIXEL_TARGET_HEIGHT = 500.0;
const float RETRO_PALETTE_STEPS = 31.0;

// Symmetric 4x4 Bayer threshold in [-0.5, 0.5) indexed on the virtual pixel grid (zero brightness bias)
float RetroBayer4x4(ivec2 vpx)
{
    const int BAYER_4X4[16] = int[16](
         0,  8,  2, 10,
        12,  4, 14,  6,
         3, 11,  1,  9,
        15,  7, 13,  5
    );
    int idx = ((vpx.y & 3) << 2) | (vpx.x & 3);
    return (float(BAYER_4X4[idx]) + 0.5) * (1.0 / 16.0) - 0.5;
}

// Center-anchored, depth-guided intra-block pooling using TAA jitter-compensated SceneDepth/SceneNormal
// PostProcessedColor is already unjittered by render_taa.frag, while G-Buffer depth/normal remain jittered by +JITTER_OFFSET * 0.5
vec3 SampleRetroPixelBlock(
    vec2 q_uv,
    vec2 virtual_step_uv,
    float rcas_sharpness,
    out float out_raw_depth,
    out vec4 out_normal_rgba
)
{
    vec2 jitter_uv = view_constants.JITTER_OFFSET * 0.5;
    vec2 inv_color_size = 1.0 / max(vec2(textureSize(textureColor, 0)), vec2(1.0));
    vec2 inv_gbuf_size = 1.0 / max(vec2(textureSize(textureSceneDepth, 0)), vec2(1.0));
    vec2 min_color_uv = 0.5 * inv_color_size;
    vec2 max_color_uv = 1.0 - min_color_uv;
    vec2 min_gbuf_uv = 0.5 * inv_gbuf_size;
    vec2 max_gbuf_uv = 1.0 - min_gbuf_uv;

    const vec2 block_offsets[5] = vec2[5](
        vec2( 0.0,   0.0),
        vec2(-0.25, -0.25),
        vec2( 0.25, -0.25),
        vec2(-0.25,  0.25),
        vec2( 0.25,  0.25)
    );

    // Anchor depth and normal strictly to the center tap so thin foliage/grass cards never dilate into blobs
    vec2 center_gbuf_uv = clamp(q_uv + jitter_uv, min_gbuf_uv, max_gbuf_uv);
    float center_raw_depth = textureLod(textureSceneDepth, center_gbuf_uv, 0.0).x;
    float ref_linear = (center_raw_depth > 0.0)
        ? device_depth_to_linear_depth(view_constants.NEAR_FAR.x, view_constants.NEAR_FAR.y, center_raw_depth)
        : 0.0;
    float max_depth_delta = max(0.05 * ref_linear, 0.10);
    float block_sharpness = rcas_sharpness * 0.25;

    vec3 sum_color = vec3(0.0);
    float weight_sum = 0.0;
    for (int i = 0; i < 5; ++i)
    {
        vec2 offset_uv = block_offsets[i] * virtual_step_uv;
        vec2 tap_color_uv = clamp(q_uv + offset_uv, min_color_uv, max_color_uv);
        vec2 tap_gbuf_uv = clamp(q_uv + offset_uv + jitter_uv, min_gbuf_uv, max_gbuf_uv);
        float d = (i == 0) ? center_raw_depth : textureLod(textureSceneDepth, tap_gbuf_uv, 0.0).x;
        bool match = false;
        if (center_raw_depth <= 0.0)
        {
            match = (d <= 0.0);
        }
        else if (d > 0.0)
        {
            float tap_linear = device_depth_to_linear_depth(view_constants.NEAR_FAR.x, view_constants.NEAR_FAR.y, d);
            match = (abs(tap_linear - ref_linear) <= max_depth_delta);
        }
        if (match)
        {
            float w = (i == 0) ? 2.0 : 1.0;
            sum_color += SampleRCAS(tap_color_uv, block_sharpness) * w;
            weight_sum += w;
        }
    }

    out_raw_depth = max(center_raw_depth, 0.0);
    out_normal_rgba = textureLod(textureSceneNormal, center_gbuf_uv, 0.0);
    if (weight_sum > 0.0)
    {
        return sum_color / weight_sum;
    }
    return SampleRCAS(clamp(q_uv, min_color_uv, max_color_uv), block_sharpness);
}

// 16-bit SNES/GBA color shaping, clean tonal banding with subtle Bayer 4x4 dithering, and BGR555 palette snap
vec3 QuantizeRetro16BitColor(vec3 ldr_linear, ivec2 virtual_px, bool is_sky, float hdr_luma)
{
    vec3 srgb = pow(saturate(ldr_linear), vec3(1.0 / 2.2));

    // Gentle S-curve contrast and warm highlight / soft umber shadow split
    srgb = mix(srgb, srgb * srgb * (3.0 - 2.0 * srgb), 0.06);
    float srgb_luma = dot(srgb, vec3(0.2126, 0.7152, 0.0722));
    vec3 palette_tint = mix(vec3(0.95, 0.90, 0.96), vec3(1.03, 1.01, 0.96), srgb_luma);
    srgb = mix(srgb, saturate(srgb * palette_tint), 0.12);

    // Clean 16-bit vibrancy boost while protecting bright highlights from clipping
    float sat = mix(1.14, 1.02, smoothstep(0.70, 1.0, srgb_luma));
    srgb = saturate(srgb_luma + sat * (srgb - srgb_luma));
    srgb_luma = dot(srgb, vec3(0.2126, 0.7152, 0.0722));

    // Restrained perceptual luminance banding bridged by subtle virtual-grid 4x4 Bayer dithering
    float bayer = RetroBayer4x4(virtual_px);
    float band_count = is_sky ? 22.0 : 16.0;
    float dither_amp = is_sky ? 0.42 : 0.34;
    float banded_luma = floor(clamp(srgb_luma * band_count + bayer * dither_amp, 0.0, band_count) + 0.5) / band_count;
    float emissive_keep = 1.0 - smoothstep(1.05, 1.85, hdr_luma);
    float luma_scale = clamp(banded_luma / max(srgb_luma, 0.025), 0.65, 1.35);
    srgb = mix(srgb, saturate(srgb * luma_scale), 0.45 * emissive_keep);

    // True 15-bit BGR555 discrete RGB palette quantization (32 levels/channel)
    vec3 dithered = clamp(srgb + bayer * (0.26 / RETRO_PALETTE_STEPS), vec3(0.0), vec3(1.0));
    return floor(dithered * RETRO_PALETTE_STEPS + 0.5) / RETRO_PALETTE_STEPS;
}

// Readability-first 1-virtual-pixel selective outline ("sel-out") with separated character/foliage/terrain rules
vec3 ApplyRetroPixelOutline(
    vec3 srgb,
    vec2 q_uv,
    vec2 virtual_step_uv,
    float center_raw,
    vec4 center_normal_rgba,
    float hdr_luma
)
{
    if (center_raw <= 0.0 || hdr_luma > 1.45)
    {
        return srgb;
    }

    float center_linear = device_depth_to_linear_depth(view_constants.NEAR_FAR.x, view_constants.NEAR_FAR.y, center_raw);
    float sil_dist_fade = 1.0 - smoothstep(26.0, 65.0, center_linear);
    float crease_dist_fade = 1.0 - smoothstep(12.0, 30.0, center_linear);
    float emissive_fade = 1.0 - smoothstep(0.90, 1.45, hdr_luma);
    if (sil_dist_fade <= 0.005 || emissive_fade <= 0.005)
    {
        return srgb;
    }

    vec2 jitter_uv = view_constants.JITTER_OFFSET * 0.5;
    vec2 inv_gbuf_size = 1.0 / max(vec2(textureSize(textureSceneDepth, 0)), vec2(1.0));
    vec2 min_gbuf_uv = 0.5 * inv_gbuf_size;
    vec2 max_gbuf_uv = 1.0 - min_gbuf_uv;

    vec2 uvL = clamp(q_uv + vec2(-virtual_step_uv.x, 0.0) + jitter_uv, min_gbuf_uv, max_gbuf_uv);
    vec2 uvR = clamp(q_uv + vec2( virtual_step_uv.x, 0.0) + jitter_uv, min_gbuf_uv, max_gbuf_uv);
    vec2 uvU = clamp(q_uv + vec2(0.0, -virtual_step_uv.y) + jitter_uv, min_gbuf_uv, max_gbuf_uv);
    vec2 uvD = clamp(q_uv + vec2(0.0,  virtual_step_uv.y) + jitter_uv, min_gbuf_uv, max_gbuf_uv);

    float dL = textureLod(textureSceneDepth, uvL, 0.0).x;
    float dR = textureLod(textureSceneDepth, uvR, 0.0).x;
    float dU = textureLod(textureSceneDepth, uvU, 0.0).x;
    float dD = textureLod(textureSceneDepth, uvD, 0.0).x;

    float sky_fallback = max(center_linear * 4.0, center_linear + 60.0);
    float linL = (dL > 0.0) ? device_depth_to_linear_depth(view_constants.NEAR_FAR.x, view_constants.NEAR_FAR.y, dL) : sky_fallback;
    float linR = (dR > 0.0) ? device_depth_to_linear_depth(view_constants.NEAR_FAR.x, view_constants.NEAR_FAR.y, dR) : sky_fallback;
    float linU = (dU > 0.0) ? device_depth_to_linear_depth(view_constants.NEAR_FAR.x, view_constants.NEAR_FAR.y, dU) : sky_fallback;
    float linD = (dD > 0.0) ? device_depth_to_linear_depth(view_constants.NEAR_FAR.x, view_constants.NEAR_FAR.y, dD) : sky_fallback;

    // Plane-slope-compensated one-sided foreground depth jump: outline draws inside the closer object only
    float jumpL = (linL - center_linear) - max(center_linear - linR, 0.0);
    float jumpR = (linR - center_linear) - max(center_linear - linL, 0.0);
    float jumpU = (linU - center_linear) - max(center_linear - linD, 0.0);
    float jumpD = (linD - center_linear) - max(center_linear - linU, 0.0);
    float rel_jump = max(max(jumpL, jumpR), max(jumpU, jumpD)) / max(center_linear, 0.70);

    uint shading_model = decode_shading_model(center_normal_rgba.w);
    bool is_character = (shading_model == ShadingModel_Character);
    bool is_foliage = (shading_model == ShadingModel_Foliage);

    float sil_edge = 0.0;
    float sil_ink = 0.0;
    float crease_ink_scale = 0.0;
    if (is_character)
    {
        sil_edge = smoothstep(0.085, 0.13, rel_jump);
        sil_ink = 0.80;
        crease_ink_scale = 0.30;
    }
    else if (is_foliage)
    {
        // Foliage gets outer silhouette only against major depth gaps so pine needles and grass stay clean
        sil_edge = smoothstep(0.24, 0.42, rel_jump);
        sil_ink = 0.50;
        crease_ink_scale = 0.0;
    }
    else
    {
        sil_edge = smoothstep(0.14, 0.24, rel_jump);
        sil_ink = 0.68;
        crease_ink_scale = 0.34;
    }

    float crease_ink = 0.0;
    if (crease_ink_scale > 0.0 && crease_dist_fade > 0.005)
    {
        vec3 nC = safe_normalize(center_normal_rgba.xyz * 2.0 - 1.0);
        vec3 nR = safe_normalize(textureLod(textureSceneNormal, uvR, 0.0).xyz * 2.0 - 1.0);
        vec3 nD = safe_normalize(textureLod(textureSceneNormal, uvD, 0.0).xyz * 2.0 - 1.0);
        float max_same_plane_delta = 0.075 * max(center_linear, 0.8);
        float sameR = (dR > 0.0) ? step(abs(linR - center_linear), max_same_plane_delta) : 0.0;
        float sameD = (dD > 0.0) ? step(abs(linD - center_linear), max_same_plane_delta) : 0.0;
        float crease_diff = max((1.0 - dot(nC, nR)) * sameR, (1.0 - dot(nC, nD)) * sameD);
        float crease_edge = is_character
            ? smoothstep(0.56, 0.78, crease_diff)
            : smoothstep(0.55, 0.78, crease_diff);
        crease_ink = crease_edge * crease_dist_fade * crease_ink_scale;
    }

    float ink_strength = saturate(max(sil_edge * sil_dist_fade * sil_ink, crease_ink) * emissive_fade);
    vec3 ink_color = srgb * vec3(0.36, 0.30, 0.30) + vec3(0.025, 0.02, 0.022);
    vec3 inked = mix(srgb, ink_color, ink_strength);
    return floor(clamp(inked, vec3(0.0), vec3(1.0)) * RETRO_PALETTE_STEPS + 0.5) / RETRO_PALETTE_STEPS;
}

void main()
{
    const vec2 texCoord = vs_output.texCoord;
    const uint render_option = SPEC_RENDER_OPTION;
    const bool is_retro_pixel_art = (render_option & RenderOption_RenderRetroPixelArt) != 0u;

    if (is_retro_pixel_art)
    {
        vec2 screen_size = max(vec2(textureSize(textureColor, 0)), vec2(1.0));
        float pixel_scale = (screen_size.y >= 640.0)
            ? max(2.0, floor(screen_size.y / RETRO_PIXEL_TARGET_HEIGHT + 0.5))
            : 1.0;
        vec2 virtual_grid = max(screen_size / pixel_scale, vec2(1.0));
        ivec2 virtual_px = ivec2(floor(gl_FragCoord.xy / pixel_scale));
        vec2 q_uv = clamp((vec2(virtual_px) + 0.5) / virtual_grid, vec2(0.0), vec2(1.0));
        vec2 virtual_step_uv = pixel_scale / screen_size;

        // 1. Jitter-compensated, depth-guided virtual pixel block pooling
        float retro_raw_depth = 0.0;
        vec4 retro_normal_rgba = vec4(0.5, 0.5, 1.0, 0.0);
        vec3 hdr_color = SampleRetroPixelBlock(
            q_uv,
            virtual_step_uv,
            pushConstant._rcas_sharpness,
            retro_raw_depth,
            retro_normal_rgba
        );

        // 2. Bloom (attenuated to preserve crisp pixel edges; DoF intentionally skipped in pixel-art mode)
        if ((render_option & RenderOption_RenderBloom) != 0u && scene_constants.BLOOM_INTENSITY > 0.001)
        {
            const float bloom_intensity = 0.11 * 0.65 * max(scene_constants.BLOOM_INTENSITY, 0.0);
            const float bloom_weight[5] = float[] (0.20, 0.22, 0.22, 0.20, 0.16);
            vec3 bloom = vec3(0.0);
            bloom += SampleBloomTent(q_uv, 0.0) * bloom_weight[0];
            bloom += SampleBloomTent(q_uv, 1.0) * bloom_weight[1];
            bloom += SampleBloomTent(q_uv, 2.0) * bloom_weight[2];
            bloom += SampleBloomTent(q_uv, 3.0) * bloom_weight[3];
            bloom += SampleBloomTent(q_uv, 4.0) * bloom_weight[4];
            hdr_color += bloom * bloom_intensity;
        }

        // 3. God Rays quantized to the virtual pixel grid
        if ((render_option & RenderOption_RenderGodRays) != 0u && scene_constants.GOD_RAYS_INTENSITY > 0.001)
        {
            hdr_color += ComputeGodRays(q_uv, virtual_px) * max(scene_constants.GOD_RAYS_INTENSITY, 0.0);
        }

        // 4. Auto-Exposure + Tone Mapping + Color Grading LUT
        float exposure = pushConstant._exposure > 0.0 ? pushConstant._exposure : 0.90;
        if ((render_option & RenderOption_RenderAutoExposure) != 0u)
        {
            exposure *= ComputeAutoExposureMultiplier();
        }
        float hdr_luma = get_luminance(hdr_color * exposure);

        vec3 ldr_linear;
#ifdef FORCE_TONEMAP_MODE
    #if FORCE_TONEMAP_MODE == 1
        ldr_linear = ACESFilmicTonemap(hdr_color, exposure);
    #else
        ldr_linear = AgXTonemap(hdr_color, exposure);
    #endif
#else
        if (pushConstant._tone_mapping_mode == TONEMAP_MODE_ACES_FILMIC)
        {
            ldr_linear = ACESFilmicTonemap(hdr_color, exposure);
        }
        else
        {
            ldr_linear = AgXTonemap(hdr_color, exposure);
        }
#endif
        ldr_linear = ApplyColorGradingLUT(ldr_linear, pushConstant._color_grading_strength);

        // 5. 16-bit palette cel-banding, Bayer dithering, and 1-virtual-pixel selective outline
        vec3 retro_srgb = QuantizeRetro16BitColor(ldr_linear, virtual_px, retro_raw_depth <= 0.0, hdr_luma);
        retro_srgb = ApplyRetroPixelOutline(
            retro_srgb,
            q_uv,
            virtual_step_uv,
            retro_raw_depth,
            retro_normal_rgba,
            hdr_luma
        );

        vec3 out_linear = pow(saturate(retro_srgb), vec3(2.2)) * vignetting(q_uv, 1.0, 0.88);
        outColor = vec4(out_linear, 1.0);
        return;
    }

    // 1. AMD RCAS Sharpening on TAAU output
    vec3 hdr_color = SampleRCAS(texCoord, pushConstant._rcas_sharpness);

    // 2. Depth of Field (far/near Bokeh with foreground silhouette protection)
    if ((render_option & RenderOption_RenderDepthOfField) != 0u && scene_constants.DOF_INTENSITY > 0.001)
    {
        hdr_color = ApplyDepthOfField(texCoord, hdr_color, scene_constants.DOF_INTENSITY);
    }

    // 3. Karis + CoD Dual-Filter Bloom (3x3 Tent multi-mip upsample)
    if ((render_option & RenderOption_RenderBloom) != 0u && scene_constants.BLOOM_INTENSITY > 0.001)
    {
        const float bloom_intensity = 0.11 * max(scene_constants.BLOOM_INTENSITY, 0.0);
        const float bloom_weight[5] = float[] (0.20, 0.22, 0.22, 0.20, 0.16);
        vec3 bloom = vec3(0.0);
        bloom += SampleBloomTent(texCoord, 0.0) * bloom_weight[0];
        bloom += SampleBloomTent(texCoord, 1.0) * bloom_weight[1];
        bloom += SampleBloomTent(texCoord, 2.0) * bloom_weight[2];
        bloom += SampleBloomTent(texCoord, 3.0) * bloom_weight[3];
        bloom += SampleBloomTent(texCoord, 4.0) * bloom_weight[4];
        hdr_color += bloom * bloom_intensity;
    }

    // 4. God Rays (Screen-Space Radial Light Shafts)
    if ((render_option & RenderOption_RenderGodRays) != 0u && scene_constants.GOD_RAYS_INTENSITY > 0.001)
    {
        hdr_color += ComputeGodRays(texCoord, ivec2(gl_FragCoord.xy)) * max(scene_constants.GOD_RAYS_INTENSITY, 0.0);
    }

    // 5. Auto-Exposure (Eye Adaptation) + Tone Mapping
    float exposure = pushConstant._exposure > 0.0 ? pushConstant._exposure : 0.90;
    if ((render_option & RenderOption_RenderAutoExposure) != 0u)
    {
        exposure *= ComputeAutoExposureMultiplier();
    }

    vec3 ldr_linear;
#ifdef FORCE_TONEMAP_MODE
    #if FORCE_TONEMAP_MODE == 1
        ldr_linear = ACESFilmicTonemap(hdr_color, exposure);
    #else
        ldr_linear = AgXTonemap(hdr_color, exposure);
    #endif
#else
    if (pushConstant._tone_mapping_mode == TONEMAP_MODE_ACES_FILMIC)
    {
        ldr_linear = ACESFilmicTonemap(hdr_color, exposure);
    }
    else
    {
        ldr_linear = AgXTonemap(hdr_color, exposure);
    }
#endif

    // 6. Color Grading LUT (32^3)
    ldr_linear = ApplyColorGradingLUT(ldr_linear, pushConstant._color_grading_strength);

    // 7. Stylized Outline / Edge Highlight
    if ((render_option & RenderOption_RenderStylizedOutline) != 0u)
    {
        ldr_linear = ApplyStylizedOutline(texCoord, ldr_linear);
    }

    // 8. Vignetting
    ldr_linear *= vignetting(texCoord, 1.0, 0.85);
    outColor = vec4(ldr_linear, 1.0);
}
