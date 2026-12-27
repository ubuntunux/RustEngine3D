#version 450
#extension GL_ARB_separate_shader_objects : enable
#extension GL_GOOGLE_include_directive : enable

#include "../common/scene_constants.glsl"
#include "../common/utility.glsl"
#include "../common/screen_space_raycast.glsl"
#include "render_fft_ocean_common.glsl"
#include "../common/shading.glsl"
#include "ocean_water_shading.glsl"

layout(constant_id = 0) const uint SPEC_RENDER_OPTION = 0xffffffffu;

layout(location = 0) in VERTEX_OUTPUT vs_output;
layout(location = 4) flat in vec3 vs_sun_irradiance;
layout(location = 5) flat in vec3 vs_sky_irradiance;

layout(location = 0) out vec4 fs_output;
layout(location = 1) out vec2 outVelocity;

void main()
{
    const int ocean_quality = int((SPEC_RENDER_OPTION >> OCEAN_SPEC_QUALITY_SHIFT) & OCEAN_SPEC_QUALITY_MASK);
    const bool spec_has_ripples = (SPEC_RENDER_OPTION & OCEAN_SPEC_HAS_RIPPLES_BIT) != 0u;
    const bool spec_enable_shadow = (SPEC_RENDER_OPTION & RenderOption_RenderShadow) != 0u;
    const bool spec_enable_pcss = (ocean_quality >= OCEAN_QUALITY_HIGH) && ((SPEC_RENDER_OPTION & RenderOption_RenderPCSS) != 0u);
    const bool spec_enable_caustics = (SPEC_RENDER_OPTION & RenderOption_RenderOceanCaustics) != 0u;
    const bool spec_enable_ssr = (SPEC_RENDER_OPTION & RenderOption_RenderSSR) != 0u;

    vec2 screen_texcoord = gl_FragCoord.xy * pushConstant._inv_viewport_size;
    float screen_fade = smoothstep(0.95, 1.0, saturate(vs_output.relative_pos_and_fade.w));
    vec3 relative_pos = vs_output.relative_pos_and_fade.xyz;
    vec3 world_pos = relative_pos + view_constants.CAMERA_POSITION.xyz;

    // Write exact ocean surface motion vector to SceneVelocity (matches render_gbuffer, eliminates TAA/motion-blur ghosting)
    if (vs_output.proj_pos_prev_xyw.z > 1e-5)
    {
        vec2 curr_ndc = screen_texcoord * 2.0 - 1.0;
        vec2 prev_ndc = vs_output.proj_pos_prev_xyw.xy / vs_output.proj_pos_prev_xyw.z;
        outVelocity = (curr_ndc - prev_ndc) * 0.5 - view_constants.JITTER_DELTA;
    }
    else
    {
        outVelocity = vec2(2.0, 2.0);
    }

    OCEAN_WATER_PARAMS params;
    params.world_pos = world_pos;
    params.relative_pos = relative_pos;
    params.vertex_normal = vs_output.normal_and_noise.xyz;
    params.sample_uv = vs_output.uvs_and_wave.xy;
    params.waterfall_uv = vec2(0.0);
    params.screen_uv = screen_texcoord;
    params.inv_viewport_size = pushConstant._inv_viewport_size;
    params.screen_fade = screen_fade;
    params.sim_sizes = pushConstant._simulation_size;
    params.sim_time = pushConstant._t;
    params.sim_wind = pushConstant._simulation_wind;
    params.wave_disp_y = vs_output.uvs_and_wave.z;
    params.wave_disp_xz_len = vs_output.uvs_and_wave.w;
    params.vertex_noise = vs_output.normal_and_noise.w;
    params.sun_irradiance = vs_sun_irradiance;
    params.sky_irradiance = vs_sky_irradiance;
    params.shallow_scatter_color = vec3(0.0040, 0.0260, 0.0620);
    params.deep_scatter_color = vec3(0.0014, 0.0110, 0.0360);
    params.refract_scale = 1.0;
    params.foam_scale = 1.0;
    params.wave_slope_scale = 1.0;
    params.rain_ripple_weight = 1.0;
    params.ambient_sky_floor = 0.35;
    params.sky_visibility = 1.0;
    params.waterfall_flow_speed = 0.0;
    params.is_under_water = view_constants.CAMERA_POSITION.y < scene_constants.SEA_HEIGHT;
    params.is_waterfall = false;
    params.ocean_quality = ocean_quality;
    params.render_option = SPEC_RENDER_OPTION;
    params.spec_has_ripples = spec_has_ripples;
    params.spec_enable_shadow = spec_enable_shadow;
    params.spec_enable_pcss = spec_enable_pcss;
    params.spec_enable_caustics = spec_enable_caustics;
    params.spec_enable_ssr = spec_enable_ssr;

    fs_output = evaluate_ocean_water_shading(params);
}
