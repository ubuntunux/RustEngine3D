#version 450
#extension GL_ARB_separate_shader_objects : enable
#extension GL_GOOGLE_include_directive : enable

#include "../common/scene_constants.glsl"
#include "../common/utility.glsl"
#include "render_fft_ocean_common.glsl"
#include "../common/shading.glsl"

layout(location = 0) in vec3 inPosition;
layout(location = 1) in vec3 inNormal;
layout(location = 2) in vec3 inTangent;
layout(location = 3) in vec4 inColor;
layout(location = 4) in vec2 inTexCoord;

layout (location = 0) out VERTEX_OUTPUT vs_output;

vec3 oceanWorldPos(vec4 vertex)
{
    float height_diff = scene_constants.SEA_HEIGHT - view_constants.CAMERA_POSITION.y;
    vec3 cameraDir = normalize((view_constants.INV_PROJECTION * (vertex + vec4(view_constants.JITTER_OFFSET, 0.0, 0.0))).xyz);
    vec3 worldDir = (view_constants.INV_VIEW_ORIGIN * vec4(cameraDir, 0.0)).xyz;
    const float far_dist = view_constants.NEAR_FAR.y * 2.0;

    float dist = 0.0;

    if(0.0 < height_diff)
    {
        dist = (0.0 < worldDir.y) ? (height_diff / worldDir.y) : far_dist;
    }
    else
    {
        dist = (worldDir.y < 0.0) ? (height_diff / worldDir.y) : far_dist;
    }

    dist = min(far_dist, dist);

    vec3 world_pos = vec3(0.0, scene_constants.SEA_HEIGHT, 0.0);
    world_pos.xz += view_constants.CAMERA_POSITION.xz + dist * worldDir.xz;
    return world_pos;
}

void main()
{
    vec3 vertex_scale = vec3(1.5, 1.5, 1.0);
    vec4 vertex_pos = vec4(inPosition * vertex_scale, 1.0);
    vec3 world_pos = oceanWorldPos(vertex_pos);
    vec3 relative_pos = world_pos - view_constants.CAMERA_POSITION.xyz;
    float dist_xz = length(relative_pos.xz);
    float dist = length(relative_pos);

    vec2 u = world_pos.xz;
    vec2 ux = oceanWorldPos(vertex_pos + vec4(pushConstant._cell_size.x, 0.0, 0.0, 0.0)).xz;
    vec2 uy = oceanWorldPos(vertex_pos + vec4(0.0, pushConstant._cell_size.y, 0.0, 0.0)).xz;
    vec2 dux = abs(ux - u) * 2.0;
    vec2 duy = abs(uy - u) * 2.0;

    int ocean_quality = pushConstant._ocean_quality;
    bool is_under_water = view_constants.CAMERA_POSITION.y < scene_constants.SEA_HEIGHT;
    float vertex_water_depth = OCEAN_ATTEN_MAX_DEPTH;
    if (!is_under_water)
    {
        vec4 base_proj_pos = view_constants.VIEW_ORIGIN_PROJECTION_JITTER * vec4(relative_pos, 1.0);
        if (base_proj_pos.w > 0.0)
        {
            vec2 base_screen_uv = (base_proj_pos.xy / base_proj_pos.w) * 0.5 + 0.5;
            float d_center = sample_scene_water_depth(base_screen_uv, dist, is_under_water);
            if (ocean_quality >= OCEAN_QUALITY_HIGH)
            {
                vec2 tap_offset = pushConstant._cell_size * 0.75;
                float d_l = sample_scene_water_depth(base_screen_uv + vec2(-tap_offset.x, 0.0), dist, is_under_water);
                float d_r = sample_scene_water_depth(base_screen_uv + vec2(tap_offset.x, 0.0), dist, is_under_water);
                float d_u = sample_scene_water_depth(base_screen_uv + vec2(0.0, -tap_offset.y), dist, is_under_water);
                float d_d = sample_scene_water_depth(base_screen_uv + vec2(0.0, tap_offset.y), dist, is_under_water);
                float d_min = min(d_center, min(min(d_l, d_r), min(d_u, d_d)));
                vertex_water_depth = mix(d_center, d_min, 0.65);
            }
            else
            {
                vertex_water_depth = d_center;
            }
        }
    }

    vec4 wave_atten = compute_wave_depth_attenuation(vertex_water_depth);
    float choppy_atten = smoothstep(0.4, 4.0, vertex_water_depth);

    vec3 dP = vec3(0.0);
    if (ocean_quality >= OCEAN_QUALITY_HIGH)
    {
        dP.y += textureGrad(fftWavesSampler, vec3(u / pushConstant._simulation_size.x, 0.0), dux / pushConstant._simulation_size.x, duy / pushConstant._simulation_size.x).x * wave_atten.x;
    }
    dP.y += textureGrad(fftWavesSampler, vec3(u / pushConstant._simulation_size.y, 0.0), dux / pushConstant._simulation_size.y, duy / pushConstant._simulation_size.y).y * wave_atten.y;
    dP.y += textureGrad(fftWavesSampler, vec3(u / pushConstant._simulation_size.z, 0.0), dux / pushConstant._simulation_size.z, duy / pushConstant._simulation_size.z).z * wave_atten.z;
    dP.y += textureGrad(fftWavesSampler, vec3(u / pushConstant._simulation_size.w, 0.0), dux / pushConstant._simulation_size.w, duy / pushConstant._simulation_size.w).w * wave_atten.w;

    if (ocean_quality >= OCEAN_QUALITY_HIGH)
    {
        dP.xz += textureGrad(fftWavesSampler, vec3(u / pushConstant._simulation_size.x, 3.0), dux / pushConstant._simulation_size.x, duy / pushConstant._simulation_size.x).xy * (wave_atten.x * choppy_atten);
    }
    dP.xz += textureGrad(fftWavesSampler, vec3(u / pushConstant._simulation_size.y, 3.0), dux / pushConstant._simulation_size.y, duy / pushConstant._simulation_size.y).zw * (wave_atten.y * choppy_atten);
    dP.xz += textureGrad(fftWavesSampler, vec3(u / pushConstant._simulation_size.z, 4.0), dux / pushConstant._simulation_size.z, duy / pushConstant._simulation_size.z).xy * (wave_atten.z * choppy_atten);
    if (ocean_quality >= OCEAN_QUALITY_HIGH)
    {
        dP.xz += textureGrad(fftWavesSampler, vec3(u / pushConstant._simulation_size.w, 4.0), dux / pushConstant._simulation_size.w, duy / pushConstant._simulation_size.w).zw * (wave_atten.w * choppy_atten);
    }

    vec3 wave_disp = dP * pushConstant._simulation_amplitude;
    if (!is_under_water && vertex_water_depth < OCEAN_ATTEN_MAX_DEPTH)
    {
        // Shallow-water breaking height cap (prevents crests from penetrating sloping beaches)
        float max_wave_height = vertex_water_depth * 0.28;
        wave_disp.y = clamp(wave_disp.y, -max_wave_height, max_wave_height);
    }

    vec3 vertex_normal = vec3(-dP.x, dP.y * 0.5 + 0.5, -dP.z);
    vertex_normal = safe_normalize(mix(vec3(0.0, 1.0, 0.0), vertex_normal, saturate(pushConstant._simulation_amplitude) * smoothstep(0.0, 1.5, vertex_water_depth)));

    world_pos += wave_disp;
    relative_pos = world_pos - view_constants.CAMERA_POSITION.xyz;
    vec3 relative_pos_prev = world_pos - view_constants.CAMERA_POSITION_PREV.xyz;

    vec3 eye_direction = normalize(relative_pos);
    vec4 proj_pos = view_constants.VIEW_ORIGIN_PROJECTION_JITTER * vec4(relative_pos, 1.0);
    vec4 proj_pos_prev = view_constants.VIEW_ORIGIN_PROJECTION_PREV_JITTER * vec4(relative_pos_prev, 1.0);

    // water line
    float screen_fade = 1.0f - saturate(ceil(max(abs(inPosition.x), abs(inPosition.y)) - 0.999f));
    if(dist_xz < view_constants.NEAR_FAR.y && (1.0 <= vertex_pos.y || 1.0 <= vertex_pos.x || vertex_pos.x <= -1.0))
    {
        proj_pos.xy = mix(vertex_pos.xy * proj_pos.w, proj_pos.xy, screen_fade);
    }

    float vertex_noise = textureLod(texture_noise, world_pos.xz * 0.005, 0.0).x;

    // Atmosphere sun & sky irradiance (skips 3D scattering LUTs; composite_atmosphere handles aerial perspective)
    vec3 relative_point = (view_constants.CAMERA_POSITION.xyz + eye_direction * dist) * ATMOSPHERE_RATIO;
    relative_point.y = max(0.0, relative_point.y);
    vec3 sky_irradiance = vec3(0.0);
    vec3 sun_irradiance = GetSunAndSkyIrradiance(
        ATMOSPHERE,
        atmosphere_constants,
        transmittance_texture,
        irradiance_texture,
        relative_point - atmosphere_constants.earth_center,
        vertex_normal,
        -light_data.LIGHT_DIRECTION.xyz,
        false,
        sky_irradiance
    );

    vs_output.sun_irradiance = sun_irradiance;
    vs_output.sky_irradiance = sky_irradiance;
    vs_output.uvs.xy = u;
    vs_output.uvs.zw = world_pos.xz;
    vs_output.vertex_noise = vertex_noise;
    vs_output.screen_fade = screen_fade;
    vs_output.wave_offset = wave_disp;
    vs_output.vertex_normal = vertex_normal;
    vs_output.relative_pos = relative_pos;
    vs_output.proj_pos = proj_pos;
    vs_output.proj_pos_prev = proj_pos_prev;
    gl_Position = proj_pos;
}
