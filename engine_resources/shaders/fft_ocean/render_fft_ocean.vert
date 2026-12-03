#version 450
#extension GL_ARB_separate_shader_objects : enable
#extension GL_GOOGLE_include_directive : enable

#include "../common/scene_constants.glsl"
#include "../common/utility.glsl"
#include "render_fft_ocean_common.glsl"
#include "../common/shading.glsl"

layout(constant_id = 0) const uint SPEC_RENDER_OPTION = 0xffffffffu;

layout(location = 0) in vec3 inPosition;
layout(location = 1) in vec3 inNormal;
layout(location = 2) in vec3 inTangent;
layout(location = 3) in vec4 inColor;
layout(location = 4) in vec2 inTexCoord;

layout(location = 0) out VERTEX_OUTPUT vs_output;
layout(location = 4) flat out vec3 vs_sun_irradiance;
layout(location = 5) flat out vec3 vs_sky_irradiance;

vec3 projectRayToOceanPlane(vec3 cam_ray, float height_diff, float far_dist, out float out_dist)
{
    vec3 worldDir = (view_constants.INV_VIEW_ORIGIN * vec4(normalize(cam_ray), 0.0)).xyz;
    float dist = (0.0 < height_diff)
        ? ((0.0 < worldDir.y) ? (height_diff / worldDir.y) : far_dist)
        : ((worldDir.y < 0.0) ? (height_diff / worldDir.y) : far_dist);
    dist = min(far_dist, dist);
    out_dist = dist;

    vec3 world_pos = vec3(0.0, scene_constants.SEA_HEIGHT, 0.0);
    world_pos.xz += view_constants.CAMERA_POSITION.xz + dist * worldDir.xz;
    return world_pos;
}

void main()
{
    const int ocean_quality = int((SPEC_RENDER_OPTION >> OCEAN_SPEC_QUALITY_SHIFT) & OCEAN_SPEC_QUALITY_MASK);
    const vec3 vertex_scale = vec3(1.5, 1.5, 1.0);
    const vec4 vertex_pos = vec4(inPosition * vertex_scale, 1.0);
    const float height_diff = scene_constants.SEA_HEIGHT - view_constants.CAMERA_POSITION.y;
    const float far_dist = view_constants.NEAR_FAR.y * 2.0;

    vec3 cam_ray = (view_constants.INV_PROJECTION * (vertex_pos + vec4(view_constants.JITTER_OFFSET, 0.0, 0.0))).xyz;
    float ray_dist = far_dist;
    vec3 world_pos = projectRayToOceanPlane(cam_ray, height_diff, far_dist, ray_dist);
    vec3 relative_pos = world_pos - view_constants.CAMERA_POSITION.xyz;
    float dist_xz = length(relative_pos.xz);
    float dist = length(relative_pos);
    vec2 u = world_pos.xz;

    bool is_under_water = height_diff > 0.0;
    vec3 wave_disp = vec3(0.0);
    vec3 vertex_normal = vec3(0.0, 1.0, 0.0);
    float vertex_noise = 0.5;

    // Early-out sky-half and horizon-clamped vertices (skips all VS depth/FFT/noise fetches when dist >= 0.98 * far_dist)
    float horizon_fade = smoothstep(far_dist * 0.98, far_dist * 0.85, ray_dist);
    if (horizon_fade > 0.0)
    {
        float dummy_dist_x, dummy_dist_y;
        vec2 ux = projectRayToOceanPlane(
            cam_ray + view_constants.INV_PROJECTION[0].xyz * pushConstant._cell_size.x,
            height_diff,
            far_dist,
            dummy_dist_x
        ).xz;
        vec2 uy = projectRayToOceanPlane(
            cam_ray + view_constants.INV_PROJECTION[1].xyz * pushConstant._cell_size.y,
            height_diff,
            far_dist,
            dummy_dist_y
        ).xz;
        vec2 dux = abs(ux - u) * 2.0;
        vec2 duy = abs(uy - u) * 2.0;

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

        // Analytic isotropic mip LOD replaces expensive mobile VS textureGrad with fast textureLod
        float cell_footprint = max(length(dux), length(duy));
        float fft_size = max(float(pushConstant._fft_size), 256.0);
        float log2_footprint = log2(max(cell_footprint * fft_size, 1.0));
        vec4 lods = max(vec4(0.0), vec4(log2_footprint) - log2(pushConstant._simulation_size));

        vec3 dP = vec3(0.0);
        if (ocean_quality >= OCEAN_QUALITY_HIGH)
        {
            dP.y += textureLod(fftWavesSampler, vec3(u / pushConstant._simulation_size.x, 0.0), lods.x).x * wave_atten.x;
        }
        dP.y += textureLod(fftWavesSampler, vec3(u / pushConstant._simulation_size.y, 0.0), lods.y).y * wave_atten.y;
        dP.y += textureLod(fftWavesSampler, vec3(u / pushConstant._simulation_size.z, 0.0), lods.z).z * wave_atten.z;
        if (lods.w < 7.0)
        {
            dP.y += textureLod(fftWavesSampler, vec3(u / pushConstant._simulation_size.w, 0.0), lods.w).w * wave_atten.w;
        }

        if (ocean_quality >= OCEAN_QUALITY_HIGH)
        {
            dP.xz += textureLod(fftWavesSampler, vec3(u / pushConstant._simulation_size.x, 3.0), lods.x).xy * (wave_atten.x * choppy_atten);
        }
        dP.xz += textureLod(fftWavesSampler, vec3(u / pushConstant._simulation_size.y, 3.0), lods.y).zw * (wave_atten.y * choppy_atten);
        dP.xz += textureLod(fftWavesSampler, vec3(u / pushConstant._simulation_size.z, 4.0), lods.z).xy * (wave_atten.z * choppy_atten);
        if (ocean_quality >= OCEAN_QUALITY_HIGH && lods.w < 7.0)
        {
            dP.xz += textureLod(fftWavesSampler, vec3(u / pushConstant._simulation_size.w, 4.0), lods.w).zw * (wave_atten.w * choppy_atten);
        }

        wave_disp = dP * (pushConstant._simulation_amplitude * horizon_fade);
        if (!is_under_water && vertex_water_depth < OCEAN_ATTEN_MAX_DEPTH)
        {
            // Shallow-water breaking height cap (prevents crests from penetrating sloping beaches)
            float max_wave_height = vertex_water_depth * 0.28;
            wave_disp.y = clamp(wave_disp.y, -max_wave_height, max_wave_height);
        }

        vec3 raw_normal = vec3(-dP.x, dP.y * 0.5 + 0.5, -dP.z);
        vertex_normal = safe_normalize(mix(
            vec3(0.0, 1.0, 0.0),
            raw_normal,
            saturate(pushConstant._simulation_amplitude) * smoothstep(0.0, 1.5, vertex_water_depth) * horizon_fade
        ));

        world_pos += wave_disp;
        relative_pos = world_pos - view_constants.CAMERA_POSITION.xyz;
        vertex_noise = textureLod(texture_noise, world_pos.xz * 0.005, 0.0).x;
    }

    vec3 relative_pos_prev = world_pos - view_constants.CAMERA_POSITION_PREV.xyz;
    vec4 proj_pos = view_constants.VIEW_ORIGIN_PROJECTION_JITTER * vec4(relative_pos, 1.0);
    vec4 proj_pos_prev = view_constants.VIEW_ORIGIN_PROJECTION_PREV_JITTER * vec4(relative_pos_prev, 1.0);

    // water line
    float screen_fade = 1.0f - saturate(ceil(max(abs(inPosition.x), abs(inPosition.y)) - 0.999f));
    if (dist_xz < view_constants.NEAR_FAR.y && (1.0 <= vertex_pos.y || 1.0 <= vertex_pos.x || vertex_pos.x <= -1.0))
    {
        proj_pos.xy = mix(vertex_pos.xy * proj_pos.w, proj_pos.xy, screen_fade);
    }

    // Sea-level atmosphere sun & sky irradiance (constant UV across all vertices -> 100% L1 texture cache hit, flat output)
    vec3 sea_atm_point = vec3(0.0, max(0.0, scene_constants.SEA_HEIGHT * ATMOSPHERE_RATIO), 0.0) - atmosphere_constants.earth_center;
    vec3 sky_irradiance = vec3(0.0);
    vec3 sun_irradiance = GetSunAndSkyIrradiance(
        ATMOSPHERE,
        atmosphere_constants,
        transmittance_texture,
        irradiance_texture,
        sea_atm_point,
        vec3(0.0, 1.0, 0.0),
        -light_data.LIGHT_DIRECTION.xyz,
        false,
        sky_irradiance
    );

    vs_output.uvs_and_wave = vec4(u, wave_disp.y, length(wave_disp.xz));
    vs_output.relative_pos_and_fade = vec4(relative_pos, screen_fade);
    vs_output.normal_and_noise = vec4(vertex_normal, vertex_noise);
    vs_output.proj_pos_prev_xyw = vec3(proj_pos_prev.xy, proj_pos_prev.w);
    vs_sun_irradiance = sun_irradiance;
    vs_sky_irradiance = sky_irradiance;
    gl_Position = proj_pos;
}
