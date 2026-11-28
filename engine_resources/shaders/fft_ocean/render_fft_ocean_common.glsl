#include "../precomputed_atmosphere/atmosphere_predefined.glsl"
#include "common_fft_ocean.glsl"

layout(binding = 0) uniform SceneConstants
{
    SCENE_CONSTANTS scene_constants;
};
layout(binding = 1) uniform ViewConstants
{
    VIEW_CONSTANTS view_constants;
};
layout(binding = 2) uniform LightData
{
    LIGHT_DATA light_data;
};
layout(binding = 3) uniform PointLights
{
    POINT_LIGHTS point_lights;
};
layout(binding = 4) uniform AtmosphereConstants
{
    ATMOSPHERE_CONSTANTS atmosphere_constants;
};
layout(binding = 5) uniform sampler2DArray fftWavesSampler;
layout(binding = 6) uniform sampler2D texture_scene;
layout(binding = 7) uniform sampler2D texture_depth;
layout(binding = 8) uniform sampler2D texture_shadow;
layout(binding = 9) uniform samplerCube texture_probe;
layout(binding = 10) uniform sampler2D texture_noise;
layout(binding = 11) uniform sampler3D texture_caustic;
layout(binding = 12) uniform sampler2D texture_foam;
layout(binding = 13) uniform sampler2D transmittance_texture;
layout(binding = 14) uniform sampler2D irradiance_texture;
layout(binding = 15) uniform sampler3D scattering_texture;
layout(binding = 16) uniform sampler3D single_mie_scattering_texture;

struct VERTEX_OUTPUT
{
    vec4 uvs;
    vec3 wave_offset;
    float shadow_factor;
    float vertex_noise;
    float screen_fade;
    vec3 vertex_normal;
    vec3 relative_pos;
    vec4 proj_pos;
    vec3 sun_irradiance;
    vec3 sky_irradiance;
    vec3 in_scatter;
};

const float OCEAN_ATTEN_MAX_DEPTH = 20.0;
const float OCEAN_DEEP_WATER_DEPTH = 100.0;

// Per-cascade depth attenuation: long open-sea swells damp in deeper water,
// while fine capillary ripples persist close to the shoreline.
vec4 compute_wave_depth_attenuation(const float water_depth)
{
    return vec4(
        smoothstep(3.0, 18.0, water_depth),
        smoothstep(1.2, 8.0, water_depth),
        smoothstep(0.25, 3.0, water_depth),
        smoothstep(0.02, 0.75, water_depth)
    );
}

// Reconstruct vertical water depth (SEA_HEIGHT - opaque_y) from SceneDepth (HierarchicalMinZ mip 0).
// High foreground occluders well above max wave height (e.g., overhanging canopies) are ignored
// so distant visible ocean behind them is not pulled down.
float sample_scene_water_depth(
    const vec2 screen_uv,
    const float ocean_plane_dist,
    const bool is_under_water
)
{
    if (is_under_water)
    {
        return OCEAN_ATTEN_MAX_DEPTH;
    }

    vec2 clamped_uv = clamp(screen_uv, vec2(0.001), vec2(0.999));
    float device_depth = textureLod(texture_depth, clamped_uv, 0.0).x;
    if (device_depth <= 0.0)
    {
        return OCEAN_ATTEN_MAX_DEPTH;
    }

    vec3 scene_relative_pos = relative_world_from_device_depth(
        view_constants.INV_VIEW_ORIGIN_PROJECTION_JITTER,
        clamped_uv,
        device_depth
    ).xyz;
    float scene_dist = length(scene_relative_pos);
    float scene_world_y = scene_relative_pos.y + view_constants.CAMERA_POSITION.y;

    float occluder_above = smoothstep(1.5, 3.0, scene_world_y - scene_constants.SEA_HEIGHT);
    float occluder_in_front = smoothstep(2.5, 6.0, ocean_plane_dist - scene_dist);
    float raw_depth = clamp(scene_constants.SEA_HEIGHT - scene_world_y, 0.0, OCEAN_ATTEN_MAX_DEPTH);
    return mix(raw_depth, OCEAN_ATTEN_MAX_DEPTH, occluder_above * occluder_in_front);
}
