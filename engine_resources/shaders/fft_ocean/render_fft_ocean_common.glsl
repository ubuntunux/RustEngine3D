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
layout(binding = 17) uniform sampler2D texture_foam_normal;

#define OCEAN_CONSTANTS_DEFINED 1
const int MAX_OCEAN_RIPPLES = 32;
struct OCEAN_RIPPLE_DATA
{
    int RIPPLE_COUNT;
    int RESERVED0;
    int RESERVED1;
    int RESERVED2;
    vec4 RIPPLES[MAX_OCEAN_RIPPLES];
    vec4 RIPPLE_META[MAX_OCEAN_RIPPLES];
};
layout(binding = 18) uniform OceanRippleData
{
    OCEAN_RIPPLE_DATA ocean_ripple_data;
};

struct VERTEX_OUTPUT
{
    vec4 uvs_and_wave;          // xy: undisplaced world_pos.xz, z: wave_disp.y, w: length(wave_disp.xz)
    vec4 relative_pos_and_fade; // xyz: relative_pos, w: screen_fade
    vec4 normal_and_noise;      // xyz: vertex_normal, w: vertex_noise
    vec3 proj_pos_prev_xyw;     // xy: proj_pos_prev.xy, z: proj_pos_prev.w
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
// Any opaque surface at or above SEA_HEIGHT (beaches, rocks, cliffs, overhanging foliage) returns 0.0
// so waves remain calm and never spike upward at foreground silhouette boundaries.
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
    float scene_world_y = scene_relative_pos.y + view_constants.CAMERA_POSITION.y;
    return clamp(scene_constants.SEA_HEIGHT - scene_world_y, 0.0, OCEAN_ATTEN_MAX_DEPTH);
}
