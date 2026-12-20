#version 450
#extension GL_ARB_separate_shader_objects : enable
#extension GL_GOOGLE_include_directive : enable

#include "../common/scene_constants.glsl"
#include "render_particle_common.glsl"
#include "../common/utility.glsl"

layout(location = 0) in VERTEX_OUTPUT vs_output;

layout(location = 0) out vec4 outColor;

void main() {
    vec4 base_color = texture(sampler2D(textureBase, g_samplers[SAMPLER_LINEAR_REPEAT]), vs_output.texCoord);
    base_color.xyz = pow(base_color.xyz, vec3(2.2));
    base_color *= vs_output.color;

#if (BlendMode_Opaque == BlendMode)
    if(base_color.w < 0.333)
    {
        discard;
    }
#endif

    // x: roughness, y: metallic, z: emissive intensity
    vec4 material = texture(sampler2D(textureMaterial, g_samplers[SAMPLER_LINEAR_REPEAT]), vs_output.texCoord);
    vec3 normal = normalize(vs_output.tangent_to_world * unpack_normal_map(texture(sampler2D(textureNormal, g_samplers[SAMPLER_LINEAR_REPEAT]), vs_output.texCoord).xy));

#if (BlendMode_Opaque == BlendMode) || (BlendMode_AlphaBlend == BlendMode) || (BlendMode_Additive == BlendMode)
    vec3 world_position = vs_output.relative_position.xyz + view_constants.CAMERA_POSITION;
    float opacity = (BlendMode_Opaque == BlendMode) ? 1.0 : base_color.w;
    vec3 emissive_color = base_color.xyz * material.z * opacity;

    // Lightweight forward particle lighting (no CSM/PCSS, no 3D atmosphere LUTs, no wetness, no GGX)
    const vec3 L = normalize(-light_data.LIGHT_DIRECTION);
    float sun_horizon_fade = smoothstep(0.0, 0.05, L.y);
    float sun_wrap = saturate(dot(normal, L) * 0.5 + 0.5);
    vec3 diffuse_light = light_data.LIGHT_COLOR.xyz * sun_horizon_fade * (sun_wrap / PI);

    const vec2 env_size = vec2(textureSize(texture_probe, 0));
    const float max_env_mipmap = min(8.0, log2(max(env_size.x, env_size.y)) - 1.0);
    const float diffuse_irradiance_mipmap = max(1.0, max_env_mipmap - 1.0);
    float sky_hemi = normal.y * 0.5 + 0.5;
    vec3 min_ambient_fill = mix(vec3(0.04, 0.038, 0.034), vec3(0.045, 0.052, 0.065), sky_hemi);
    diffuse_light += textureLod(texture_probe, normal, diffuse_irradiance_mipmap).xyz * 1.45 + min_ambient_fill;

    float night_factor = smoothstep(0.15, -0.1, L.y);
    if (night_factor > 0.0)
    {
        vec3 moon_light_dir = -L;
        float moon_elevation = smoothstep(-0.05, 0.20, moon_light_dir.y);
        float moon_wrap = saturate(dot(normal, moon_light_dir) * 0.5 + 0.5);
        diffuse_light += scene_constants.MOON_LIGHT_COLOR * (night_factor * moon_elevation * moon_wrap);
    }

    const int light_count = min(MAX_POINT_LIGHTS, scene_constants.RENDER_POINT_LIGHT_COUNT);
    for (int i = 0; i < light_count; ++i)
    {
        const float pl_radius = point_lights.point_light_data[i].RADIUS;
        vec3 to_pl = point_lights.point_light_data[i].LIGHT_POSITION - world_position;
        const float pl_dist = length(to_pl);
        if (pl_dist <= pl_radius && pl_dist > 0.0001)
        {
            const float dist_ratio = pl_dist / max(pl_radius, 0.001);
            float window = saturate(1.0 - dist_ratio * dist_ratio * dist_ratio * dist_ratio);
            window *= window;
            const float pl_atten = window / (1.0 + pl_dist * pl_dist * 0.25);
            const float pl_wrap = saturate(dot(normal, to_pl / pl_dist) * 0.5 + 0.5);
            diffuse_light += point_lights.point_light_data[i].LIGHT_COLOR * pl_atten * (pl_wrap / PI);
        }
    }

    vec3 lit_color = max(vec3(0.0), diffuse_light * base_color.xyz);
    outColor = vec4(lit_color * opacity + emissive_color, opacity);
#endif
}