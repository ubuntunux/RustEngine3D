#version 450
#extension GL_ARB_separate_shader_objects : enable
#extension GL_GOOGLE_include_directive : enable

#include "scene_constants.glsl"

layout(binding = 0) uniform texture2D texture_stamp_atlas;
layout(binding = 1) uniform sampler g_samplers[GLOBAL_SAMPLER_COUNT];

layout(push_constant) uniform PushConstant_RenderCaveMural {
    vec4 _center_scale;
    vec4 _rot_flip_seed;
    vec4 _atlas_uv_rect;
    vec4 _color_opacity;
} push_constant;

layout(location = 0) in vec2 inAtlasUv;
layout(location = 1) in vec2 inCanvasUv;
layout(location = 2) in vec2 inLocalUv;

layout(location = 0) out vec4 outColor;

float mural_hash21(vec2 p) {
    p = fract(p * vec2(123.34, 456.21));
    p += dot(p, p + 45.32);
    return fract(p.x * p.y);
}

void main() {
    float mask = texture(sampler2D(texture_stamp_atlas, g_samplers[SAMPLER_LINEAR_CLAMP]), inAtlasUv).a;
    if (mask <= 0.02) {
        discard;
    }
    // Subtle seeded rock-tooth pigment breakup so stamps feel hand-rubbed into limestone.
    float seed = push_constant._rot_flip_seed.z;
    float grain = mural_hash21(floor(inCanvasUv * vec2(512.0, 128.0)) + vec2(seed * 17.3, seed * 9.1));
    float tooth = mix(0.84, 1.0, grain);

    float is_preview = push_constant._rot_flip_seed.w;
    float alpha = clamp(mask * push_constant._color_opacity.w * tooth, 0.0, 1.0);
    if (is_preview > 0.5) {
        // Subtle dashed rim highlight for the live placement ghost preview.
        vec2 edge_dist = min(inLocalUv, 1.0 - inLocalUv);
        float border = min(edge_dist.x, edge_dist.y);
        float rim = (1.0 - smoothstep(0.0, 0.035, border)) * 0.45;
        vec3 col = mix(push_constant._color_opacity.rgb, vec3(1.15, 0.96, 0.62), rim);
        outColor = vec4(col, alpha * 0.72);
    } else {
        outColor = vec4(push_constant._color_opacity.rgb, alpha);
    }
}
