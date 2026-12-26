#version 450
#extension GL_ARB_separate_shader_objects : enable
#extension GL_GOOGLE_include_directive : enable

layout(push_constant) uniform PushConstant_RenderCaveMural {
    vec4 _center_scale;
    vec4 _rot_flip_seed;
    vec4 _atlas_uv_rect;
    vec4 _color_opacity;
} push_constant;

layout(location = 0) in vec3 inPosition;
layout(location = 1) in vec3 inNormal;
layout(location = 2) in vec3 inTangent;
layout(location = 3) in vec4 inColor;
layout(location = 4) in vec2 inTexCoord;

layout(location = 0) out vec2 outAtlasUv;
layout(location = 1) out vec2 outCanvasUv;
layout(location = 2) out vec2 outLocalUv;

void main() {
    // `quad` vertices span [-1, 1] in XY.
    vec2 local = inPosition.xy;
    float rot = push_constant._rot_flip_seed.x;
    float flip_x = push_constant._rot_flip_seed.y;
    float c = cos(rot);
    float s = sin(rot);
    vec2 rot_local = vec2(local.x * c - local.y * s, local.x * s + local.y * c);

    // Map center_scale into canvas UV [0, 1] -> NDC [-1, 1] (flip Y so v=1 is top of cave wall).
    vec2 canvas_uv = push_constant._center_scale.xy + rot_local * push_constant._center_scale.zw;
    vec2 ndc = vec2(canvas_uv.x * 2.0 - 1.0, (1.0 - canvas_uv.y) * 2.0 - 1.0);
    gl_Position = vec4(ndc, 0.0, 1.0);

    vec2 tile_uv = inTexCoord;
    if (flip_x < 0.0) {
        tile_uv.x = 1.0 - tile_uv.x;
    }
    // Flip V so upright PNG row 0 maps to top of the wall (v=1).
    outAtlasUv = push_constant._atlas_uv_rect.xy + tile_uv * push_constant._atlas_uv_rect.zw;
    outCanvasUv = canvas_uv;
    outLocalUv = tile_uv;
}
