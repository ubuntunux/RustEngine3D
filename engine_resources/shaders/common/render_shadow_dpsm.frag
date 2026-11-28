#version 450
#extension GL_ARB_separate_shader_objects : enable
#extension GL_GOOGLE_include_directive : enable

// Minimal depth-only Dual-Paraboloid Shadow Map fragment shader for guaranteed-opaque materials.
// Skips all albedo/terrain/triplanar texture fetches while preserving exact hemisphere clipping
// and per-fragment Reverse-Z depth precision.
#include "render_object_common.glsl"

void main() {
    vec3 world_pos = in_vertex_output._relative_position.xyz + view_constants.CAMERA_POSITION;
    vec3 light_pos = light_data.DPSM_LIGHT_POS_RADIUS.xyz;
    float light_radius = max(light_data.DPSM_LIGHT_POS_RADIUS.w, 0.001);
    float hemi_sign = (light_data.DPSM_PARAMS.y == 0) ? 1.0 : -1.0;
    vec3 L = world_pos - light_pos;
    L.x *= hemi_sign;
    L.z *= hemi_sign;
    // Clip geometry behind this hemisphere (small margin avoids seam holes at equator)
    if (L.z < -0.02 * light_radius)
    {
        discard;
    }
    float dist = length(L);
    if (dist > light_radius)
    {
        discard;
    }
    float rev_z = clamp(1.0 - dist / light_radius, 0.0, 1.0);
    gl_FragDepth = rev_z;
    outDepth = rev_z;
}
