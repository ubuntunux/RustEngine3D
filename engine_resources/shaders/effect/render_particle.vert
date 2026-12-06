#version 450
#extension GL_ARB_separate_shader_objects : enable
#extension GL_GOOGLE_include_directive : enable

#include "../common/scene_constants.glsl"
#include "../common/utility.glsl"
#include "render_particle_common.glsl"

layout(location = 0) in vec3 inPosition;
layout(location = 1) in vec3 inNormal;
layout(location = 2) in vec3 inTangent;
layout(location = 3) in vec4 inColor;
layout(location = 4) in vec2 inTexCoord;
layout(location = 0) out VERTEX_OUTPUT vs_output;

void main() {
    const int instance_id = int(gl_InstanceIndex);
    const int count_buffer_index = scene_constants.GPU_PARTICLE_COUNT_BUFFER_OFFSET + pushConstant._allocated_emitter_index;
    const int particle_dead_count = gpu_particle_count_buffer[count_buffer_index]._particle_dead_count;
    const int particle_alive_count = max(0, gpu_particle_count_buffer[count_buffer_index]._particle_alive_count - particle_dead_count);
    const int update_buffer_index = scene_constants.GPU_PARTICLE_UPDATE_BUFFER_OFFSET + pushConstant._allocated_particle_offset + particle_dead_count + instance_id;
    GpuParticleUpdateBufferData particle_buffer = gpu_particle_update_buffer[update_buffer_index];
    if(particle_alive_count <= instance_id || false == check_flags_any(PARTICLE_STATE_ALIVE, particle_buffer._particle_state))
    {
        gl_Position = vec4(0.0 / 0.0);
        return;
    }

    vec4 position = vec4(inPosition, 1.0);
    vec3 relative_pos = (particle_buffer._particle_relative_transform * position).xyz;
    vec3 relative_pos_prev = relative_pos + (view_constants.CAMERA_POSITION_PREV - view_constants.CAMERA_POSITION);

    vs_output.projection_pos_prev = view_constants.VIEW_ORIGIN_PROJECTION_PREV_JITTER * vec4(relative_pos_prev, 1.0);
    vs_output.projection_pos = view_constants.VIEW_ORIGIN_PROJECTION_JITTER * vec4(relative_pos, 1.0);
    vs_output.relative_position = relative_pos;
    gl_Position = vs_output.projection_pos;

    const float play_time_ratio = saturate(particle_buffer._particle_elapsed_time / max(particle_buffer._particle_initial_life_time, 0.0001));
    const uint sub_uv_packed = gpu_particle_static_constants[pushConstant._allocated_emitter_index]._sub_uv_packed;
    const uint sub_uv_cols = max(1u, sub_uv_packed & 0xFFu);
    const uint sub_uv_rows = max(1u, (sub_uv_packed >> 8u) & 0xFFu);
    const bool fade_alpha = ((sub_uv_packed >> 16u) & 1u) != 0u;

    float alpha_fade = 1.0;
    if (fade_alpha) {
        alpha_fade = smoothstep(0.0, 0.15, play_time_ratio) * (1.0 - smoothstep(0.65, 1.0, play_time_ratio));
    }
    vs_output.color = inColor * vec4(1.0, 1.0, 1.0, alpha_fade);
    // Note : Normalization is very important because tangent_to_world may have been scaled..
    vec3 vertex_normal = normalize(inNormal);
    vec3 vertex_tangent = normalize(inTangent);
    vec3 bitangent = cross(vertex_tangent, vertex_normal);
    vs_output.tangent_to_world = mat3(particle_buffer._particle_relative_transform) * mat3(vertex_tangent, bitangent, vertex_normal);

    vec3 world_vertex_normal = vs_output.tangent_to_world[2];
    vec3 view_center_ray = vec3(view_constants.VIEW_ORIGIN[0].z, view_constants.VIEW_ORIGIN[1].z, view_constants.VIEW_ORIGIN[2].z);
    if(0.0 < dot(view_center_ray, world_vertex_normal)) {
        // back-face
        vs_output.tangent_to_world[2] = -world_vertex_normal;
    }

    if (sub_uv_cols > 1u || sub_uv_rows > 1u) {
        const uint total_frames = sub_uv_cols * sub_uv_rows;
        const uint frame_index = min(total_frames - 1u, uint(play_time_ratio * float(total_frames)));
        const uint col = frame_index % sub_uv_cols;
        const uint row = frame_index / sub_uv_cols;
        vs_output.texCoord = (inTexCoord + vec2(float(col), float(row))) / vec2(float(sub_uv_cols), float(sub_uv_rows));
    } else {
        vs_output.texCoord = inTexCoord;
    }
}
