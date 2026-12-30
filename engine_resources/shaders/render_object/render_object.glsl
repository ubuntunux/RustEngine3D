// bindings
layout(binding = USER_BINDING_INDEX0) uniform texture2D textureBase;
layout(binding = USER_BINDING_INDEX1) uniform texture2D textureMaterial;
layout(binding = USER_BINDING_INDEX2) uniform texture2D textureNormal;

// push constant
BEGIN_PUSH_CONSTANT(PushConstant_RenderObject)
    vec4 _emissive_color;
    float _emissive_intensity;
    float _surface_emissive_intensity;
    float _emissive_pad1;
    float _emissive_pad2;
END_PUSH_CONSTANT()

#if SHADER_STAGE_FLAG == VERTEX
VERTEX_SHADER_MAIN()
{

}

#elif SHADER_STAGE_FLAG == FRAGMENT
FRAGMENT_SHADER_MAIN()
{
    vec4 tex_color = texture(sampler2D(textureBase, g_samplers[SAMPLER_ANISO_REPEAT]), in_vertex_output._texCoord);
    vec4 tint_color = GET_PUSH_CONSTANT_BASE()._color;
    out_base_color.xyz = pow(tex_color.xyz, vec3(2.2)) * pow(tint_color.xyz, vec3(2.2));
    out_base_color.w = tex_color.w * tint_color.w;
    vec4 mat_sample = texture(sampler2D(textureMaterial, g_samplers[SAMPLER_ANISO_REPEAT]), in_vertex_output._texCoord);
    float emissive_mask = mat_sample.z;
    float emissive_intensity = max(GET_PUSH_CONSTANT()._emissive_intensity, 0.0);
    vec4 emissive_override = GET_PUSH_CONSTANT()._emissive_color;
    out_material = mat_sample;
    out_material.z = clamp(emissive_mask * emissive_intensity, 0.0, 1.0);
    if (emissive_override.w > 0.001 && out_material.z > 0.001)
    {
        float override_blend = clamp(emissive_mask * emissive_override.w, 0.0, 1.0);
        out_base_color.xyz = mix(out_base_color.xyz, emissive_override.xyz, override_blend);
    }
    float surface_emissive = max(GET_PUSH_CONSTANT()._surface_emissive_intensity, 0.0);
    if (surface_emissive > 0.001)
    {
        float blend = clamp(surface_emissive * 0.22, 0.0, 0.50);
        out_base_color.xyz = mix(out_base_color.xyz, emissive_override.xyz, blend);
        float cur_emissive = decode_emissive_intensity(out_material.z);
        out_material.z = encode_emissive_intensity(max(cur_emissive, surface_emissive));
    }
#if (RenderObjectType_Skeletal == RenderObjectType)
    out_material.x = clamp(out_material.x, 0.05, 0.65);
    out_material.w = encode_shading_model(ShadingModel_Character);
#else
    out_material.x = clamp(out_material.x, 0.05, 0.82);
    out_material.w = encode_shading_model(ShadingModel_Default);
#endif
    out_tangent_normal = unpack_normal_map(texture(sampler2D(textureNormal, g_samplers[SAMPLER_ANISO_REPEAT]), in_vertex_output._texCoord).xy);
}
#endif