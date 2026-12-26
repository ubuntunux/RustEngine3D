use std::path::PathBuf;

use crate::renderer::image_sampler::GLOBAL_SAMPLERS_DESCRIPTOR_NAME;
use crate::renderer::push_constants::{PushConstant, PushConstantName, PushConstantParameter};
use crate::renderer::render_target::RenderTargetType;
use crate::renderer::renderer_data::RendererData;
use crate::vulkan_context::descriptor::{DescriptorDataCreateInfo, DescriptorResourceType};
use crate::vulkan_context::framebuffer::{self, FramebufferDataCreateInfo, RenderTargetInfo};
use crate::vulkan_context::geometry_buffer::{VertexData, VertexDataBase};
use crate::vulkan_context::render_pass::{
    DepthStencilStateCreateInfo, ImageAttachmentDescription, PipelineDataCreateInfo, PipelinePushConstantData,
    RenderPassDataCreateInfo,
};
use crate::vulkan_context::vulkan_context;
use ash::vk;
use nalgebra::Vector4;
use serde::{Deserialize, Serialize};

pub const RENDER_CAVE_MURAL_PASS_NAME: &str = "render_cave_mural";
pub const RENDER_CAVE_MURAL_MATINST_NAME: &str = "common/render_cave_mural";

#[repr(C)]
#[allow(non_camel_case_types)]
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq)]
#[serde(default)]
pub struct PushConstant_RenderCaveMural {
    /// x = center u (0..1), y = center v (0..1), z = half-width in U, w = half-height in V
    pub _center_scale: Vector4<f32>,
    /// x = rotation radians, y = flip_x (-1.0 or 1.0), z = grain seed, w = preview ghost flag (0.0/1.0)
    pub _rot_flip_seed: Vector4<f32>,
    /// x = atlas u offset, y = atlas v offset, z = atlas u size, w = atlas v size
    pub _atlas_uv_rect: Vector4<f32>,
    /// xyz = linear pigment rgb (values > 1.0 produce subtle HDR mineral glow), w = opacity
    pub _color_opacity: Vector4<f32>,
}

impl Default for PushConstant_RenderCaveMural {
    fn default() -> Self {
        Self {
            _center_scale: Vector4::new(0.5, 0.5, 0.05, 0.2),
            _rot_flip_seed: Vector4::new(0.0, 1.0, 0.0, 0.0),
            _atlas_uv_rect: Vector4::new(0.0, 0.0, 0.125, 0.125),
            _color_opacity: Vector4::new(0.68, 0.24, 0.09, 0.9),
        }
    }
}

impl PushConstantName for PushConstant_RenderCaveMural {
    fn get_push_constant_name(&self) -> &str {
        "PushConstant_RenderCaveMural"
    }
}

impl PushConstant for PushConstant_RenderCaveMural {
    fn get_push_constant_parameter(&self, key: &str) -> PushConstantParameter {
        match key {
            "_center_scale" => PushConstantParameter::Float4(self._center_scale),
            "_rot_flip_seed" => PushConstantParameter::Float4(self._rot_flip_seed),
            "_atlas_uv_rect" => PushConstantParameter::Float4(self._atlas_uv_rect),
            "_color_opacity" => PushConstantParameter::Float4(self._color_opacity),
            _ => PushConstantParameter::None,
        }
    }

    fn set_push_constant_parameter(&mut self, key: &str, value: &PushConstantParameter) -> bool {
        if let PushConstantParameter::Float4(v) = *value {
            match key {
                "_center_scale" => {
                    self._center_scale = v;
                    return true;
                }
                "_rot_flip_seed" => {
                    self._rot_flip_seed = v;
                    return true;
                }
                "_atlas_uv_rect" => {
                    self._atlas_uv_rect = v;
                    return true;
                }
                "_color_opacity" => {
                    self._color_opacity = v;
                    return true;
                }
                _ => {}
            }
        }
        false
    }
}

pub fn get_framebuffer_data_create_info(renderer_data: &RendererData) -> FramebufferDataCreateInfo {
    framebuffer::create_framebuffer_data_create_info(
        &[RenderTargetInfo {
            _texture_data: renderer_data.get_render_target(RenderTargetType::CaveMural),
            _target_layer: 0,
            _target_mip_level: 0,
            _clear_value: Some(vulkan_context::get_color_clear_value(0.0, 0.0, 0.0, 0.0)),
        }],
        &[],
        &[],
    )
}

pub fn get_render_pass_data_create_info(renderer_data: &RendererData) -> RenderPassDataCreateInfo {
    let render_pass_name = String::from(RENDER_CAVE_MURAL_PASS_NAME);
    let framebuffer_data_create_info = get_framebuffer_data_create_info(renderer_data);
    let sample_count = framebuffer_data_create_info._framebuffer_sample_count;
    let color_attachment_descriptions: Vec<ImageAttachmentDescription> = framebuffer_data_create_info
        ._framebuffer_color_attachment_formats
        .iter()
        .map(|format| ImageAttachmentDescription {
            _attachment_image_format: *format,
            _attachment_image_samples: sample_count,
            _attachment_load_operation: vk::AttachmentLoadOp::CLEAR,
            _attachment_store_operation: vk::AttachmentStoreOp::STORE,
            _attachment_initial_layout: vk::ImageLayout::UNDEFINED,
            _attachment_final_layout: vk::ImageLayout::GENERAL,
            _attachment_reference_layout: vk::ImageLayout::COLOR_ATTACHMENT_OPTIMAL,
            ..Default::default()
        })
        .collect();

    let subpass_dependencies = vec![
        vk::SubpassDependency {
            src_subpass: vk::SUBPASS_EXTERNAL,
            dst_subpass: 0,
            src_stage_mask: vk::PipelineStageFlags::FRAGMENT_SHADER,
            src_access_mask: vk::AccessFlags::SHADER_READ,
            dst_stage_mask: vk::PipelineStageFlags::COLOR_ATTACHMENT_OUTPUT,
            dst_access_mask: vk::AccessFlags::COLOR_ATTACHMENT_WRITE,
            dependency_flags: vk::DependencyFlags::BY_REGION,
        },
        vk::SubpassDependency {
            src_subpass: 0,
            dst_subpass: vk::SUBPASS_EXTERNAL,
            src_stage_mask: vk::PipelineStageFlags::COLOR_ATTACHMENT_OUTPUT,
            src_access_mask: vk::AccessFlags::COLOR_ATTACHMENT_WRITE,
            dst_stage_mask: vk::PipelineStageFlags::FRAGMENT_SHADER,
            dst_access_mask: vk::AccessFlags::SHADER_READ,
            dependency_flags: vk::DependencyFlags::BY_REGION,
        },
    ];

    // Proper RGBA over-blending with full RGBA write mask so alpha accumulates across stamps.
    let blend_state = vk::PipelineColorBlendAttachmentState {
        blend_enable: vk::TRUE,
        src_color_blend_factor: vk::BlendFactor::SRC_ALPHA,
        dst_color_blend_factor: vk::BlendFactor::ONE_MINUS_SRC_ALPHA,
        color_blend_op: vk::BlendOp::ADD,
        src_alpha_blend_factor: vk::BlendFactor::ONE,
        dst_alpha_blend_factor: vk::BlendFactor::ONE_MINUS_SRC_ALPHA,
        alpha_blend_op: vk::BlendOp::ADD,
        color_write_mask: vk::ColorComponentFlags::R
            | vk::ColorComponentFlags::G
            | vk::ColorComponentFlags::B
            | vk::ColorComponentFlags::A,
    };

    let pipeline_data_create_infos = vec![PipelineDataCreateInfo {
        _pipeline_data_create_info_name: String::from(RENDER_CAVE_MURAL_PASS_NAME),
        _pipeline_vertex_shader_file: PathBuf::from("common/render_cave_mural.vert"),
        _pipeline_fragment_shader_file: PathBuf::from("common/render_cave_mural.frag"),
        _pipeline_bind_point: vk::PipelineBindPoint::GRAPHICS,
        _pipeline_dynamic_states: vec![vk::DynamicState::VIEWPORT, vk::DynamicState::SCISSOR],
        _pipeline_sample_count: sample_count,
        _pipeline_cull_mode: vk::CullModeFlags::NONE,
        _pipeline_color_blend_operations: vec![blend_state; color_attachment_descriptions.len()],
        _depth_stencil_state_create_info: DepthStencilStateCreateInfo {
            _depth_write_enable: false,
            _depth_test_enable: false,
            ..Default::default()
        },
        _vertex_input_bind_descriptions: VertexData::get_vertex_input_binding_descriptions(),
        _vertex_input_attribute_descriptions: VertexData::create_vertex_input_attribute_descriptions(),
        _push_constant_data_list: vec![PipelinePushConstantData {
            _stage_flags: vk::ShaderStageFlags::ALL,
            _offset: 0,
            _push_constant: Box::new(PushConstant_RenderCaveMural::default()),
        }],
        _descriptor_data_create_infos: vec![
            DescriptorDataCreateInfo {
                _descriptor_binding_index: 0,
                _descriptor_name: String::from("texture_stamp_atlas"),
                _descriptor_resource_type: DescriptorResourceType::Image,
                _descriptor_shader_stage: vk::ShaderStageFlags::FRAGMENT,
                ..Default::default()
            },
            DescriptorDataCreateInfo {
                _descriptor_binding_index: 1,
                _descriptor_name: String::from(GLOBAL_SAMPLERS_DESCRIPTOR_NAME),
                _descriptor_resource_type: DescriptorResourceType::ImmutableSamplerArray,
                _descriptor_shader_stage: vk::ShaderStageFlags::FRAGMENT,
                ..Default::default()
            },
        ],
        ..Default::default()
    }];

    RenderPassDataCreateInfo {
        _render_pass_create_info_name: render_pass_name,
        _render_pass_framebuffer_create_info: framebuffer_data_create_info,
        _color_attachment_descriptions: color_attachment_descriptions,
        _depth_attachment_descriptions: Vec::new(),
        _resolve_attachment_descriptions: Vec::new(),
        _subpass_dependencies: subpass_dependencies,
        _pipeline_data_create_infos: pipeline_data_create_infos,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_render_cave_mural_push_constant_size() {
        assert_eq!(std::mem::size_of::<PushConstant_RenderCaveMural>(), 64);
        assert!(std::mem::size_of::<PushConstant_RenderCaveMural>() <= 128);
    }
}
