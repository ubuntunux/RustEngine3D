use crate::render_pass::render_object::common;
use crate::render_pass::render_object::common::{USER_BINDING_INDEX0, USER_BINDING_INDEX1, USER_BINDING_INDEX2};
use crate::renderer::push_constants::{
    PushConstant, PushConstant_RenderObjectBase, PushConstantName, PushConstantParameter,
};
use crate::renderer::renderer_data::RendererData;
use crate::vulkan_context::descriptor::{DescriptorDataCreateInfo, DescriptorResourceType};
use crate::vulkan_context::render_pass::RenderPassDataCreateInfo;
use ash::vk;
use nalgebra::Vector4;
use serde::{Deserialize, Serialize};

#[repr(C)]
#[allow(non_camel_case_types)]
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq)]
#[serde(default)]
pub struct PushConstant_RenderObject {
    pub push_constant_base: PushConstant_RenderObjectBase,
    pub _emissive_color: Vector4<f32>,
    pub _emissive_intensity: f32,
    #[serde(alias = "_emissive_pad0")]
    pub _surface_emissive_intensity: f32,
    pub _emissive_pad1: f32,
    pub _emissive_pad2: f32,
}

impl Default for PushConstant_RenderObject {
    fn default() -> PushConstant_RenderObject {
        PushConstant_RenderObject {
            push_constant_base: PushConstant_RenderObjectBase::default(),
            _emissive_color: Vector4::new(0.0, 0.0, 0.0, 0.0),
            _emissive_intensity: 1.0,
            _surface_emissive_intensity: 0.0,
            _emissive_pad1: 0.0,
            _emissive_pad2: 0.0,
        }
    }
}

impl PushConstantName for PushConstant_RenderObject {
    fn get_push_constant_name(&self) -> &str {
        "PushConstant_RenderObject"
    }
}

impl PushConstant for PushConstant_RenderObject {
    fn get_push_constant_parameter(&self, key: &str) -> PushConstantParameter {
        match key {
            "_emissive_color" => PushConstantParameter::Float4(self._emissive_color),
            "_emissive_intensity" => PushConstantParameter::Float(self._emissive_intensity),
            "_surface_emissive_intensity" => PushConstantParameter::Float(self._surface_emissive_intensity),
            _ => self.push_constant_base.get_push_constant_parameter(key),
        }
    }
    fn set_push_constant_parameter(&mut self, key: &str, value: &PushConstantParameter) -> bool {
        match key {
            "_emissive_color" => {
                if let PushConstantParameter::Float4(color) = value {
                    self._emissive_color = *color;
                }
                true
            }
            "_emissive_intensity" => {
                match value {
                    PushConstantParameter::Float(intensity) => self._emissive_intensity = *intensity,
                    PushConstantParameter::Int(intensity) => self._emissive_intensity = *intensity as f32,
                    _ => {}
                }
                true
            }
            "_surface_emissive_intensity" => {
                if let PushConstantParameter::Float(intensity) = value {
                    self._surface_emissive_intensity = *intensity;
                }
                true
            }
            _ => self.push_constant_base.set_push_constant_parameter(key, value),
        }
    }
}

pub fn get_push_constant_data() -> Box<dyn PushConstant> {
    Box::new(PushConstant_RenderObject::default())
}

pub fn get_descriptor_data_create_infos() -> Vec<DescriptorDataCreateInfo> {
    vec![
        DescriptorDataCreateInfo {
            _descriptor_binding_index: USER_BINDING_INDEX0,
            _descriptor_name: String::from("textureBase"),
            _descriptor_resource_type: DescriptorResourceType::Image,
            _descriptor_shader_stage: vk::ShaderStageFlags::FRAGMENT,
            ..Default::default()
        },
        DescriptorDataCreateInfo {
            _descriptor_binding_index: USER_BINDING_INDEX1,
            _descriptor_name: String::from("textureMaterial"),
            _descriptor_resource_type: DescriptorResourceType::Image,
            _descriptor_shader_stage: vk::ShaderStageFlags::FRAGMENT,
            ..Default::default()
        },
        DescriptorDataCreateInfo {
            _descriptor_binding_index: USER_BINDING_INDEX2,
            _descriptor_name: String::from("textureNormal"),
            _descriptor_resource_type: DescriptorResourceType::Image,
            _descriptor_shader_stage: vk::ShaderStageFlags::FRAGMENT,
            ..Default::default()
        },
    ]
}

pub fn get_render_pass_data_create_infos(renderer_data: &RendererData) -> Vec<RenderPassDataCreateInfo> {
    common::get_render_pass_data_create_infos(
        renderer_data,
        vk::CullModeFlags::BACK,
        "render_object",
        "render_object/render_object.vert",
        "render_object/render_object.frag",
        &get_push_constant_data(),
        &get_descriptor_data_create_infos(),
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::renderer::push_constants::PushConstantSize;

    #[test]
    fn test_push_constant_render_object_emissive_parameters_and_layout() {
        let mut pc = PushConstant_RenderObject::default();
        assert_eq!(pc.get_size(), 64);
        assert!(pc.get_size() <= 128);

        match pc.get_push_constant_parameter("_emissive_intensity") {
            PushConstantParameter::Float(v) => assert!((v - 1.0).abs() < 1e-6),
            other => panic!("expected Float(1.0), got {:?}", other),
        }
        match pc.get_push_constant_parameter("_emissive_color") {
            PushConstantParameter::Float4(v) => assert_eq!(v, Vector4::new(0.0, 0.0, 0.0, 0.0)),
            other => panic!("expected Float4(0), got {:?}", other),
        }

        assert!(pc.set_push_constant_parameter("_emissive_intensity", &PushConstantParameter::Float(0.0)));
        match pc.get_push_constant_parameter("_emissive_intensity") {
            PushConstantParameter::Float(v) => assert!((v - 0.0).abs() < 1e-6),
            other => panic!("expected Float(0.0), got {:?}", other),
        }

        assert!(pc.set_push_constant_parameter("_emissive_intensity", &PushConstantParameter::Int(1)));
        match pc.get_push_constant_parameter("_emissive_intensity") {
            PushConstantParameter::Float(v) => assert!((v - 1.0).abs() < 1e-6),
            other => panic!("expected Float(1.0), got {:?}", other),
        }

        let red = Vector4::new(1.0, 0.04, 0.01, 1.0);
        assert!(pc.set_push_constant_parameter("_emissive_color", &PushConstantParameter::Float4(red)));
        match pc.get_push_constant_parameter("_emissive_color") {
            PushConstantParameter::Float4(v) => assert_eq!(v, red),
            other => panic!("expected red Float4, got {:?}", other),
        }

        let tint = Vector4::new(0.5, 0.6, 0.7, 1.0);
        assert!(pc.set_push_constant_parameter("_color", &PushConstantParameter::Float4(tint)));
        match pc.get_push_constant_parameter("_color") {
            PushConstantParameter::Float4(v) => assert_eq!(v, tint),
            other => panic!("expected delegated _color, got {:?}", other),
        }

        match pc.get_push_constant_parameter("_surface_emissive_intensity") {
            PushConstantParameter::Float(v) => assert!((v - 0.0).abs() < 1e-6),
            other => panic!("expected Float(0.0) default surface emissive, got {:?}", other),
        }
        assert!(pc.set_push_constant_parameter("_surface_emissive_intensity", &PushConstantParameter::Float(1.15)));
        match pc.get_push_constant_parameter("_surface_emissive_intensity") {
            PushConstantParameter::Float(v) => assert!((v - 1.15).abs() < 1e-6),
            other => panic!("expected Float(1.15), got {:?}", other),
        }
    }
}
