use std::collections::HashMap;
use std::path::PathBuf;

use crate::renderer::push_constants::PushConstant;
use crate::renderer::renderer_context::RendererContext;
use crate::utilities::system::{RcRefCell, newRcRefCell};
use crate::vulkan_context::buffer::{self, BufferData};
use crate::vulkan_context::debug_utils;
use crate::vulkan_context::descriptor::{DescriptorData, DescriptorDataCreateInfo};
use crate::vulkan_context::framebuffer::FramebufferDataCreateInfo;
use crate::vulkan_context::geometry_buffer::{VertexData, VertexDataBase};
use crate::vulkan_context::shader::{create_shader_stage_create_info, destroy_shader_stage_create_info};
use ash::vk::Handle;
use ash::{Device, ext, nv, vk};

pub fn get_render_pass_pipeline_data_name(render_pass_data_name: &str, pipeline_data_name: &str) -> String {
    format!("{}/{}", render_pass_data_name, pipeline_data_name)
}

#[derive(Clone, Debug)]
pub struct RenderPassPipelineData<'a> {
    pub _render_pass_data: RcRefCell<RenderPassData<'a>>,
    pub _pipeline_data: RcRefCell<PipelineData<'a>>,
}

#[derive(Clone)]
pub struct RenderPassDataCreateInfo {
    pub _render_pass_create_info_name: String,
    pub _render_pass_framebuffer_create_info: FramebufferDataCreateInfo,
    pub _color_attachment_descriptions: Vec<ImageAttachmentDescription>,
    pub _depth_attachment_descriptions: Vec<ImageAttachmentDescription>,
    pub _resolve_attachment_descriptions: Vec<ImageAttachmentDescription>,
    pub _subpass_dependencies: Vec<vk::SubpassDependency>,
    pub _pipeline_data_create_infos: Vec<PipelineDataCreateInfo>,
}

impl Default for RenderPassDataCreateInfo {
    fn default() -> RenderPassDataCreateInfo {
        RenderPassDataCreateInfo {
            _render_pass_create_info_name: String::new(),
            _render_pass_framebuffer_create_info: FramebufferDataCreateInfo::default(),
            _color_attachment_descriptions: Vec::new(),
            _depth_attachment_descriptions: Vec::new(),
            _resolve_attachment_descriptions: Vec::new(),
            _subpass_dependencies: Vec::new(),
            _pipeline_data_create_infos: Vec::new(),
        }
    }
}

impl RenderPassDataCreateInfo {
    pub fn get_pipeline_data_create_info(&self, key: &str) -> &PipelineDataCreateInfo {
        for pipeline_data_create_info in self._pipeline_data_create_infos.iter() {
            if key == pipeline_data_create_info._pipeline_data_create_info_name {
                return pipeline_data_create_info;
            }
        }
        panic!("Not found pipeline_data_create_info: {:?}", key)
    }
}

#[derive(Clone, Debug)]
pub struct PipelineDataCreateInfo {
    pub _pipeline_data_create_info_name: String,
    pub _pipeline_bind_point: vk::PipelineBindPoint,
    pub _pipeline_create_flags: vk::PipelineCreateFlags,
    pub _pipeline_ray_generation_shader_file: PathBuf,
    pub _pipeline_ray_closet_hit_shader_file: PathBuf,
    pub _pipeline_ray_miss_shader_file: PathBuf,
    pub _pipeline_compute_shader_file: PathBuf,
    pub _pipeline_vertex_shader_file: PathBuf,
    pub _pipeline_fragment_shader_file: PathBuf,
    pub _pipeline_shader_defines: Vec<String>,
    pub _pipeline_dynamic_states: Vec<vk::DynamicState>,
    pub _pipeline_sample_count: vk::SampleCountFlags,
    pub _pipeline_polygon_mode: vk::PolygonMode,
    pub _pipeline_topology: vk::PrimitiveTopology,
    pub _pipeline_cull_mode: vk::CullModeFlags,
    pub _pipeline_front_face: vk::FrontFace,
    pub _pipeline_depth_bias_constant_factor: f32,
    pub _pipeline_depth_bias_clamp: f32,
    pub _pipeline_depth_bias_slope_factor: f32,
    pub _pipeline_line_width: f32,
    pub _pipeline_viewport: vk::Viewport,
    pub _pipeline_scissor_rect: vk::Rect2D,
    pub _pipeline_color_blend_operations: Vec<vk::PipelineColorBlendAttachmentState>,
    pub _depth_stencil_state_create_info: DepthStencilStateCreateInfo,
    pub _vertex_input_bind_descriptions: Vec<vk::VertexInputBindingDescription>,
    pub _vertex_input_attribute_descriptions: Vec<vk::VertexInputAttributeDescription>,
    pub _push_constant_data_list: Vec<PipelinePushConstantData>,
    pub _descriptor_data_create_infos: Vec<DescriptorDataCreateInfo>,
    /// Bitmask of `RenderOption` flags relevant to this shader's `layout(constant_id = 0) SPEC_RENDER_OPTION`.
    /// When non-zero, specialized `vk::Pipeline` variants are compiled on-demand per active option mask.
    pub _specialization_option_mask: u32,
    /// When true, also builds a companion `_dpsm_pipeline` compiled with `SHADOW_MODE_DPSM=1`
    /// so CSM shadow pipelines stay free of `gl_FragDepth` (`DepthReplacing`) and DPSM branches.
    pub _enable_dpsm_companion: bool,
    /// Optional fragment shader override for the DPSM companion pipeline (used when the primary
    /// CSM pipeline uses a null fragment shader for opaque depth-only rasterization).
    pub _dpsm_fragment_shader_file: PathBuf,
}

impl Default for PipelineDataCreateInfo {
    fn default() -> PipelineDataCreateInfo {
        PipelineDataCreateInfo {
            _pipeline_data_create_info_name: String::new(),
            _pipeline_create_flags: vk::PipelineCreateFlags::default(),
            _pipeline_bind_point: vk::PipelineBindPoint::GRAPHICS,
            _pipeline_compute_shader_file: PathBuf::new(),
            _pipeline_vertex_shader_file: PathBuf::new(),
            _pipeline_fragment_shader_file: PathBuf::new(),
            _pipeline_ray_generation_shader_file: PathBuf::new(),
            _pipeline_ray_closet_hit_shader_file: PathBuf::new(),
            _pipeline_ray_miss_shader_file: PathBuf::new(),
            _pipeline_shader_defines: Vec::new(),
            _pipeline_dynamic_states: vec![vk::DynamicState::VIEWPORT, vk::DynamicState::SCISSOR],
            _pipeline_sample_count: vk::SampleCountFlags::TYPE_1,
            _pipeline_polygon_mode: vk::PolygonMode::FILL,
            _pipeline_topology: vk::PrimitiveTopology::TRIANGLE_LIST,
            _pipeline_cull_mode: vk::CullModeFlags::NONE,
            _pipeline_front_face: vk::FrontFace::CLOCKWISE,
            _pipeline_depth_bias_constant_factor: 0.0,
            _pipeline_depth_bias_clamp: 0.0,
            _pipeline_depth_bias_slope_factor: 0.0,
            _pipeline_line_width: 1.0,
            _pipeline_viewport: vk::Viewport::default(),
            _pipeline_scissor_rect: vk::Rect2D::default(),
            _pipeline_color_blend_operations: Vec::new(),
            _depth_stencil_state_create_info: DepthStencilStateCreateInfo::default(),
            _vertex_input_bind_descriptions: VertexData::get_vertex_input_binding_descriptions(),
            _vertex_input_attribute_descriptions: VertexData::create_vertex_input_attribute_descriptions(),
            _push_constant_data_list: Vec::new(),
            _descriptor_data_create_infos: Vec::new(),
            _specialization_option_mask: 0,
            _enable_dpsm_companion: false,
            _dpsm_fragment_shader_file: PathBuf::new(),
        }
    }
}

impl PipelineDataCreateInfo {
    pub fn get_descriptor_binding_index(&self, descriptor_name: &str) -> u32 {
        for descriptor_data_create_info in self._descriptor_data_create_infos.iter() {
            if descriptor_data_create_info._descriptor_name == descriptor_name {
                return descriptor_data_create_info._descriptor_binding_index;
            }
        }
        panic!("Not found descriptor_binding_index: {:?}", descriptor_name);
    }
}

#[derive(Clone, Debug)]
pub struct PipelinePushConstantData {
    pub _stage_flags: vk::ShaderStageFlags,
    pub _offset: u32,
    pub _push_constant: Box<dyn PushConstant>,
}

#[derive(Clone, Debug)]
pub struct DepthStencilStateCreateInfo {
    pub _depth_test_enable: bool,
    pub _depth_write_enable: bool,
    pub _depth_compare_op: vk::CompareOp,
    pub _stencil_test_enable: bool,
    pub _front_fail_op: vk::StencilOp,       // fail the stencil test
    pub _front_pass_op: vk::StencilOp,       // pass both the depth and stencil tests
    pub _front_depth_fail_op: vk::StencilOp, // pass the stencil test and fail the depth test
    pub _front_compare_op: vk::CompareOp,
    pub _front_compare_mask: u32,
    pub _front_write_mask: u32,
    pub _front_reference: u32,
    pub _back_fail_op: vk::StencilOp,       // fail the stencil test
    pub _back_pass_op: vk::StencilOp,       // pass both the depth and stencil tests
    pub _back_depth_fail_op: vk::StencilOp, // pass the stencil test and fail the depth test
    pub _back_compare_op: vk::CompareOp,
    pub _back_compare_mask: u32,
    pub _back_write_mask: u32,
    pub _back_reference: u32,
}

impl Default for DepthStencilStateCreateInfo {
    fn default() -> DepthStencilStateCreateInfo {
        DepthStencilStateCreateInfo {
            _depth_test_enable: true,
            _depth_write_enable: true,
            _depth_compare_op: vk::CompareOp::GREATER_OR_EQUAL,
            _stencil_test_enable: false,
            _front_fail_op: vk::StencilOp::KEEP,       // fail the stencil test
            _front_pass_op: vk::StencilOp::KEEP,       // pass both the depth and stencil tests
            _front_depth_fail_op: vk::StencilOp::KEEP, // pass the stencil test and fail the depth test
            _front_compare_op: vk::CompareOp::NEVER,
            _front_compare_mask: 0,
            _front_write_mask: 0,
            _front_reference: 0,
            _back_fail_op: vk::StencilOp::KEEP,       // fail the stencil test
            _back_pass_op: vk::StencilOp::KEEP,       // pass both the depth and stencil tests
            _back_depth_fail_op: vk::StencilOp::KEEP, // pass the stencil test and fail the depth test
            _back_compare_op: vk::CompareOp::NEVER,
            _back_compare_mask: 0,
            _back_write_mask: 0,
            _back_reference: 0,
        }
    }
}

#[derive(Clone, Debug)]
pub struct ImageAttachmentDescription {
    pub _attachment_image_format: vk::Format,
    pub _attachment_image_samples: vk::SampleCountFlags,
    pub _attachment_load_operation: vk::AttachmentLoadOp,
    pub _attachment_store_operation: vk::AttachmentStoreOp,
    pub _attachment_stencil_load_operation: vk::AttachmentLoadOp,
    pub _attachment_stencil_store_operation: vk::AttachmentStoreOp,
    pub _attachment_initial_layout: vk::ImageLayout,
    pub _attachment_final_layout: vk::ImageLayout,
    pub _attachment_reference_layout: vk::ImageLayout,
}

impl Default for ImageAttachmentDescription {
    fn default() -> ImageAttachmentDescription {
        ImageAttachmentDescription {
            _attachment_image_format: vk::Format::UNDEFINED,
            _attachment_image_samples: vk::SampleCountFlags::TYPE_1,
            _attachment_load_operation: vk::AttachmentLoadOp::DONT_CARE,
            _attachment_store_operation: vk::AttachmentStoreOp::DONT_CARE,
            _attachment_stencil_load_operation: vk::AttachmentLoadOp::DONT_CARE,
            _attachment_stencil_store_operation: vk::AttachmentStoreOp::DONT_CARE,
            _attachment_initial_layout: vk::ImageLayout::UNDEFINED,
            _attachment_final_layout: vk::ImageLayout::GENERAL,
            _attachment_reference_layout: vk::ImageLayout::GENERAL,
        }
    }
}

#[derive(Clone, Debug)]
pub struct SpecializedPipelineState {
    pub _render_pass: vk::RenderPass,
    pub _has_depth_stencil_attachment: bool,
    pub _relevant_option_mask: u32,
    pub _create_info: PipelineDataCreateInfo,
    pub _specialized_pipelines: HashMap<u32, vk::Pipeline>,
}

impl SpecializedPipelineState {
    pub fn compute_cache_key(&self, render_option: u32) -> u32 {
        render_option & self._relevant_option_mask
    }
}

#[derive(Clone, Debug)]
pub struct PipelineData<'a> {
    pub _pipeline_data_name: String,
    pub _compute_shader_create_info: vk::PipelineShaderStageCreateInfo<'a>,
    pub _vertex_shader_create_info: vk::PipelineShaderStageCreateInfo<'a>,
    pub _fragment_shader_create_info: vk::PipelineShaderStageCreateInfo<'a>,
    pub _dpsm_vertex_shader_create_info: vk::PipelineShaderStageCreateInfo<'a>,
    pub _dpsm_fragment_shader_create_info: vk::PipelineShaderStageCreateInfo<'a>,
    pub _ray_tracing_shader_create_infos: [vk::PipelineShaderStageCreateInfo<'a>; 3],
    pub _pipeline: vk::Pipeline,
    pub _dpsm_pipeline: vk::Pipeline,
    pub _pipeline_bind_point: vk::PipelineBindPoint,
    pub _pipeline_layout: vk::PipelineLayout,
    pub _pipeline_dynamic_states: Vec<vk::DynamicState>,
    pub _descriptor_data: DescriptorData<'a>,
    pub _shader_binding_table: Option<BufferData>,
    pub _push_constant_data_list: Vec<PipelinePushConstantData>,
    pub _specialized_pipeline_state: Option<Box<SpecializedPipelineState>>,
}

impl<'a> Default for PipelineData<'a> {
    fn default() -> Self {
        Self {
            _pipeline_data_name: String::new(),
            _compute_shader_create_info: vk::PipelineShaderStageCreateInfo::default(),
            _vertex_shader_create_info: vk::PipelineShaderStageCreateInfo::default(),
            _fragment_shader_create_info: vk::PipelineShaderStageCreateInfo::default(),
            _dpsm_vertex_shader_create_info: vk::PipelineShaderStageCreateInfo::default(),
            _dpsm_fragment_shader_create_info: vk::PipelineShaderStageCreateInfo::default(),
            _ray_tracing_shader_create_infos: [vk::PipelineShaderStageCreateInfo::default(); 3],
            _pipeline: vk::Pipeline::null(),
            _dpsm_pipeline: vk::Pipeline::null(),
            _pipeline_bind_point: vk::PipelineBindPoint::GRAPHICS,
            _pipeline_layout: vk::PipelineLayout::null(),
            _pipeline_dynamic_states: Vec::new(),
            _descriptor_data: DescriptorData::default(),
            _shader_binding_table: None,
            _push_constant_data_list: Vec::new(),
            _specialized_pipeline_state: None,
        }
    }
}

impl<'a> PipelineData<'a> {
    /// Returns a specialized `vk::Pipeline` compiled with `layout(constant_id = 0) SPEC_RENDER_OPTION`
    /// set to `render_option & relevant_option_mask`, creating and caching it on first use.
    /// Falls back to `self._pipeline` when specialization is not enabled on this pipeline.
    pub fn get_or_create_specialized_pipeline(
        &mut self,
        device: &Device,
        debug_utils_device: &ext::debug_utils::Device,
        pipeline_cache: vk::PipelineCache,
        render_option: u32,
    ) -> vk::Pipeline {
        let Some(state) = self._specialized_pipeline_state.as_mut() else {
            return self._pipeline;
        };
        let key = state.compute_cache_key(render_option);
        if let Some(&cached_pipeline) = state._specialized_pipelines.get(&key) {
            return cached_pipeline;
        }

        let spec_entry = [vk::SpecializationMapEntry {
            constant_id: 0,
            offset: 0,
            size: std::mem::size_of::<u32>(),
        }];
        let spec_data = key.to_ne_bytes();
        let spec_info = vk::SpecializationInfo {
            map_entry_count: spec_entry.len() as u32,
            p_map_entries: spec_entry.as_ptr(),
            data_size: spec_data.len(),
            p_data: spec_data.as_ptr() as *const std::ffi::c_void,
            ..Default::default()
        };

        let mut vert_stage = self._vertex_shader_create_info;
        vert_stage.p_specialization_info = &spec_info;
        let mut frag_stage = self._fragment_shader_create_info;
        frag_stage.p_specialization_info = &spec_info;
        let shader_stages = [vert_stage, frag_stage];
        let debug_name = format!("{}_spec_{:#x}", self._pipeline_data_name, key);
        let specialized = build_graphics_pipeline(
            device,
            debug_utils_device,
            state._render_pass,
            pipeline_cache,
            self._pipeline_layout,
            &state._create_info,
            state._has_depth_stencil_attachment,
            &shader_stages,
            &debug_name,
        );
        state._specialized_pipelines.insert(key, specialized);
        log::info!(
            "Created specialized pipeline '{}' (mask={:#x}, cached={})",
            debug_name,
            key,
            state._specialized_pipelines.len()
        );
        specialized
    }
}

#[derive(Clone, Debug)]
pub struct RenderPassData<'a> {
    pub _render_pass_data_name: String,
    pub _render_pass: vk::RenderPass,
    pub _default_pipeline_data: RcRefCell<PipelineData<'a>>,
    pub _pipeline_data_map: PipelineDataMap<'a>,
}

pub type PipelineDataMap<'a> = HashMap<String, RcRefCell<PipelineData<'a>>>;
pub type RenderPassPipelineDataMap<'a> = HashMap<String, RenderPassPipelineData<'a>>;

impl<'a> RenderPassData<'a> {
    pub fn get_render_pass_data_name(&self) -> &String {
        &self._render_pass_data_name
    }

    pub fn get_render_pass(&self) -> vk::RenderPass {
        self._render_pass
    }

    pub fn get_default_pipeline_data(&self) -> &RcRefCell<PipelineData<'a>> {
        &self._default_pipeline_data
    }

    pub fn get_pipeline_data(&self, pipeline_data_name: &str) -> &RcRefCell<PipelineData<'a>> {
        let maybe_pipeline_data = self._pipeline_data_map.get(pipeline_data_name);
        match maybe_pipeline_data {
            Some(pipeline_data) => pipeline_data,
            None => self.get_default_pipeline_data(),
        }
    }
}

pub fn create_render_pass_data<'a>(
    renderer_context: &RendererContext<'a>,
    render_pass_data_create_info: &RenderPassDataCreateInfo,
    descriptor_data_list: &Vec<RcRefCell<DescriptorData<'a>>>,
) -> RenderPassData<'a> {
    let device = renderer_context.get_device();
    let debug_utils_device = renderer_context.get_debug_utils();
    let pipeline_cache = renderer_context.get_pipeline_cache();
    let render_pass = create_render_pass(device, debug_utils_device, &render_pass_data_create_info);
    let count = render_pass_data_create_info._pipeline_data_create_infos.len();
    let mut pipeline_data_map: PipelineDataMap = HashMap::new();
    let mut default_pipeline_data_name: String = String::new();
    for i in 0..count {
        let binding_point = render_pass_data_create_info._pipeline_data_create_infos[i]._pipeline_bind_point;
        let pipeline_data = match binding_point {
            vk::PipelineBindPoint::GRAPHICS => create_graphics_pipeline_data(
                device,
                debug_utils_device,
                render_pass,
                pipeline_cache,
                &render_pass_data_create_info._pipeline_data_create_infos[i],
                false == render_pass_data_create_info._depth_attachment_descriptions.is_empty(),
                &descriptor_data_list[i].borrow(),
            ),
            vk::PipelineBindPoint::COMPUTE => create_compute_pipeline_data(
                device,
                debug_utils_device,
                pipeline_cache,
                &render_pass_data_create_info._pipeline_data_create_infos[i],
                &descriptor_data_list[i].borrow(),
            ),
            vk::PipelineBindPoint::RAY_TRACING_KHR => create_ray_tracing_pipeline_data(
                device,
                renderer_context.get_command_pool(),
                renderer_context.get_graphics_queue(),
                renderer_context.get_device_memory_properties(),
                debug_utils_device,
                renderer_context.get_ray_tracing(),
                renderer_context.get_ray_tracing_properties(),
                pipeline_cache,
                &render_pass_data_create_info._pipeline_data_create_infos[i],
                &descriptor_data_list[i].borrow(),
            ),
            _ => {
                log::error!("Unknown binding point: {:?}", binding_point);
                panic!("Unknown binding point: {:?}", binding_point);
            }
        };

        if 0 == i {
            default_pipeline_data_name = pipeline_data._pipeline_data_name.clone();
        }
        pipeline_data_map.insert(pipeline_data._pipeline_data_name.clone(), newRcRefCell(pipeline_data));
    }

    log::trace!(
        "    create_render_pass_data: {}",
        render_pass_data_create_info._render_pass_create_info_name
    );
    let default_pipeline_data = pipeline_data_map.get(&default_pipeline_data_name).unwrap();
    RenderPassData {
        _render_pass_data_name: render_pass_data_create_info._render_pass_create_info_name.clone(),
        _render_pass: render_pass,
        _default_pipeline_data: default_pipeline_data.clone(),
        _pipeline_data_map: pipeline_data_map,
    }
}

pub fn destroy_render_pass_data(device: &Device, render_pass_data: &RenderPassData) {
    destroy_render_pass(
        device,
        render_pass_data._render_pass,
        &render_pass_data._render_pass_data_name,
    );
    for pipeline_data in render_pass_data._pipeline_data_map.values() {
        destroy_pipeline_data(device, &mut pipeline_data.borrow_mut());
    }
}

pub fn create_render_pass(
    device: &Device,
    debug_utils_device: &ext::debug_utils::Device,
    render_pass_data_create_info: &RenderPassDataCreateInfo,
) -> vk::RenderPass {
    let create_image_attachment = |attachment_description: &ImageAttachmentDescription| -> vk::AttachmentDescription {
        vk::AttachmentDescription {
            format: attachment_description._attachment_image_format,
            samples: attachment_description._attachment_image_samples,
            load_op: attachment_description._attachment_load_operation,
            store_op: attachment_description._attachment_store_operation,
            stencil_load_op: attachment_description._attachment_stencil_load_operation,
            stencil_store_op: attachment_description._attachment_stencil_store_operation,
            initial_layout: attachment_description._attachment_initial_layout,
            final_layout: attachment_description._attachment_final_layout,
            ..Default::default()
        }
    };
    let create_image_attachment_reference =
        |attachment_description: &ImageAttachmentDescription, index: u32| -> vk::AttachmentReference {
            vk::AttachmentReference {
                attachment: index,
                layout: attachment_description._attachment_reference_layout,
            }
        };
    let color_attachment_descriptions = &render_pass_data_create_info._color_attachment_descriptions;
    let depth_attachment_descriptions = &render_pass_data_create_info._depth_attachment_descriptions;
    let resolve_attachment_descriptions = &render_pass_data_create_info._resolve_attachment_descriptions;
    let mut attachment_descriptions: Vec<ImageAttachmentDescription> = color_attachment_descriptions.clone();
    attachment_descriptions.extend(depth_attachment_descriptions.clone());
    attachment_descriptions.extend(resolve_attachment_descriptions.clone());
    let image_attachments: Vec<vk::AttachmentDescription> = attachment_descriptions
        .iter()
        .map(|attachment_description| create_image_attachment(attachment_description))
        .collect();
    let mut description_offset: u32 = 0;
    let color_attachment_references: Vec<vk::AttachmentReference> = color_attachment_descriptions
        .iter()
        .enumerate()
        .map(|(index, ref description)| create_image_attachment_reference(description, index as u32))
        .collect();
    description_offset += color_attachment_references.len() as u32;
    let depth_attachment_references: Vec<vk::AttachmentReference> = depth_attachment_descriptions
        .iter()
        .enumerate()
        .map(|(index, ref description)| {
            create_image_attachment_reference(description, description_offset + index as u32)
        })
        .collect();
    description_offset += depth_attachment_references.len() as u32;
    let resolve_attachment_references: Vec<vk::AttachmentReference> = resolve_attachment_descriptions
        .iter()
        .enumerate()
        .map(|(index, ref description)| {
            create_image_attachment_reference(description, description_offset + index as u32)
        })
        .collect();
    let subpasses = [vk::SubpassDescription {
        pipeline_bind_point: vk::PipelineBindPoint::GRAPHICS,
        p_color_attachments: if !color_attachment_references.is_empty() {
            color_attachment_references.as_ptr()
        } else {
            std::ptr::null()
        },
        color_attachment_count: color_attachment_references.len() as u32,
        p_resolve_attachments: if !resolve_attachment_references.is_empty() {
            resolve_attachment_references.as_ptr()
        } else {
            std::ptr::null()
        },
        p_depth_stencil_attachment: if !depth_attachment_references.is_empty() {
            depth_attachment_references.as_ptr()
        } else {
            std::ptr::null()
        },
        ..Default::default()
    }];

    let render_pass_create_info = vk::RenderPassCreateInfo {
        p_attachments: image_attachments.as_ptr(),
        attachment_count: image_attachments.len() as u32,
        p_subpasses: subpasses.as_ptr(),
        subpass_count: subpasses.len() as u32,
        p_dependencies: render_pass_data_create_info._subpass_dependencies.as_ptr(),
        dependency_count: render_pass_data_create_info._subpass_dependencies.len() as u32,
        ..Default::default()
    };
    unsafe {
        let render_pass =
            device.create_render_pass(&render_pass_create_info, None).expect("vkCreatePipelineLayout failed!");
        debug_utils::set_object_debug_info(
            debug_utils_device,
            render_pass_data_create_info._render_pass_create_info_name.as_str(),
            vk::ObjectType::RENDER_PASS,
            render_pass.as_raw(),
        );
        log::debug!(
            "create_render_pass: {} {:?}",
            render_pass_data_create_info._render_pass_create_info_name,
            render_pass
        );
        render_pass
    }
}

pub fn destroy_render_pass(device: &Device, render_pass: vk::RenderPass, render_pass_name: &String) {
    log::debug!("destroy_render_pass: {} {:?}", render_pass_name, render_pass);
    unsafe {
        device.destroy_render_pass(render_pass, None);
    }
}

pub fn create_pipeline_layout(
    device: &Device,
    debug_utils_device: &ext::debug_utils::Device,
    pipeline_layout_name: &str,
    push_constant_data_list: &[PipelinePushConstantData],
    descriptor_set_layouts: &[vk::DescriptorSetLayout],
) -> vk::PipelineLayout {
    let push_constant_ranges: Vec<vk::PushConstantRange> = push_constant_data_list
        .iter()
        .map(|push_constant_data| vk::PushConstantRange {
            stage_flags: push_constant_data._stage_flags,
            offset: push_constant_data._offset,
            size: push_constant_data._push_constant.as_ref().get_size(),
        })
        .collect();

    let pipeline_create_info = vk::PipelineLayoutCreateInfo {
        p_set_layouts: descriptor_set_layouts.as_ptr(),
        set_layout_count: descriptor_set_layouts.len() as u32,
        p_push_constant_ranges: push_constant_ranges.as_ptr(),
        push_constant_range_count: push_constant_ranges.len() as u32,
        ..Default::default()
    };
    unsafe {
        let pipeline_layout =
            device.create_pipeline_layout(&pipeline_create_info, None).expect("VkCreatePipelineLayout failed!!");
        debug_utils::set_object_debug_info(
            debug_utils_device,
            pipeline_layout_name,
            vk::ObjectType::PIPELINE_LAYOUT,
            pipeline_layout.as_raw(),
        );
        log::trace!(
            "    create_pipeline_layout: {:?}({:?})",
            pipeline_layout_name,
            pipeline_layout
        );
        pipeline_layout
    }
}

pub fn destroy_pipeline_layout(device: &Device, pipeline_layout: vk::PipelineLayout) {
    log::trace!("    destroy_pipeline_layout: {:?}", pipeline_layout);
    unsafe {
        device.destroy_pipeline_layout(pipeline_layout, None);
    }
}

fn build_graphics_pipeline(
    device: &Device,
    debug_utils_device: &ext::debug_utils::Device,
    render_pass: vk::RenderPass,
    pipeline_cache: vk::PipelineCache,
    pipeline_layout: vk::PipelineLayout,
    pipeline_data_create_info: &PipelineDataCreateInfo,
    has_depth_stencil_attachment: bool,
    shader_stage_infos: &[vk::PipelineShaderStageCreateInfo],
    debug_name: &str,
) -> vk::Pipeline {
    let vertex_input_state_info = vk::PipelineVertexInputStateCreateInfo {
        vertex_binding_description_count: pipeline_data_create_info._vertex_input_bind_descriptions.len() as u32,
        p_vertex_binding_descriptions: pipeline_data_create_info._vertex_input_bind_descriptions.as_ptr(),
        vertex_attribute_description_count: pipeline_data_create_info._vertex_input_attribute_descriptions.len() as u32,
        p_vertex_attribute_descriptions: pipeline_data_create_info._vertex_input_attribute_descriptions.as_ptr(),
        ..Default::default()
    };
    let input_assembly = vk::PipelineInputAssemblyStateCreateInfo {
        topology: pipeline_data_create_info._pipeline_topology,
        primitive_restart_enable: 0,
        ..Default::default()
    };
    let dynamic_state = vk::PipelineDynamicStateCreateInfo {
        dynamic_state_count: pipeline_data_create_info._pipeline_dynamic_states.len() as u32,
        p_dynamic_states: pipeline_data_create_info._pipeline_dynamic_states.as_ptr(),
        ..Default::default()
    };
    let viewports = [pipeline_data_create_info._pipeline_viewport];
    let scissors = [pipeline_data_create_info._pipeline_scissor_rect];
    let viewport_state = vk::PipelineViewportStateCreateInfo {
        viewport_count: viewports.len() as u32,
        p_viewports: viewports.as_ptr(),
        scissor_count: scissors.len() as u32,
        p_scissors: scissors.as_ptr(),
        ..Default::default()
    };
    let depth_bias_enable: bool = 0.0 != pipeline_data_create_info._pipeline_depth_bias_constant_factor
        || 0.0 != pipeline_data_create_info._pipeline_depth_bias_clamp
        || 0.0 != pipeline_data_create_info._pipeline_depth_bias_slope_factor;
    let rasterizer = vk::PipelineRasterizationStateCreateInfo {
        depth_clamp_enable: 0,
        rasterizer_discard_enable: 0,
        polygon_mode: pipeline_data_create_info._pipeline_polygon_mode,
        cull_mode: pipeline_data_create_info._pipeline_cull_mode,
        front_face: pipeline_data_create_info._pipeline_front_face,
        depth_bias_enable: if depth_bias_enable { 1 } else { 0 },
        depth_bias_constant_factor: pipeline_data_create_info._pipeline_depth_bias_constant_factor,
        depth_bias_clamp: pipeline_data_create_info._pipeline_depth_bias_clamp,
        depth_bias_slope_factor: pipeline_data_create_info._pipeline_depth_bias_slope_factor,
        line_width: pipeline_data_create_info._pipeline_line_width,
        ..Default::default()
    };
    let multi_sampling = vk::PipelineMultisampleStateCreateInfo {
        sample_shading_enable: 0,
        rasterization_samples: pipeline_data_create_info._pipeline_sample_count,
        min_sample_shading: 1.0,
        alpha_to_coverage_enable: 0,
        alpha_to_one_enable: 0,
        ..Default::default()
    };
    let blend_constants = [0.0, 0.0, 0.0, 0.0];
    let color_blending = vk::PipelineColorBlendStateCreateInfo {
        logic_op_enable: 0,
        logic_op: vk::LogicOp::COPY,
        attachment_count: pipeline_data_create_info._pipeline_color_blend_operations.len() as u32,
        p_attachments: pipeline_data_create_info._pipeline_color_blend_operations.as_ptr(),
        blend_constants,
        ..Default::default()
    };
    let depth_stencil_state_create_info = &pipeline_data_create_info._depth_stencil_state_create_info;
    let depth_stencil_state = if has_depth_stencil_attachment {
        vk::PipelineDepthStencilStateCreateInfo {
            depth_test_enable: depth_stencil_state_create_info._depth_test_enable.into(),
            depth_write_enable: depth_stencil_state_create_info._depth_write_enable.into(),
            depth_compare_op: depth_stencil_state_create_info._depth_compare_op,
            depth_bounds_test_enable: 0,
            min_depth_bounds: 0.0,
            max_depth_bounds: 1.0,
            stencil_test_enable: depth_stencil_state_create_info._stencil_test_enable.into(),
            front: vk::StencilOpState {
                fail_op: depth_stencil_state_create_info._front_fail_op,
                pass_op: depth_stencil_state_create_info._front_pass_op,
                depth_fail_op: depth_stencil_state_create_info._front_depth_fail_op,
                compare_op: depth_stencil_state_create_info._front_compare_op,
                compare_mask: depth_stencil_state_create_info._front_compare_mask,
                write_mask: depth_stencil_state_create_info._front_write_mask,
                reference: depth_stencil_state_create_info._front_reference,
            },
            back: vk::StencilOpState {
                fail_op: depth_stencil_state_create_info._back_fail_op,
                pass_op: depth_stencil_state_create_info._back_pass_op,
                depth_fail_op: depth_stencil_state_create_info._back_depth_fail_op,
                compare_op: depth_stencil_state_create_info._back_compare_op,
                compare_mask: depth_stencil_state_create_info._back_compare_mask,
                write_mask: depth_stencil_state_create_info._back_write_mask,
                reference: depth_stencil_state_create_info._back_reference,
            },
            ..Default::default()
        }
    } else {
        vk::PipelineDepthStencilStateCreateInfo::default()
    };
    let graphics_pipeline_create_info = [vk::GraphicsPipelineCreateInfo {
        stage_count: shader_stage_infos.len() as u32,
        p_stages: shader_stage_infos.as_ptr(),
        p_vertex_input_state: &vertex_input_state_info,
        p_input_assembly_state: &input_assembly,
        p_viewport_state: &viewport_state,
        p_rasterization_state: &rasterizer,
        p_multisample_state: &multi_sampling,
        p_depth_stencil_state: &depth_stencil_state,
        p_color_blend_state: &color_blending,
        p_dynamic_state: &dynamic_state,
        layout: pipeline_layout,
        render_pass,
        subpass: 0,
        base_pipeline_handle: vk::Pipeline::null(),
        base_pipeline_index: -1,
        ..Default::default()
    }];

    unsafe {
        let graphics_pipelines = device
            .create_graphics_pipelines(pipeline_cache, &graphics_pipeline_create_info, None)
            .expect("vkCreateGraphicsPipelines failed!");
        assert_eq!(1, graphics_pipelines.len());

        debug_utils::set_object_debug_info(
            debug_utils_device,
            debug_name,
            vk::ObjectType::PIPELINE,
            graphics_pipelines[0].as_raw(),
        );
        graphics_pipelines[0]
    }
}

pub fn create_graphics_pipeline_data<'a>(
    device: &Device,
    debug_utils_device: &ext::debug_utils::Device,
    render_pass: vk::RenderPass,
    pipeline_cache: vk::PipelineCache,
    pipeline_data_create_info: &PipelineDataCreateInfo,
    has_depth_stencil_attachment: bool,
    descriptor_data: &DescriptorData<'a>,
) -> PipelineData<'a> {
    let vertex_shader_create_info = create_shader_stage_create_info(
        device,
        debug_utils_device,
        &pipeline_data_create_info._pipeline_vertex_shader_file,
        &pipeline_data_create_info._pipeline_shader_defines,
        vk::ShaderStageFlags::VERTEX,
    );
    let has_fragment_shader = !pipeline_data_create_info._pipeline_fragment_shader_file.as_os_str().is_empty();
    let fragment_shader_create_info = if has_fragment_shader {
        create_shader_stage_create_info(
            device,
            debug_utils_device,
            &pipeline_data_create_info._pipeline_fragment_shader_file,
            &pipeline_data_create_info._pipeline_shader_defines,
            vk::ShaderStageFlags::FRAGMENT,
        )
    } else {
        vk::PipelineShaderStageCreateInfo::default()
    };
    let descriptor_set_layouts = [descriptor_data._descriptor_set_layout];
    let shader_stage_infos = if has_fragment_shader {
        vec![vertex_shader_create_info, fragment_shader_create_info]
    } else {
        // Opaque Depth-Only fast path: vertex-only pipeline enables 2x hardware depth rasterization & Early-Z
        vec![vertex_shader_create_info]
    };
    let pipeline_layout = create_pipeline_layout(
        device,
        debug_utils_device,
        pipeline_data_create_info._pipeline_data_create_info_name.as_str(),
        &pipeline_data_create_info._push_constant_data_list,
        &descriptor_set_layouts,
    );
    let primary_pipeline = build_graphics_pipeline(
        device,
        debug_utils_device,
        render_pass,
        pipeline_cache,
        pipeline_layout,
        pipeline_data_create_info,
        has_depth_stencil_attachment,
        &shader_stage_infos,
        pipeline_data_create_info._pipeline_data_create_info_name.as_str(),
    );

    // Optional Dual-Paraboloid Point Light Shadow companion pipeline (compiled with SHADOW_MODE_DPSM=1)
    let mut dpsm_vertex_shader_create_info = vk::PipelineShaderStageCreateInfo::default();
    let mut dpsm_fragment_shader_create_info = vk::PipelineShaderStageCreateInfo::default();
    let mut dpsm_pipeline = vk::Pipeline::null();
    if pipeline_data_create_info._enable_dpsm_companion {
        let mut dpsm_defines = pipeline_data_create_info._pipeline_shader_defines.clone();
        dpsm_defines.push(String::from("SHADOW_MODE_DPSM=1"));
        dpsm_vertex_shader_create_info = create_shader_stage_create_info(
            device,
            debug_utils_device,
            &pipeline_data_create_info._pipeline_vertex_shader_file,
            &dpsm_defines,
            vk::ShaderStageFlags::VERTEX,
        );
        let dpsm_frag_path = if !pipeline_data_create_info._dpsm_fragment_shader_file.as_os_str().is_empty() {
            &pipeline_data_create_info._dpsm_fragment_shader_file
        } else {
            &pipeline_data_create_info._pipeline_fragment_shader_file
        };
        dpsm_fragment_shader_create_info = create_shader_stage_create_info(
            device,
            debug_utils_device,
            dpsm_frag_path,
            &dpsm_defines,
            vk::ShaderStageFlags::FRAGMENT,
        );
        let dpsm_stages = [dpsm_vertex_shader_create_info, dpsm_fragment_shader_create_info];
        let dpsm_name = format!("{}_dpsm", pipeline_data_create_info._pipeline_data_create_info_name);
        dpsm_pipeline = build_graphics_pipeline(
            device,
            debug_utils_device,
            render_pass,
            pipeline_cache,
            pipeline_layout,
            pipeline_data_create_info,
            has_depth_stencil_attachment,
            &dpsm_stages,
            &dpsm_name,
        );
    }

    let specialized_pipeline_state =
        if pipeline_data_create_info._specialization_option_mask != 0 && has_fragment_shader {
            Some(Box::new(SpecializedPipelineState {
                _render_pass: render_pass,
                _has_depth_stencil_attachment: has_depth_stencil_attachment,
                _relevant_option_mask: pipeline_data_create_info._specialization_option_mask,
                _create_info: pipeline_data_create_info.clone(),
                _specialized_pipelines: HashMap::new(),
            }))
        } else {
            None
        };

    log::trace!(
        "    create_graphics_pipeline_data: {} ({:?})",
        pipeline_data_create_info._pipeline_data_create_info_name,
        primary_pipeline
    );
    log::trace!(
        "    shaderDefines: {:?}",
        pipeline_data_create_info._pipeline_shader_defines
    );
    log::trace!(
        "    vertexShader: {:#X} {:?}",
        vertex_shader_create_info.module.as_raw(),
        pipeline_data_create_info._pipeline_vertex_shader_file
    );
    if has_fragment_shader {
        log::trace!(
            "    fragmentShader: {:#X} {:?}",
            fragment_shader_create_info.module.as_raw(),
            pipeline_data_create_info._pipeline_fragment_shader_file
        );
    } else {
        log::trace!("    fragmentShader: <None (Depth-Only)>");
    }

    PipelineData {
        _pipeline_data_name: pipeline_data_create_info._pipeline_data_create_info_name.clone(),
        _vertex_shader_create_info: vertex_shader_create_info,
        _fragment_shader_create_info: fragment_shader_create_info,
        _dpsm_vertex_shader_create_info: dpsm_vertex_shader_create_info,
        _dpsm_fragment_shader_create_info: dpsm_fragment_shader_create_info,
        _pipeline: primary_pipeline,
        _dpsm_pipeline: dpsm_pipeline,
        _pipeline_layout: pipeline_layout,
        _pipeline_bind_point: pipeline_data_create_info._pipeline_bind_point,
        _pipeline_dynamic_states: pipeline_data_create_info._pipeline_dynamic_states.clone(),
        _descriptor_data: descriptor_data.clone(),
        _push_constant_data_list: pipeline_data_create_info._push_constant_data_list.clone(),
        _specialized_pipeline_state: specialized_pipeline_state,
        ..Default::default()
    }
}

pub fn create_compute_pipeline_data<'a>(
    device: &Device,
    debug_utils_device: &ext::debug_utils::Device,
    pipeline_cache: vk::PipelineCache,
    pipeline_data_create_info: &PipelineDataCreateInfo,
    descriptor_data: &DescriptorData<'a>,
) -> PipelineData<'a> {
    let shader_create_info = create_shader_stage_create_info(
        device,
        debug_utils_device,
        &pipeline_data_create_info._pipeline_compute_shader_file,
        &pipeline_data_create_info._pipeline_shader_defines,
        vk::ShaderStageFlags::COMPUTE,
    );
    let descriptor_set_layouts = [descriptor_data._descriptor_set_layout];
    let pipeline_layout = create_pipeline_layout(
        device,
        debug_utils_device,
        pipeline_data_create_info._pipeline_data_create_info_name.as_str(),
        &pipeline_data_create_info._push_constant_data_list,
        &descriptor_set_layouts,
    );
    let pipeline_create_info = [vk::ComputePipelineCreateInfo {
        flags: pipeline_data_create_info._pipeline_create_flags,
        stage: shader_create_info,
        layout: pipeline_layout,
        base_pipeline_handle: vk::Pipeline::null(),
        base_pipeline_index: -1,
        ..Default::default()
    }];

    unsafe {
        let pipelines = device
            .create_compute_pipelines(pipeline_cache, &pipeline_create_info, None)
            .expect("vkCreateComputePipelines failed!");
        assert_eq!(1, pipelines.len());

        debug_utils::set_object_debug_info(
            debug_utils_device,
            pipeline_data_create_info._pipeline_data_create_info_name.as_str(),
            vk::ObjectType::PIPELINE,
            pipelines[0].as_raw(),
        );
        log::trace!(
            "    create_compute_pipeline_data: {} ({:?})",
            pipeline_data_create_info._pipeline_data_create_info_name,
            pipelines
        );
        log::trace!(
            "    shaderDefines: {:?}",
            pipeline_data_create_info._pipeline_shader_defines
        );
        log::trace!(
            "    computeShader: {:#X} {:?}",
            shader_create_info.module.as_raw(),
            pipeline_data_create_info._pipeline_compute_shader_file
        );

        PipelineData {
            _pipeline_data_name: pipeline_data_create_info._pipeline_data_create_info_name.clone(),
            _compute_shader_create_info: shader_create_info,
            _pipeline: pipelines[0],
            _pipeline_layout: pipeline_layout,
            _pipeline_bind_point: pipeline_data_create_info._pipeline_bind_point,
            _pipeline_dynamic_states: pipeline_data_create_info._pipeline_dynamic_states.clone(),
            _descriptor_data: descriptor_data.clone(),
            _push_constant_data_list: pipeline_data_create_info._push_constant_data_list.clone(),
            ..Default::default()
        }
    }
}

pub fn create_ray_tracing_pipeline_data<'a>(
    device: &Device,
    command_pool: vk::CommandPool,
    command_queue: vk::Queue,
    device_memory_properties: &vk::PhysicalDeviceMemoryProperties,
    debug_utils_device: &ext::debug_utils::Device,
    ray_tracing: &nv::ray_tracing::Device,
    ray_tracing_properties: &vk::PhysicalDeviceRayTracingPropertiesNV,
    pipeline_cache: vk::PipelineCache,
    pipeline_data_create_info: &PipelineDataCreateInfo,
    descriptor_data: &DescriptorData<'a>,
) -> PipelineData<'a> {
    let shader_groups = vec![
        // ray generation
        vk::RayTracingShaderGroupCreateInfoNV {
            ty: vk::RayTracingShaderGroupTypeNV::GENERAL,
            general_shader: 0,
            closest_hit_shader: vk::SHADER_UNUSED_NV,
            any_hit_shader: vk::SHADER_UNUSED_NV,
            intersection_shader: vk::SHADER_UNUSED_NV,
            ..Default::default()
        },
        // ray closet-hit
        vk::RayTracingShaderGroupCreateInfoNV {
            ty: vk::RayTracingShaderGroupTypeNV::TRIANGLES_HIT_GROUP,
            general_shader: vk::SHADER_UNUSED_NV,
            closest_hit_shader: 1,
            any_hit_shader: vk::SHADER_UNUSED_NV,
            intersection_shader: vk::SHADER_UNUSED_NV,
            ..Default::default()
        },
        // ray miss
        vk::RayTracingShaderGroupCreateInfoNV {
            ty: vk::RayTracingShaderGroupTypeNV::GENERAL,
            general_shader: 2,
            closest_hit_shader: vk::SHADER_UNUSED_NV,
            any_hit_shader: vk::SHADER_UNUSED_NV,
            intersection_shader: vk::SHADER_UNUSED_NV,
            ..Default::default()
        },
    ];
    let shader_group_count: u32 = shader_groups.len() as u32;
    let shader_create_infos = [
        create_shader_stage_create_info(
            device,
            debug_utils_device,
            &pipeline_data_create_info._pipeline_ray_generation_shader_file,
            &pipeline_data_create_info._pipeline_shader_defines,
            vk::ShaderStageFlags::RAYGEN_KHR,
        ),
        create_shader_stage_create_info(
            device,
            debug_utils_device,
            &pipeline_data_create_info._pipeline_ray_closet_hit_shader_file,
            &pipeline_data_create_info._pipeline_shader_defines,
            vk::ShaderStageFlags::CLOSEST_HIT_KHR,
        ),
        create_shader_stage_create_info(
            device,
            debug_utils_device,
            &pipeline_data_create_info._pipeline_ray_miss_shader_file,
            &pipeline_data_create_info._pipeline_shader_defines,
            vk::ShaderStageFlags::MISS_KHR,
        ),
    ];
    let descriptor_set_layouts = [descriptor_data._descriptor_set_layout];
    let pipeline_layout = create_pipeline_layout(
        device,
        debug_utils_device,
        pipeline_data_create_info._pipeline_data_create_info_name.as_str(),
        &pipeline_data_create_info._push_constant_data_list,
        &descriptor_set_layouts,
    );
    let pipeline_create_info = [vk::RayTracingPipelineCreateInfoNV {
        stage_count: shader_create_infos.len() as u32,
        p_stages: shader_create_infos.as_ptr(),
        group_count: shader_group_count,
        p_groups: shader_groups.as_ptr(),
        max_recursion_depth: 1,
        layout: pipeline_layout,
        ..Default::default()
    }];

    unsafe {
        let pipeline = ray_tracing
            .create_ray_tracing_pipelines(pipeline_cache, &pipeline_create_info, None)
            .expect("create_ray_tracing_pipelines failed!")[0];
        debug_utils::set_object_debug_info(
            debug_utils_device,
            pipeline_data_create_info._pipeline_data_create_info_name.as_str(),
            vk::ObjectType::PIPELINE,
            pipeline.as_raw(),
        );

        log::info!(
            "    create_ray_tracing_pipeline_data: {} ({:?})",
            pipeline_data_create_info._pipeline_data_create_info_name,
            pipeline
        );
        log::info!(
            "    shader defines: {:?}",
            pipeline_data_create_info._pipeline_shader_defines
        );
        for shader_create_info in shader_create_infos {
            log::info!(
                "    ray generation shader: {:#X} {:?}",
                shader_create_info.module.as_raw(),
                pipeline_data_create_info._pipeline_ray_generation_shader_file
            );
            log::info!(
                "    ray closet-hit shader: {:#X} {:?}",
                shader_create_info.module.as_raw(),
                pipeline_data_create_info._pipeline_ray_closet_hit_shader_file
            );
            log::info!(
                "    ray miss shader: {:#X} {:?}",
                shader_create_info.module.as_raw(),
                pipeline_data_create_info._pipeline_ray_miss_shader_file
            );
        }

        // create shader binding table
        let table_size = (ray_tracing_properties.shader_group_handle_size * shader_group_count) as u64;
        //let table_size = (ray_tracing_properties.shader_group_base_alignment * shader_group_count) as u64;
        let mut table_data: Vec<u8> = vec![0u8; table_size as usize];
        ray_tracing
            .get_ray_tracing_shader_group_handles(pipeline, 0, shader_group_count, &mut table_data)
            .expect("get_ray_tracing_shader_group_handles failed!");

        let shader_binding_table = buffer::create_buffer_data_with_uploads(
            device,
            command_pool,
            command_queue,
            device_memory_properties,
            debug_utils_device,
            pipeline_data_create_info._pipeline_data_create_info_name.as_str(),
            vk::BufferUsageFlags::TRANSFER_SRC,
            &table_data,
        );

        // log::info!(">>> TEST CODE: create_ray_tracing_pipeline_data");
        log::info!("    create_ray_tracing_pipeline_data.");
        log::info!("    CHECK :: do i need present_queue or graphics queue ??");
        PipelineData {
            _pipeline_data_name: pipeline_data_create_info._pipeline_data_create_info_name.clone(),
            _ray_tracing_shader_create_infos: shader_create_infos,
            _pipeline: pipeline,
            _pipeline_layout: pipeline_layout,
            _pipeline_bind_point: pipeline_data_create_info._pipeline_bind_point,
            _pipeline_dynamic_states: pipeline_data_create_info._pipeline_dynamic_states.clone(),
            _descriptor_data: descriptor_data.clone(),
            _shader_binding_table: Some(shader_binding_table),
            _push_constant_data_list: pipeline_data_create_info._push_constant_data_list.clone(),
            ..Default::default()
        }
    }
}

pub fn destroy_pipeline_data(device: &Device, pipeline_data: &mut PipelineData) {
    log::debug!(
        "    destroy_pipeline_data: {}, pipeline: {:?}, pipeline_layout: {:?}",
        pipeline_data._pipeline_data_name,
        pipeline_data._pipeline,
        pipeline_data._pipeline_layout
    );
    unsafe {
        device.destroy_pipeline(pipeline_data._pipeline, None);
        if pipeline_data._dpsm_pipeline != vk::Pipeline::null() {
            device.destroy_pipeline(pipeline_data._dpsm_pipeline, None);
            pipeline_data._dpsm_pipeline = vk::Pipeline::null();
        }
        if let Some(state) = pipeline_data._specialized_pipeline_state.as_mut() {
            for (_, &spec_pipeline) in state._specialized_pipelines.iter() {
                device.destroy_pipeline(spec_pipeline, None);
            }
            state._specialized_pipelines.clear();
        }
        device.destroy_pipeline_layout(pipeline_data._pipeline_layout, None);
    }
    destroy_shader_stage_create_info(device, &pipeline_data._compute_shader_create_info);
    destroy_shader_stage_create_info(device, &pipeline_data._vertex_shader_create_info);
    destroy_shader_stage_create_info(device, &pipeline_data._fragment_shader_create_info);
    destroy_shader_stage_create_info(device, &pipeline_data._dpsm_vertex_shader_create_info);
    destroy_shader_stage_create_info(device, &pipeline_data._dpsm_fragment_shader_create_info);
    for shader_create_info in pipeline_data._ray_tracing_shader_create_infos {
        destroy_shader_stage_create_info(device, &shader_create_info);
    }
    if pipeline_data._shader_binding_table.is_some() {
        buffer::destroy_buffer_data(device, &pipeline_data._shader_binding_table.unwrap());
        pipeline_data._shader_binding_table = None;
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_specialized_pipeline_state_mask_deduplication() {
        let state = SpecializedPipelineState {
            _render_pass: vk::RenderPass::null(),
            _has_depth_stencil_attachment: false,
            _relevant_option_mask: (1u32 << 4) | (1u32 << 11) | (1u32 << 12),
            _create_info: PipelineDataCreateInfo::default(),
            _specialized_pipelines: HashMap::new(),
        };
        // Toggling irrelevant bits (e.g., bit 0 or bit 18) yields the exact same cache key
        let key_a = state.compute_cache_key((1u32 << 4) | (1u32 << 0));
        let key_b = state.compute_cache_key((1u32 << 4) | (1u32 << 18));
        assert_eq!(key_a, key_b);
        assert_eq!(key_a, 1u32 << 4);

        // Toggling a relevant bit produces a distinct cache key
        let key_c = state.compute_cache_key((1u32 << 4) | (1u32 << 11));
        assert_ne!(key_a, key_c);
        assert_eq!(key_c, (1u32 << 4) | (1u32 << 11));
    }
}
