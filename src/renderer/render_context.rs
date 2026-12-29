use std::collections::HashMap;
use strum::IntoEnumIterator;

use ash::ext;
use ash::{Device, vk};
use nalgebra::{Vector3, Vector4};
use rand;

use crate::constants;
use crate::render_pass::common::{
    composite_gbuffer, downsampling, generate_min_z, render_bloom, render_copy, render_final, render_gaussian_blur,
    render_taa, render_volumetric_fog,
};
use crate::render_pass::render_object::render_shadow;
use crate::renderer::push_constants::PushConstant_BloomHighlight;
use crate::renderer::render_target::RenderTargetType;
use crate::renderer::renderer_data::{ColorGradingLut, RenderObjectType};
use crate::renderer::shader_buffer_data::ShadowAOConstants;
use crate::renderer::utility;
use crate::renderer::utility::DescriptorResourceInfoBySemantic;
use crate::resource::resource::EngineResources;
use crate::utilities::math;
use crate::utilities::system::RcRefCell;
use crate::vulkan_context::buffer::ShaderBufferData;
use crate::vulkan_context::descriptor::DescriptorResourceInfo;
use crate::vulkan_context::framebuffer::{self, FramebufferData, RenderTargetInfo};
use crate::vulkan_context::texture::TextureData;
use crate::vulkan_context::vulkan_context::{self, CubeMapArray, Layers, MipLevels, SwapchainArray};

const LIGHT_PROBE_DEPTH_TEXTURE_NAME: &str = "common/flat_black";

#[derive(Clone)]
#[allow(non_camel_case_types)]
pub struct RenderContext_LightProbe<'a> {
    pub _next_refresh_time: f64,
    pub _light_probe_refresh_term: f64,
    pub _light_probe_blend_time: f64,
    pub _light_probe_blend_term: f64,
    pub _light_probe_capture_count: u64,
    pub _force_immediate_blend: bool,
    pub _texture_depth_ref: Option<RcRefCell<TextureData>>,
    pub _render_atmosphere_framebuffer_data_list: CubeMapArray<FramebufferData<'a>>,
    pub _render_atmosphere_descriptor_sets: CubeMapArray<SwapchainArray<vk::DescriptorSet>>,
    pub _composite_atmosphere_framebuffer_data_list_only_sky: CubeMapArray<FramebufferData<'a>>,
    pub _composite_atmosphere_framebuffer_data_list: CubeMapArray<FramebufferData<'a>>,
    pub _composite_atmosphere_descriptor_sets: CubeMapArray<SwapchainArray<vk::DescriptorSet>>,
    pub _only_sky_downsampling_descriptor_sets: CubeMapArray<MipLevels<SwapchainArray<vk::DescriptorSet>>>,
    pub _light_probe_downsampling_descriptor_sets: CubeMapArray<MipLevels<SwapchainArray<vk::DescriptorSet>>>,
    pub _light_probe_blend_from_only_sky_descriptor_sets: MipLevels<SwapchainArray<vk::DescriptorSet>>,
    pub _light_probe_blend_from_forward_descriptor_sets: MipLevels<SwapchainArray<vk::DescriptorSet>>,
    pub _only_sky_copy_descriptor_sets: MipLevels<SwapchainArray<vk::DescriptorSet>>,
    pub _light_probe_forward_copy_descriptor_sets: MipLevels<SwapchainArray<vk::DescriptorSet>>,
    pub _only_sky_convolve_irradiance_descriptor_sets: MipLevels<SwapchainArray<vk::DescriptorSet>>,
    pub _light_probe_forward_convolve_irradiance_descriptor_sets: MipLevels<SwapchainArray<vk::DescriptorSet>>,
    pub _only_sky_prefilter_specular_descriptor_sets: MipLevels<SwapchainArray<vk::DescriptorSet>>,
    pub _light_probe_forward_prefilter_specular_descriptor_sets: MipLevels<SwapchainArray<vk::DescriptorSet>>,
}

impl<'a> Default for RenderContext_LightProbe<'a> {
    fn default() -> Self {
        Self {
            _next_refresh_time: 0.0,
            _light_probe_refresh_term: 2.0,
            _light_probe_blend_time: 0.0,
            _light_probe_blend_term: 1.0,
            _light_probe_capture_count: 0,
            _force_immediate_blend: true,
            _texture_depth_ref: None,
            _render_atmosphere_framebuffer_data_list: Vec::new(),
            _render_atmosphere_descriptor_sets: Vec::new(),
            _composite_atmosphere_framebuffer_data_list_only_sky: Vec::new(),
            _composite_atmosphere_framebuffer_data_list: Vec::new(),
            _composite_atmosphere_descriptor_sets: Vec::new(),
            _only_sky_downsampling_descriptor_sets: Vec::new(),
            _light_probe_downsampling_descriptor_sets: Vec::new(),
            _light_probe_blend_from_only_sky_descriptor_sets: Vec::new(),
            _light_probe_blend_from_forward_descriptor_sets: Vec::new(),
            _only_sky_copy_descriptor_sets: Vec::new(),
            _light_probe_forward_copy_descriptor_sets: Vec::new(),
            _only_sky_convolve_irradiance_descriptor_sets: Vec::new(),
            _light_probe_forward_convolve_irradiance_descriptor_sets: Vec::new(),
            _only_sky_prefilter_specular_descriptor_sets: Vec::new(),
            _light_probe_forward_prefilter_specular_descriptor_sets: Vec::new(),
        }
    }
}

#[derive(Clone)]
#[allow(non_camel_case_types)]
pub struct RenderContext_ClearRenderTargets<'a> {
    pub _color_framebuffer_data_list: HashMap<String, Layers<MipLevels<FramebufferData<'a>>>>,
}

impl<'a> Default for RenderContext_ClearRenderTargets<'a> {
    fn default() -> Self {
        Self {
            _color_framebuffer_data_list: HashMap::new(),
        }
    }
}

#[derive(Clone)]
#[allow(non_camel_case_types)]
pub struct RenderContext_CompositeGBuffer {
    pub _descriptor_sets0: SwapchainArray<vk::DescriptorSet>,
    pub _descriptor_sets1: SwapchainArray<vk::DescriptorSet>,
}

impl Default for RenderContext_CompositeGBuffer {
    fn default() -> RenderContext_CompositeGBuffer {
        RenderContext_CompositeGBuffer {
            _descriptor_sets0: Vec::new(),
            _descriptor_sets1: Vec::new(),
        }
    }
}

#[derive(Clone, Default)]
#[allow(non_camel_case_types)]
pub struct RenderContext_RenderFinal {
    pub _lut_descriptor_sets: HashMap<ColorGradingLut, SwapchainArray<vk::DescriptorSet>>,
}

#[derive(Clone)]
#[allow(non_camel_case_types)]
pub struct RenderContext_SceneColorDownSampling {
    pub _dispatch_group_x: u32,
    pub _dispatch_group_y: u32,
    pub _descriptor_sets: Vec<SwapchainArray<vk::DescriptorSet>>,
}

impl Default for RenderContext_SceneColorDownSampling {
    fn default() -> RenderContext_SceneColorDownSampling {
        RenderContext_SceneColorDownSampling {
            _dispatch_group_x: 1,
            _dispatch_group_y: 1,
            _descriptor_sets: Vec::new(),
        }
    }
}

#[derive(Clone)]
#[allow(non_camel_case_types)]
pub struct RenderContext_Bloom<'a> {
    pub _bloom_downsample_framebuffer_data_list: Vec<FramebufferData<'a>>,
    pub _bloom_downsample_descriptor_sets: Vec<SwapchainArray<vk::DescriptorSet>>,
    pub _bloom_temp_framebuffer_data_list: Vec<FramebufferData<'a>>,
    pub _bloom_temp_descriptor_sets: Vec<SwapchainArray<vk::DescriptorSet>>,
    pub _bloom_blur_framebuffer_data_list: Vec<*const FramebufferData<'a>>,
    pub _bloom_blur_descriptor_sets: Vec<*const SwapchainArray<vk::DescriptorSet>>,
    pub _bloom_push_constants: PushConstant_BloomHighlight,
}

impl<'a> Default for RenderContext_Bloom<'a> {
    fn default() -> Self {
        Self {
            _bloom_downsample_framebuffer_data_list: Vec::new(),
            _bloom_downsample_descriptor_sets: Vec::new(),
            _bloom_temp_framebuffer_data_list: Vec::new(),
            _bloom_temp_descriptor_sets: Vec::new(),
            _bloom_blur_framebuffer_data_list: Vec::new(),
            _bloom_blur_descriptor_sets: Vec::new(),
            _bloom_push_constants: PushConstant_BloomHighlight {
                _bloom_threshold_min: 0.5,
                _bloom_threshold_max: 1000.0,
                _bloom_intensity: 0.25,
                _bloom_scale: 1.0,
            },
        }
    }
}

#[derive(Clone)]
#[allow(non_camel_case_types)]
pub struct RenderContext_ShadowAO {
    pub _ssao_kernel_size: i32,
    pub _ssao_radius: f32,
    pub _ssao_noise_dim: i32,
    pub _shadow_ao_constants: ShadowAOConstants,
}

impl Default for RenderContext_ShadowAO {
    fn default() -> RenderContext_ShadowAO {
        let mut random_normals: [Vector4<f32>; 64] = [Vector4::new(0.0, 0.0, 0.0, 0.0); constants::SSAO_KERNEL_SIZE];
        for i in 0..constants::SSAO_KERNEL_SIZE {
            let scale = rand::random::<f32>();
            let normal = math::safe_normalize(&Vector3::new(
                rand::random::<f32>() * 2.0 - 1.0,
                rand::random::<f32>() * 0.5 + 0.5,
                rand::random::<f32>() * 2.0 - 1.0,
            )) * scale;
            random_normals[i] = Vector4::new(normal.x, normal.y, normal.z, 0.0);
        }

        RenderContext_ShadowAO {
            _ssao_kernel_size: constants::SSAO_KERNEL_SIZE as i32,
            _ssao_radius: constants::SSAO_RADIUS,
            _ssao_noise_dim: constants::get_engine_config()._ssao_noise_dim,
            _shadow_ao_constants: ShadowAOConstants {
                _ssao_kernel_samples: random_normals,
            },
        }
    }
}

#[derive(Clone)]
#[allow(non_camel_case_types)]
pub struct RenderContext_TAA<'a> {
    pub _enable_taa: bool,
    pub _rendertarget_width: u32,
    pub _rendertarget_height: u32,
    pub _taa_resolve_framebuffer_data: FramebufferData<'a>,
    pub _taa_descriptor_sets: SwapchainArray<vk::DescriptorSet>,
}

impl<'a> Default for RenderContext_TAA<'a> {
    fn default() -> Self {
        Self {
            _enable_taa: true,
            _rendertarget_width: 1024,
            _rendertarget_height: 768,
            _taa_resolve_framebuffer_data: FramebufferData::default(),
            _taa_descriptor_sets: SwapchainArray::new(),
        }
    }
}

#[derive(Clone)]
#[allow(non_camel_case_types)]
pub struct RenderContext_HierarchicalMinZ {
    pub _dispatch_group_x: u32,
    pub _dispatch_group_y: u32,
    pub _descriptor_sets: Vec<SwapchainArray<vk::DescriptorSet>>,
}

impl Default for RenderContext_HierarchicalMinZ {
    fn default() -> RenderContext_HierarchicalMinZ {
        RenderContext_HierarchicalMinZ {
            _dispatch_group_x: 1,
            _dispatch_group_y: 1,
            _descriptor_sets: Vec::new(),
        }
    }
}

#[derive(Clone)]
#[allow(non_camel_case_types)]
pub struct RenderContext_TAA_Simple<'a> {
    pub _framebuffer_data0: FramebufferData<'a>,
    pub _framebuffer_data1: FramebufferData<'a>,
    pub _descriptor_sets0: SwapchainArray<vk::DescriptorSet>,
    pub _descriptor_sets1: SwapchainArray<vk::DescriptorSet>,
    pub _current_taa_resolved: RenderTargetType,
    pub _previous_taa_resolved: RenderTargetType,
}

impl<'a> Default for RenderContext_TAA_Simple<'a> {
    fn default() -> Self {
        Self {
            _framebuffer_data0: FramebufferData::default(),
            _framebuffer_data1: FramebufferData::default(),
            _descriptor_sets0: SwapchainArray::new(),
            _descriptor_sets1: SwapchainArray::new(),
            _current_taa_resolved: RenderTargetType::TAAResolve,
            _previous_taa_resolved: RenderTargetType::TAAResolve,
        }
    }
}

impl<'a> RenderContext_Bloom<'a> {
    pub fn initialize(
        &mut self,
        device: &Device,
        debug_utils_device: &ext::debug_utils::Device,
        engine_resources: &EngineResources<'a>,
        render_target_bloom0: &TextureData,
        render_target_bloom_temp0: &TextureData,
    ) {
        let render_bloom_material_instance =
            engine_resources.get_material_instance_data("common/render_bloom").borrow();
        let pipeline_binding_data =
            render_bloom_material_instance.get_pipeline_binding_data("render_bloom/render_bloom_downsampling");
        let layer = 0;
        for mip_level in 0..(render_target_bloom0._image_mip_levels - 1) {
            let (bloom_framebuffer_data, bloom_descriptor_set) = utility::create_framebuffer_and_descriptor_sets(
                device,
                debug_utils_device,
                pipeline_binding_data,
                render_target_bloom0,
                layer,
                mip_level + 1,
                None,
                &[(
                    render_bloom::SEMANTIC_TEXTURE_SRC.to_string(),
                    utility::create_descriptor_image_info_swapchain_array(
                        render_target_bloom0.get_sub_image_info(layer, mip_level),
                    ),
                )],
            );
            self._bloom_downsample_framebuffer_data_list.push(bloom_framebuffer_data);
            self._bloom_downsample_descriptor_sets.push(bloom_descriptor_set);
        }

        let render_gaussian_blur_material_instance =
            engine_resources.get_material_instance_data("common/render_gaussian_blur").borrow();
        let pipeline_binding_data = render_gaussian_blur_material_instance
            .get_pipeline_binding_data("render_gaussian_blur/render_gaussian_blur");
        for mip_level in 0..render_target_bloom0._image_mip_levels {
            let (gaussian_blur_h_framebuffer_data, gaussian_blur_h_descriptor_sets) =
                utility::create_framebuffer_and_descriptor_sets(
                    device,
                    debug_utils_device,
                    pipeline_binding_data,
                    render_target_bloom_temp0,
                    layer,
                    mip_level,
                    None,
                    &[(
                        render_gaussian_blur::SEMANTIC_TEXTURE_SRC.to_string(),
                        utility::create_descriptor_image_info_swapchain_array(
                            render_target_bloom0.get_sub_image_info(layer, mip_level),
                        ),
                    )],
                );
            let (gaussian_blur_v_framebuffer_data, gaussian_blur_v_descriptor_sets) =
                utility::create_framebuffer_and_descriptor_sets(
                    device,
                    debug_utils_device,
                    pipeline_binding_data,
                    render_target_bloom0,
                    layer,
                    mip_level,
                    None,
                    &[(
                        render_gaussian_blur::SEMANTIC_TEXTURE_SRC.to_string(),
                        utility::create_descriptor_image_info_swapchain_array(
                            render_target_bloom_temp0.get_sub_image_info(layer, mip_level),
                        ),
                    )],
                );
            self._bloom_temp_framebuffer_data_list.push(gaussian_blur_h_framebuffer_data);
            self._bloom_temp_framebuffer_data_list.push(gaussian_blur_v_framebuffer_data);
            self._bloom_temp_descriptor_sets.push(gaussian_blur_h_descriptor_sets);
            self._bloom_temp_descriptor_sets.push(gaussian_blur_v_descriptor_sets);
        }

        let render_bloom_framebuffer_data = engine_resources.get_framebuffer_data("render_bloom").as_ptr();
        let render_bloom_highlight_pipeline_binding_data =
            render_bloom_material_instance.get_pipeline_binding_data("render_bloom/render_bloom_highlight");

        self._bloom_blur_framebuffer_data_list.push(render_bloom_framebuffer_data);
        for framebuffer_data in self._bloom_downsample_framebuffer_data_list.iter() {
            self._bloom_blur_framebuffer_data_list.push(framebuffer_data);
        }
        self._bloom_blur_descriptor_sets.push(&render_bloom_highlight_pipeline_binding_data._descriptor_sets);
        for descriptor_set in self._bloom_downsample_descriptor_sets.iter() {
            self._bloom_blur_descriptor_sets.push(descriptor_set);
        }
    }

    pub fn destroy(&mut self, device: &Device) {
        for framebuffer_data in self._bloom_downsample_framebuffer_data_list.iter() {
            framebuffer::destroy_framebuffer_data(device, &framebuffer_data);
        }
        for framebuffer_data in self._bloom_temp_framebuffer_data_list.iter() {
            framebuffer::destroy_framebuffer_data(device, &framebuffer_data);
        }
        self._bloom_downsample_framebuffer_data_list.clear();
        self._bloom_downsample_descriptor_sets.clear();
        self._bloom_temp_framebuffer_data_list.clear();
        self._bloom_temp_descriptor_sets.clear();
        self._bloom_blur_framebuffer_data_list.clear();
        self._bloom_blur_descriptor_sets.clear();
    }
}

impl<'a> RenderContext_TAA<'a> {
    pub fn initialize(
        &mut self,
        device: &Device,
        debug_utils_device: &ext::debug_utils::Device,
        engine_resources: &EngineResources<'a>,
        taa_render_target: &TextureData,
        taa_resolve_texture: &TextureData,
    ) {
        let render_copy_material_instance = engine_resources.get_material_instance_data("common/render_copy").borrow();
        let pipeline_binding_data = render_copy_material_instance.get_pipeline_binding_data("render_copy/render_copy");
        let layer: u32 = 0;
        let mip_level: u32 = 0;
        let (framebuffer_data, descriptor_sets) = utility::create_framebuffer_and_descriptor_sets(
            device,
            debug_utils_device,
            pipeline_binding_data,
            taa_resolve_texture,
            layer,
            mip_level,
            None,
            &[(
                render_copy::SEMANTIC_TEXTURE_SRC.to_string(),
                utility::create_descriptor_image_info_swapchain_array(
                    taa_render_target.get_sub_image_info(layer, mip_level),
                ),
            )],
        );
        self._taa_resolve_framebuffer_data = framebuffer_data;
        self._taa_descriptor_sets = descriptor_sets;
        self._rendertarget_width = taa_render_target._image_width;
        self._rendertarget_height = taa_render_target._image_height;
    }

    pub fn destroy(&mut self, device: &Device) {
        framebuffer::destroy_framebuffer_data(device, &self._taa_resolve_framebuffer_data);
        self._taa_resolve_framebuffer_data = FramebufferData::default();
        self._taa_descriptor_sets.clear();
    }
}

impl<'a> RenderContext_ShadowAO {
    pub fn initialize(&mut self) {}

    pub fn update(&mut self) {}

    pub fn destroy(&mut self, _device: &Device) {}
}

impl RenderContext_HierarchicalMinZ {
    pub fn initialize<'a>(
        &mut self,
        device: &Device,
        debug_utils_device: &ext::debug_utils::Device,
        engine_resources: &EngineResources<'a>,
        render_target_hierarchical_min_z: &TextureData,
    ) {
        let generate_min_z_material_instance =
            engine_resources.get_material_instance_data("common/generate_min_z").borrow();
        let pipeline_binding_data =
            generate_min_z_material_instance.get_pipeline_binding_data("generate_min_z/generate_min_z");
        let layer: u32 = 0;
        let downsampling_count: u32 = render_target_hierarchical_min_z._image_mip_levels - 1;
        for mip_level in 0..downsampling_count {
            let descriptor_sets = utility::create_descriptor_sets_by_semantic(
                device,
                debug_utils_device,
                pipeline_binding_data,
                &[
                    (
                        generate_min_z::SEMANTIC_IMAGE_INPUT.to_string(),
                        utility::create_descriptor_image_info_swapchain_array(
                            render_target_hierarchical_min_z.get_sub_image_info(layer, mip_level),
                        ),
                    ),
                    (
                        generate_min_z::SEMANTIC_IMAGE_OUTPUT.to_string(),
                        utility::create_descriptor_image_info_swapchain_array(
                            render_target_hierarchical_min_z.get_sub_image_info(layer, mip_level + 1),
                        ),
                    ),
                ],
            );
            self._descriptor_sets.push(descriptor_sets);
        }
        self._dispatch_group_x = render_target_hierarchical_min_z._image_width;
        self._dispatch_group_y = render_target_hierarchical_min_z._image_height;
    }

    pub fn destroy(&mut self, _device: &Device) {
        for descriptor_sets in self._descriptor_sets.iter_mut() {
            descriptor_sets.clear();
        }
        self._descriptor_sets.clear();
    }
}

impl RenderContext_SceneColorDownSampling {
    pub fn initialize<'a>(
        &mut self,
        device: &Device,
        debug_utils_device: &ext::debug_utils::Device,
        engine_resources: &EngineResources<'a>,
        texture_scene_color: &TextureData,
    ) {
        let downsampling_material_instance =
            engine_resources.get_material_instance_data("common/downsampling").borrow();
        let pipeline_binding_data = downsampling_material_instance.get_default_pipeline_binding_data();
        let layer: u32 = 0;
        let downsampling_count: u32 = texture_scene_color._image_mip_levels - 1;
        for mip_level in 0..downsampling_count {
            let descriptor_sets = utility::create_descriptor_sets_by_semantic(
                device,
                debug_utils_device,
                pipeline_binding_data,
                &[
                    (
                        downsampling::SEMANTIC_IMAGE_INPUT.to_string(),
                        utility::create_descriptor_image_info_swapchain_array(
                            texture_scene_color.get_sub_image_info(layer, mip_level),
                        ),
                    ),
                    (
                        downsampling::SEMANTIC_IMAGE_OUTPUT.to_string(),
                        utility::create_descriptor_image_info_swapchain_array(
                            texture_scene_color.get_sub_image_info(layer, mip_level + 1),
                        ),
                    ),
                ],
            );
            self._descriptor_sets.push(descriptor_sets);
        }
        self._dispatch_group_x = texture_scene_color._image_width;
        self._dispatch_group_y = texture_scene_color._image_height;
    }

    pub fn destroy(&mut self, _device: &Device) {
        self._descriptor_sets.clear();
    }
}

impl<'a> RenderContext_TAA_Simple<'a> {
    pub fn initialize(
        &mut self,
        device: &Device,
        debug_utils_device: &ext::debug_utils::Device,
        engine_resources: &EngineResources<'a>,
        texture_ssr: &TextureData,
        texture_taa_resolved: &TextureData,
        texture_taa_resolved_prev: &TextureData,
        current_taa_resolved: RenderTargetType,
        previous_taa_resolved: RenderTargetType,
    ) {
        self.initialize_with_pipeline(
            device,
            debug_utils_device,
            engine_resources,
            "common/render_taa",
            None,
            texture_ssr,
            texture_taa_resolved,
            texture_taa_resolved_prev,
            current_taa_resolved,
            previous_taa_resolved,
        );
    }

    pub fn initialize_with_pipeline(
        &mut self,
        device: &Device,
        debug_utils_device: &ext::debug_utils::Device,
        engine_resources: &EngineResources<'a>,
        material_instance_name: &str,
        pipeline_name: Option<&str>,
        texture_input: &TextureData,
        texture_taa_resolved: &TextureData,
        texture_taa_resolved_prev: &TextureData,
        current_taa_resolved: RenderTargetType,
        previous_taa_resolved: RenderTargetType,
    ) {
        let material_instance = engine_resources.get_material_instance_data(material_instance_name).borrow();
        let pipeline_binding_data = match pipeline_name {
            Some(name) => material_instance.get_pipeline_binding_data(name),
            None => material_instance.get_default_pipeline_binding_data(),
        };
        let layer: u32 = 0;
        let mip_level: u32 = 0;
        let (framebuffer_data0, descriptor_sets0) = utility::create_framebuffer_and_descriptor_sets(
            device,
            debug_utils_device,
            pipeline_binding_data,
            texture_taa_resolved,
            layer,
            mip_level,
            None,
            &[
                (
                    render_taa::SEMANTIC_TEXTURE_INPUT.to_string(),
                    utility::create_descriptor_image_info_swapchain_array(
                        texture_input.get_sub_image_info(layer, mip_level),
                    ),
                ),
                (
                    render_taa::SEMANTIC_TEXTURE_RESOLVE_PREV.to_string(),
                    utility::create_descriptor_image_info_swapchain_array(
                        texture_taa_resolved_prev.get_sub_image_info(layer, mip_level),
                    ),
                ),
            ],
        );
        let (framebuffer_data1, descriptor_sets1) = utility::create_framebuffer_and_descriptor_sets(
            device,
            debug_utils_device,
            pipeline_binding_data,
            texture_taa_resolved_prev,
            layer,
            mip_level,
            None,
            &[
                (
                    render_taa::SEMANTIC_TEXTURE_INPUT.to_string(),
                    utility::create_descriptor_image_info_swapchain_array(
                        texture_input.get_sub_image_info(layer, mip_level),
                    ),
                ),
                (
                    render_taa::SEMANTIC_TEXTURE_RESOLVE_PREV.to_string(),
                    utility::create_descriptor_image_info_swapchain_array(
                        texture_taa_resolved.get_sub_image_info(layer, mip_level),
                    ),
                ),
            ],
        );
        self._framebuffer_data0 = framebuffer_data0;
        self._framebuffer_data1 = framebuffer_data1;
        self._descriptor_sets0 = descriptor_sets0;
        self._descriptor_sets1 = descriptor_sets1;
        self._current_taa_resolved = current_taa_resolved;
        self._previous_taa_resolved = previous_taa_resolved;
    }

    pub fn update(&mut self) {
        let temp = self._current_taa_resolved;
        self._current_taa_resolved = self._previous_taa_resolved;
        self._previous_taa_resolved = temp;
    }

    pub fn destroy(&mut self, device: &Device) {
        framebuffer::destroy_framebuffer_data(device, &self._framebuffer_data0);
        framebuffer::destroy_framebuffer_data(device, &self._framebuffer_data1);
        self._framebuffer_data0 = FramebufferData::default();
        self._framebuffer_data1 = FramebufferData::default();
        self._descriptor_sets0.clear();
        self._descriptor_sets1.clear();
    }
}

impl RenderContext_CompositeGBuffer {
    pub fn initialize<'a>(
        &mut self,
        device: &Device,
        debug_utils_device: &ext::debug_utils::Device,
        engine_resources: &EngineResources<'a>,
        texture_ssr_resolved: &TextureData,
        texture_ssr_resolved_prev: &TextureData,
        texture_ssgi_resolved: &TextureData,
        texture_ssgi_resolved_prev: &TextureData,
    ) {
        let render_copy_material_instance =
            engine_resources.get_material_instance_data("common/composite_gbuffer").borrow();
        let pipeline_binding_data = render_copy_material_instance.get_default_pipeline_binding_data();
        // ssr & ssgi ping-pong descriptors
        self._descriptor_sets0 = utility::create_descriptor_sets_by_semantic(
            device,
            debug_utils_device,
            pipeline_binding_data,
            &[
                (
                    composite_gbuffer::SEMANTIC_TEXTURE_SCENE_REFLECT.to_string(),
                    utility::create_descriptor_image_info_swapchain_array(
                        texture_ssr_resolved.get_default_image_info(),
                    ),
                ),
                (
                    composite_gbuffer::SEMANTIC_TEXTURE_SCENE_GI.to_string(),
                    utility::create_descriptor_image_info_swapchain_array(
                        texture_ssgi_resolved.get_default_image_info(),
                    ),
                ),
            ],
        );
        self._descriptor_sets1 = utility::create_descriptor_sets_by_semantic(
            device,
            debug_utils_device,
            pipeline_binding_data,
            &[
                (
                    composite_gbuffer::SEMANTIC_TEXTURE_SCENE_REFLECT.to_string(),
                    utility::create_descriptor_image_info_swapchain_array(
                        texture_ssr_resolved_prev.get_default_image_info(),
                    ),
                ),
                (
                    composite_gbuffer::SEMANTIC_TEXTURE_SCENE_GI.to_string(),
                    utility::create_descriptor_image_info_swapchain_array(
                        texture_ssgi_resolved_prev.get_default_image_info(),
                    ),
                ),
            ],
        );
    }

    pub fn destroy(&mut self, _device: &Device) {
        self._descriptor_sets0.clear();
        self._descriptor_sets1.clear();
    }
}

impl RenderContext_RenderFinal {
    pub fn initialize<'a>(
        &mut self,
        device: &Device,
        debug_utils_device: &ext::debug_utils::Device,
        engine_resources: &EngineResources<'a>,
    ) {
        self._lut_descriptor_sets.clear();
        // Preload LUT textures before borrowing `common/render_final` so async-to-sync
        // `notify_texture_loaded` callbacks never collide with the material borrow.
        for lut in ColorGradingLut::iter() {
            let _ = engine_resources.get_texture_data(lut.texture_name());
        }
        let render_final_material_instance =
            engine_resources.get_material_instance_data("common/render_final").borrow();
        let pipeline_binding_data = render_final_material_instance.get_default_pipeline_binding_data();
        for lut in ColorGradingLut::iter() {
            let lut_texture = engine_resources.get_texture_data(lut.texture_name()).borrow();
            let descriptor_sets = utility::create_descriptor_sets_by_semantic(
                device,
                debug_utils_device,
                pipeline_binding_data,
                &[(
                    render_final::SEMANTIC_TEXTURE_COLOR_GRADING_LUT.to_string(),
                    utility::create_descriptor_image_info_swapchain_array(lut_texture.get_default_image_info()),
                )],
            );
            self._lut_descriptor_sets.insert(lut, descriptor_sets);
        }
    }

    pub fn get_descriptor_sets(&self, lut: ColorGradingLut) -> Option<&SwapchainArray<vk::DescriptorSet>> {
        self._lut_descriptor_sets.get(&lut)
    }

    pub fn destroy(&mut self, _device: &Device) {
        self._lut_descriptor_sets.clear();
    }
}

impl<'a> RenderContext_ClearRenderTargets<'a> {
    pub fn initialize(
        &mut self,
        device: &Device,
        debug_utils_device: &ext::debug_utils::Device,
        engine_resources: &EngineResources<'a>,
        render_target_infos: &[(&TextureData, vk::ClearValue)],
    ) {
        let material_instance = engine_resources.get_material_instance_data("common/clear_render_target").borrow();
        for (render_target, clear_value) in render_target_infos.iter() {
            let is_depth_format = constants::DEPTH_FORMATS.contains(&render_target._image_format);
            let render_pass_pipeline_name = format!("clear_{:?}/clear", render_target._image_format);
            let pipeline_binding_data = material_instance.get_pipeline_binding_data(&render_pass_pipeline_name);
            let mut framebuffers: Layers<MipLevels<FramebufferData>> = Vec::new();
            for layer in 0..render_target._image_layers {
                framebuffers.push(Vec::new());
                for mip_level in 0..render_target._image_mip_levels {
                    let mut color_attachments = Vec::new();
                    let mut depth_attachments = Vec::new();
                    let attachment = RenderTargetInfo {
                        _texture_data: &render_target,
                        _target_layer: layer,
                        _target_mip_level: mip_level,
                        _clear_value: Some(*clear_value),
                    };

                    if is_depth_format {
                        depth_attachments.push(attachment);
                    } else {
                        color_attachments.push(attachment);
                    }

                    framebuffers.last_mut().unwrap().push(utility::create_framebuffers(
                        device,
                        debug_utils_device,
                        &pipeline_binding_data.get_render_pass_data().borrow(),
                        &render_target._texture_data_name,
                        &color_attachments,
                        &depth_attachments,
                        &[],
                    ));
                }
            }
            self._color_framebuffer_data_list.insert(render_target._texture_data_name.clone(), framebuffers);
        }
    }

    pub fn destroy(&mut self, device: &Device) {
        let func_clear_framebuffers = |framebuffer_map: &mut HashMap<String, Layers<MipLevels<FramebufferData>>>| {
            for (_, framebuffer_data_list) in framebuffer_map.iter_mut() {
                for layer in 0..framebuffer_data_list.len() {
                    for mip_level in 0..framebuffer_data_list[layer].len() {
                        framebuffer::destroy_framebuffer_data(device, &framebuffer_data_list[layer][mip_level]);
                    }
                    framebuffer_data_list[layer].clear();
                }
                framebuffer_data_list.clear();
            }
            framebuffer_map.clear();
        };
        func_clear_framebuffers(&mut self._color_framebuffer_data_list);
    }
}

impl<'a> RenderContext_LightProbe<'a> {
    pub const PREFILTER_SPECULAR_MIP_START: u32 = 1;
    pub const PREFILTER_SPECULAR_MIP_END: u32 = 6;
    pub const IRRADIANCE_SRC_MIP: u32 = 4;
    pub const IRRADIANCE_DST_MIP_START: u32 = 6;

    pub fn reset_light_probe_data(&mut self) {
        self._next_refresh_time = 0.0;
        self._light_probe_blend_time = 0.0;
        self._force_immediate_blend = true;
    }

    pub fn initialize(
        &mut self,
        device: &Device,
        debug_utils_device: &ext::debug_utils::Device,
        engine_resources: &EngineResources<'a>,
        light_probe_color: &TextureData,
        light_probe_color_only_sky: &TextureData,
        light_probe_color_only_sky_prev: &TextureData,
        light_probe_color_forward: &TextureData,
        light_probe_color_forward_prev: &TextureData,
        light_probe_atmosphere_color: &TextureData,
        light_probe_atmosphere_inscatter: &TextureData,
        light_probe_view_constants: &[&ShaderBufferData],
    ) {
        let texture_depth_rc = engine_resources.get_texture_data(LIGHT_PROBE_DEPTH_TEXTURE_NAME).clone();
        let material_instance =
            engine_resources.get_material_instance_data("precomputed_atmosphere/precomputed_atmosphere").borrow();
        let texture_depth =
            DescriptorResourceInfo::DescriptorImageInfo(texture_depth_rc.borrow().get_default_image_info().clone());
        self._texture_depth_ref = Some(texture_depth_rc);
        let render_atmosphere_pipeline_binding_data =
            material_instance.get_pipeline_binding_data("render_atmosphere/default");
        let composite_atmosphere_pipeline_binding_data =
            material_instance.get_pipeline_binding_data("composite_atmosphere/default");
        let downsampling_material_instance =
            engine_resources.get_material_instance_data("common/downsampling").borrow();
        let downsampling_pipeline_binding_data = downsampling_material_instance.get_default_pipeline_binding_data();
        let copy_cube_map_material_instance =
            engine_resources.get_material_instance_data("common/copy_cube_map").borrow();
        let copy_cube_map_pipeline_binding_data =
            copy_cube_map_material_instance.get_pipeline_binding_data("copy_cube_map/copy");
        let blend_cube_map_pipeline_binding_data =
            copy_cube_map_material_instance.get_pipeline_binding_data("copy_cube_map/blend");
        let convolve_irradiance_pipeline_binding_data =
            copy_cube_map_material_instance.get_pipeline_binding_data("copy_cube_map/convolve_irradiance");
        let prefilter_specular_pipeline_binding_data =
            copy_cube_map_material_instance.get_pipeline_binding_data("copy_cube_map/prefilter_specular");

        self._next_refresh_time = 0.0;
        self._light_probe_blend_time = 0.0;
        self._light_probe_capture_count = 0;
        self._force_immediate_blend = true;

        for i in 0..constants::CUBE_LAYER_COUNT {
            // render_atmosphere
            self._render_atmosphere_framebuffer_data_list.push(utility::create_framebuffers(
                device,
                debug_utils_device,
                &render_atmosphere_pipeline_binding_data.get_render_pass_data().borrow(),
                "render_targets_light_probe",
                &[
                    RenderTargetInfo {
                        _texture_data: &light_probe_atmosphere_color,
                        _target_layer: i as u32,
                        _target_mip_level: 0,
                        _clear_value: Some(vulkan_context::get_color_clear_value(0.0, 0.0, 0.0, 0.0)),
                    },
                    RenderTargetInfo {
                        _texture_data: &light_probe_atmosphere_inscatter,
                        _target_layer: i as u32,
                        _target_mip_level: 0,
                        _clear_value: Some(vulkan_context::get_color_clear_value(0.0, 0.0, 0.0, 0.0)),
                    },
                ],
                &[],
                &[],
            ));
            self._render_atmosphere_descriptor_sets.push(utility::create_descriptor_sets_by_semantic(
                device,
                debug_utils_device,
                render_atmosphere_pipeline_binding_data,
                &[
                    (
                        String::from("VIEW_CONSTANTS"),
                        light_probe_view_constants[i]._descriptor_buffer_infos.clone(),
                    ),
                    (
                        String::from("TEXTURE_DEPTH"),
                        utility::create_swapchain_array(texture_depth.clone()),
                    ),
                ],
            ));

            // composite atmosphere
            self._composite_atmosphere_framebuffer_data_list_only_sky.push(utility::create_framebuffers(
                device,
                debug_utils_device,
                &composite_atmosphere_pipeline_binding_data.get_render_pass_data().borrow(),
                "composite_atmosphere_light_probe",
                &[RenderTargetInfo {
                    _texture_data: &light_probe_color_only_sky,
                    _target_layer: i as u32,
                    _target_mip_level: 0,
                    _clear_value: Some(vulkan_context::get_color_clear_value(0.0, 0.0, 0.0, 0.0)),
                }],
                &[],
                &[],
            ));
            self._composite_atmosphere_framebuffer_data_list.push(utility::create_framebuffers(
                device,
                debug_utils_device,
                &composite_atmosphere_pipeline_binding_data.get_render_pass_data().borrow(),
                "composite_atmosphere_light_probe",
                &[RenderTargetInfo {
                    _texture_data: &light_probe_color_forward,
                    _target_layer: i as u32,
                    _target_mip_level: 0,
                    _clear_value: Some(vulkan_context::get_color_clear_value(0.0, 0.0, 0.0, 0.0)),
                }],
                &[],
                &[],
            ));
            let light_probe_atmosphere_color_image_info = DescriptorResourceInfo::DescriptorImageInfo(
                light_probe_atmosphere_color.get_sub_image_info(i as u32, 0).clone(),
            );
            let light_probe_atmosphere_inscatter_image_info = DescriptorResourceInfo::DescriptorImageInfo(
                light_probe_atmosphere_inscatter.get_sub_image_info(i as u32, 0).clone(),
            );
            self._composite_atmosphere_descriptor_sets.push(utility::create_descriptor_sets_by_semantic(
                device,
                debug_utils_device,
                composite_atmosphere_pipeline_binding_data,
                &[
                    (
                        String::from("VIEW_CONSTANTS"),
                        light_probe_view_constants[i]._descriptor_buffer_infos.clone(),
                    ),
                    (
                        String::from("TEXTURE_DEPTH"),
                        utility::create_swapchain_array(texture_depth.clone()),
                    ),
                    (
                        String::from("TEXTURE_ATMOSPHERE"),
                        utility::create_swapchain_array(light_probe_atmosphere_color_image_info.clone()),
                    ),
                    (
                        String::from("TEXTURE_INSCATTER"),
                        utility::create_swapchain_array(light_probe_atmosphere_inscatter_image_info.clone()),
                    ),
                ],
            ));

            // downsampling only sky texture
            self._only_sky_downsampling_descriptor_sets.push(Vec::new());
            let downsampling_count: u32 = light_probe_color_only_sky._image_mip_levels - 1;
            for mip_level in 0..downsampling_count {
                let descriptor_sets = utility::create_descriptor_sets_by_semantic(
                    device,
                    debug_utils_device,
                    downsampling_pipeline_binding_data,
                    &[
                        (
                            downsampling::SEMANTIC_IMAGE_INPUT.to_string(),
                            utility::create_descriptor_image_info_swapchain_array(
                                light_probe_color_only_sky.get_sub_image_info(i as u32, mip_level),
                            ),
                        ),
                        (
                            downsampling::SEMANTIC_IMAGE_OUTPUT.to_string(),
                            utility::create_descriptor_image_info_swapchain_array(
                                light_probe_color_only_sky.get_sub_image_info(i as u32, mip_level + 1),
                            ),
                        ),
                    ],
                );
                self._only_sky_downsampling_descriptor_sets.last_mut().unwrap().push(descriptor_sets);
            }

            // downsampling light probe forward
            self._light_probe_downsampling_descriptor_sets.push(Vec::new());
            let downsampling_count: u32 = light_probe_color_forward._image_mip_levels - 1;
            for mip_level in 0..downsampling_count {
                let descriptor_sets = utility::create_descriptor_sets_by_semantic(
                    device,
                    debug_utils_device,
                    downsampling_pipeline_binding_data,
                    &[
                        (
                            downsampling::SEMANTIC_IMAGE_INPUT.to_string(),
                            utility::create_descriptor_image_info_swapchain_array(
                                light_probe_color_forward.get_sub_image_info(i as u32, mip_level),
                            ),
                        ),
                        (
                            downsampling::SEMANTIC_IMAGE_OUTPUT.to_string(),
                            utility::create_descriptor_image_info_swapchain_array(
                                light_probe_color_forward.get_sub_image_info(i as u32, mip_level + 1),
                            ),
                        ),
                    ],
                );
                self._light_probe_downsampling_descriptor_sets.last_mut().unwrap().push(descriptor_sets);
            }
        }

        // copy cube map, blend cube map (once across all 6 faces per mip level)
        let image_mip_levels: u32 = light_probe_color_forward._image_mip_levels;
        for mip_level in 0..image_mip_levels {
            let mut only_sky_copy_descriptor_resource_infos: SwapchainArray<DescriptorResourceInfoBySemantic<'a>> =
                SwapchainArray::new();
            let mut light_probe_forward_copy_descriptor_resource_infos: SwapchainArray<
                DescriptorResourceInfoBySemantic<'a>,
            > = SwapchainArray::new();
            let mut light_probe_blend_from_only_sky_descriptor_resource_infos: SwapchainArray<
                DescriptorResourceInfoBySemantic<'a>,
            > = SwapchainArray::new();
            let mut light_probe_blend_from_forward_descriptor_resource_infos: SwapchainArray<
                DescriptorResourceInfoBySemantic<'a>,
            > = SwapchainArray::new();
            for layer in 0..6 {
                only_sky_copy_descriptor_resource_infos.push((
                    format!("IMAGE_INPUT_{}", layer),
                    utility::create_descriptor_image_info_swapchain_array(
                        light_probe_color_only_sky.get_sub_image_info(layer, mip_level),
                    ),
                ));
                light_probe_forward_copy_descriptor_resource_infos.push((
                    format!("IMAGE_INPUT_{}", layer),
                    utility::create_descriptor_image_info_swapchain_array(
                        light_probe_color_forward.get_sub_image_info(layer, mip_level),
                    ),
                ));
                light_probe_blend_from_only_sky_descriptor_resource_infos.push((
                    format!("IMAGE_INPUT_0_{}", layer),
                    utility::create_descriptor_image_info_swapchain_array(
                        light_probe_color_only_sky_prev.get_sub_image_info(layer, mip_level),
                    ),
                ));
                light_probe_blend_from_forward_descriptor_resource_infos.push((
                    format!("IMAGE_INPUT_0_{}", layer),
                    utility::create_descriptor_image_info_swapchain_array(
                        light_probe_color_forward_prev.get_sub_image_info(layer, mip_level),
                    ),
                ));
            }
            for layer in 0..6 {
                only_sky_copy_descriptor_resource_infos.push((
                    format!("IMAGE_OUTPUT_{}", layer),
                    utility::create_descriptor_image_info_swapchain_array(
                        light_probe_color_only_sky_prev.get_sub_image_info(layer, mip_level),
                    ),
                ));
                light_probe_forward_copy_descriptor_resource_infos.push((
                    format!("IMAGE_OUTPUT_{}", layer),
                    utility::create_descriptor_image_info_swapchain_array(
                        light_probe_color_forward_prev.get_sub_image_info(layer, mip_level),
                    ),
                ));
                light_probe_blend_from_only_sky_descriptor_resource_infos.push((
                    format!("IMAGE_INPUT_1_{}", layer),
                    utility::create_descriptor_image_info_swapchain_array(
                        light_probe_color_only_sky.get_sub_image_info(layer, mip_level),
                    ),
                ));
                light_probe_blend_from_forward_descriptor_resource_infos.push((
                    format!("IMAGE_INPUT_1_{}", layer),
                    utility::create_descriptor_image_info_swapchain_array(
                        light_probe_color_forward.get_sub_image_info(layer, mip_level),
                    ),
                ));
            }
            for layer in 0..6 {
                light_probe_blend_from_only_sky_descriptor_resource_infos.push((
                    format!("IMAGE_OUTPUT_{}", layer),
                    utility::create_descriptor_image_info_swapchain_array(
                        light_probe_color.get_sub_image_info(layer, mip_level),
                    ),
                ));
                light_probe_blend_from_forward_descriptor_resource_infos.push((
                    format!("IMAGE_OUTPUT_{}", layer),
                    utility::create_descriptor_image_info_swapchain_array(
                        light_probe_color.get_sub_image_info(layer, mip_level),
                    ),
                ));
            }

            // copy cube map
            self._only_sky_copy_descriptor_sets.push(utility::create_descriptor_sets_by_semantic(
                device,
                debug_utils_device,
                copy_cube_map_pipeline_binding_data,
                &only_sky_copy_descriptor_resource_infos,
            ));
            self._light_probe_forward_copy_descriptor_sets.push(utility::create_descriptor_sets_by_semantic(
                device,
                debug_utils_device,
                copy_cube_map_pipeline_binding_data,
                &light_probe_forward_copy_descriptor_resource_infos,
            ));

            // blend cube map
            self._light_probe_blend_from_only_sky_descriptor_sets.push(utility::create_descriptor_sets_by_semantic(
                device,
                debug_utils_device,
                blend_cube_map_pipeline_binding_data,
                &light_probe_blend_from_only_sky_descriptor_resource_infos,
            ));
            self._light_probe_blend_from_forward_descriptor_sets.push(utility::create_descriptor_sets_by_semantic(
                device,
                debug_utils_device,
                blend_cube_map_pipeline_binding_data,
                &light_probe_blend_from_forward_descriptor_resource_infos,
            ));
        }

        // convolve diffuse irradiance from IRRADIANCE_SRC_MIP into IRRADIANCE_DST_MIP_START..image_mip_levels
        let src_mip = Self::IRRADIANCE_SRC_MIP.min(image_mip_levels.saturating_sub(1));
        for dst_mip in Self::IRRADIANCE_DST_MIP_START..image_mip_levels {
            let mut only_sky_convolve_infos: SwapchainArray<DescriptorResourceInfoBySemantic<'a>> =
                SwapchainArray::new();
            let mut forward_convolve_infos: SwapchainArray<DescriptorResourceInfoBySemantic<'a>> =
                SwapchainArray::new();
            for layer in 0..6 {
                only_sky_convolve_infos.push((
                    format!("IMAGE_INPUT_{}", layer),
                    utility::create_descriptor_image_info_swapchain_array(
                        light_probe_color_only_sky.get_sub_image_info(layer, src_mip),
                    ),
                ));
                forward_convolve_infos.push((
                    format!("IMAGE_INPUT_{}", layer),
                    utility::create_descriptor_image_info_swapchain_array(
                        light_probe_color_forward.get_sub_image_info(layer, src_mip),
                    ),
                ));
            }
            for layer in 0..6 {
                only_sky_convolve_infos.push((
                    format!("IMAGE_OUTPUT_{}", layer),
                    utility::create_descriptor_image_info_swapchain_array(
                        light_probe_color_only_sky.get_sub_image_info(layer, dst_mip),
                    ),
                ));
                forward_convolve_infos.push((
                    format!("IMAGE_OUTPUT_{}", layer),
                    utility::create_descriptor_image_info_swapchain_array(
                        light_probe_color_forward.get_sub_image_info(layer, dst_mip),
                    ),
                ));
            }
            self._only_sky_convolve_irradiance_descriptor_sets.push(utility::create_descriptor_sets_by_semantic(
                device,
                debug_utils_device,
                convolve_irradiance_pipeline_binding_data,
                &only_sky_convolve_infos,
            ));
            self._light_probe_forward_convolve_irradiance_descriptor_sets.push(
                utility::create_descriptor_sets_by_semantic(
                    device,
                    debug_utils_device,
                    convolve_irradiance_pipeline_binding_data,
                    &forward_convolve_infos,
                ),
            );
        }

        // prefilter GGX specular mips from mip 0 into PREFILTER_SPECULAR_MIP_START..PREFILTER_SPECULAR_MIP_END
        let spec_mip_end = Self::PREFILTER_SPECULAR_MIP_END.min(image_mip_levels);
        for dst_mip in Self::PREFILTER_SPECULAR_MIP_START..spec_mip_end {
            let mut only_sky_prefilter_infos: SwapchainArray<DescriptorResourceInfoBySemantic<'a>> =
                SwapchainArray::new();
            let mut forward_prefilter_infos: SwapchainArray<DescriptorResourceInfoBySemantic<'a>> =
                SwapchainArray::new();
            for layer in 0..6 {
                only_sky_prefilter_infos.push((
                    format!("IMAGE_INPUT_{}", layer),
                    utility::create_descriptor_image_info_swapchain_array(
                        light_probe_color_only_sky.get_sub_image_info(layer, 0),
                    ),
                ));
                forward_prefilter_infos.push((
                    format!("IMAGE_INPUT_{}", layer),
                    utility::create_descriptor_image_info_swapchain_array(
                        light_probe_color_forward.get_sub_image_info(layer, 0),
                    ),
                ));
            }
            for layer in 0..6 {
                only_sky_prefilter_infos.push((
                    format!("IMAGE_OUTPUT_{}", layer),
                    utility::create_descriptor_image_info_swapchain_array(
                        light_probe_color_only_sky.get_sub_image_info(layer, dst_mip),
                    ),
                ));
                forward_prefilter_infos.push((
                    format!("IMAGE_OUTPUT_{}", layer),
                    utility::create_descriptor_image_info_swapchain_array(
                        light_probe_color_forward.get_sub_image_info(layer, dst_mip),
                    ),
                ));
            }
            self._only_sky_prefilter_specular_descriptor_sets.push(utility::create_descriptor_sets_by_semantic(
                device,
                debug_utils_device,
                prefilter_specular_pipeline_binding_data,
                &only_sky_prefilter_infos,
            ));
            self._light_probe_forward_prefilter_specular_descriptor_sets.push(
                utility::create_descriptor_sets_by_semantic(
                    device,
                    debug_utils_device,
                    prefilter_specular_pipeline_binding_data,
                    &forward_prefilter_infos,
                ),
            );
        }
    }

    pub fn destroy(&mut self, device: &Device) {
        for framebuffer_data in self._render_atmosphere_framebuffer_data_list.iter() {
            framebuffer::destroy_framebuffer_data(device, &framebuffer_data);
        }

        for framebuffer_data in self._composite_atmosphere_framebuffer_data_list_only_sky.iter() {
            framebuffer::destroy_framebuffer_data(device, &framebuffer_data);
        }

        for framebuffer_data in self._composite_atmosphere_framebuffer_data_list.iter() {
            framebuffer::destroy_framebuffer_data(device, &framebuffer_data);
        }

        self._texture_depth_ref = None;
        self._render_atmosphere_framebuffer_data_list.clear();
        self._composite_atmosphere_framebuffer_data_list_only_sky.clear();
        self._composite_atmosphere_framebuffer_data_list.clear();
        self._render_atmosphere_descriptor_sets.clear();
        self._composite_atmosphere_descriptor_sets.clear();
        self._only_sky_downsampling_descriptor_sets.clear();
        self._light_probe_downsampling_descriptor_sets.clear();
        self._light_probe_blend_from_only_sky_descriptor_sets.clear();
        self._light_probe_blend_from_forward_descriptor_sets.clear();
        self._only_sky_copy_descriptor_sets.clear();
        self._light_probe_forward_copy_descriptor_sets.clear();
        self._only_sky_convolve_irradiance_descriptor_sets.clear();
        self._light_probe_forward_convolve_irradiance_descriptor_sets.clear();
        self._only_sky_prefilter_specular_descriptor_sets.clear();
        self._light_probe_forward_prefilter_specular_descriptor_sets.clear();
    }
}

#[derive(Clone, Default)]
#[allow(non_camel_case_types)]
pub struct RenderContext_VolumetricFog {
    pub _ping_pong_index: usize,
    pub _inject_descriptor_sets: [SwapchainArray<vk::DescriptorSet>; 2],
    pub _integrate_descriptor_sets: [SwapchainArray<vk::DescriptorSet>; 2],
}

impl RenderContext_VolumetricFog {
    pub fn initialize<'a>(
        &mut self,
        device: &Device,
        debug_utils_device: &ext::debug_utils::Device,
        engine_resources: &EngineResources<'a>,
        texture_fog_inject_0: &TextureData,
        texture_fog_inject_1: &TextureData,
    ) {
        let material_instance = engine_resources.get_material_instance_data("common/render_volumetric_fog").borrow();
        let inject_binding = material_instance.get_pipeline_binding_data("render_volumetric_fog/inject");
        let integrate_binding = material_instance.get_pipeline_binding_data("render_volumetric_fog/integrate");

        // Ping-pong 0: history = inject_1, output = inject_0
        self._inject_descriptor_sets[0] = utility::create_descriptor_sets_by_semantic(
            device,
            debug_utils_device,
            inject_binding,
            &[
                (
                    render_volumetric_fog::SEMANTIC_FOG_HISTORY.to_string(),
                    utility::create_descriptor_image_info_swapchain_array(
                        texture_fog_inject_1.get_default_image_info(),
                    ),
                ),
                (
                    render_volumetric_fog::SEMANTIC_FOG_INJECT_OUT.to_string(),
                    utility::create_descriptor_image_info_swapchain_array(
                        texture_fog_inject_0.get_default_image_info(),
                    ),
                ),
            ],
        );
        self._integrate_descriptor_sets[0] = utility::create_descriptor_sets_by_semantic(
            device,
            debug_utils_device,
            integrate_binding,
            &[(
                render_volumetric_fog::SEMANTIC_FOG_INJECT_IN.to_string(),
                utility::create_descriptor_image_info_swapchain_array(texture_fog_inject_0.get_default_image_info()),
            )],
        );

        // Ping-pong 1: history = inject_0, output = inject_1
        self._inject_descriptor_sets[1] = utility::create_descriptor_sets_by_semantic(
            device,
            debug_utils_device,
            inject_binding,
            &[
                (
                    render_volumetric_fog::SEMANTIC_FOG_HISTORY.to_string(),
                    utility::create_descriptor_image_info_swapchain_array(
                        texture_fog_inject_0.get_default_image_info(),
                    ),
                ),
                (
                    render_volumetric_fog::SEMANTIC_FOG_INJECT_OUT.to_string(),
                    utility::create_descriptor_image_info_swapchain_array(
                        texture_fog_inject_1.get_default_image_info(),
                    ),
                ),
            ],
        );
        self._integrate_descriptor_sets[1] = utility::create_descriptor_sets_by_semantic(
            device,
            debug_utils_device,
            integrate_binding,
            &[(
                render_volumetric_fog::SEMANTIC_FOG_INJECT_IN.to_string(),
                utility::create_descriptor_image_info_swapchain_array(texture_fog_inject_1.get_default_image_info()),
            )],
        );
        self._ping_pong_index = 0;
    }

    pub fn swap_ping_pong(&mut self) {
        self._ping_pong_index ^= 1;
    }

    pub fn destroy(&mut self) {
        self._inject_descriptor_sets[0].clear();
        self._inject_descriptor_sets[1].clear();
        self._integrate_descriptor_sets[0].clear();
        self._integrate_descriptor_sets[1].clear();
    }
}

#[derive(Clone, Default)]
#[allow(non_camel_case_types)]
pub struct RenderContext_PointLightShadow<'a> {
    pub _static_framebuffer_data: Option<FramebufferData<'a>>,
    pub _skeletal_framebuffer_data: Option<FramebufferData<'a>>,
}

impl<'a> RenderContext_PointLightShadow<'a> {
    pub fn initialize(
        &mut self,
        device: &Device,
        debug_utils_device: &ext::debug_utils::Device,
        engine_resources: &EngineResources<'a>,
        texture_point_light_shadow: &TextureData,
    ) {
        let static_fb_info = framebuffer::create_framebuffer_data_create_info(
            &[],
            &[RenderTargetInfo {
                _texture_data: texture_point_light_shadow,
                _target_layer: 0,
                _target_mip_level: 0,
                _clear_value: Some(vulkan_context::get_depth_stencil_clear_value(0.0, 0)),
            }],
            &[],
        );
        let skeletal_fb_info = static_fb_info.clone();

        let static_rp = engine_resources
            .get_render_pass_data(render_shadow::get_render_pass_name(RenderObjectType::Static))
            .borrow()
            ._render_pass;
        let skeletal_rp = engine_resources
            .get_render_pass_data(render_shadow::get_render_pass_name(RenderObjectType::Skeletal))
            .borrow()
            ._render_pass;

        self._static_framebuffer_data = Some(framebuffer::create_framebuffer_data(
            device,
            debug_utils_device,
            static_rp,
            "point_light_shadow_static",
            static_fb_info,
        ));
        self._skeletal_framebuffer_data = Some(framebuffer::create_framebuffer_data(
            device,
            debug_utils_device,
            skeletal_rp,
            "point_light_shadow_skeletal",
            skeletal_fb_info,
        ));
    }

    pub fn destroy(&mut self, device: &Device) {
        if let Some(fb) = self._static_framebuffer_data.take() {
            framebuffer::destroy_framebuffer_data(device, &fb);
        }
        if let Some(fb) = self._skeletal_framebuffer_data.take() {
            framebuffer::destroy_framebuffer_data(device, &fb);
        }
    }
}
