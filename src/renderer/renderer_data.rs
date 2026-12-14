use std::collections::HashMap;
use std::str::FromStr;
use std::vec::Vec;
use strum_macros::{Display, EnumCount, EnumIter, FromRepr};

use crate::constants::{self, MAX_FRAME_COUNT};
use crate::core::engine_service_locator::{get_effect_manager, get_effect_manager_mut, get_engine_resources};
use crate::effect::effect_manager::EffectManager;
use crate::render_pass::ray_tracing::ray_tracing;
use crate::render_pass::render_object::{
    depth_prepass, render_forward, render_forward_for_light_probe, render_gbuffer, render_shadow,
};
use crate::render_pass::render_pass;
use crate::renderer::push_constants::{
    PushConstant_BlendCubeMap, PushConstant_GaussianBlur, PushConstant_RenderCopy, PushConstant_RenderDebug,
    PushConstant_RenderFinal,
};
use crate::renderer::render_context::{
    RenderContext_Bloom, RenderContext_ClearRenderTargets, RenderContext_CompositeGBuffer,
    RenderContext_HierarchicalMinZ, RenderContext_LightProbe, RenderContext_PointLightShadow,
    RenderContext_RenderFinal, RenderContext_SceneColorDownSampling, RenderContext_ShadowAO, RenderContext_TAA,
    RenderContext_TAA_Simple, RenderContext_VolumetricFog,
};
use crate::renderer::render_target::{self, RenderTargetType};
use crate::renderer::renderer_context::RendererContext;
use crate::renderer::shader_buffer_data::{self, ShaderBufferDataMap, ShaderBufferDataType};
use crate::renderer::utility;
use crate::scene::camera::CameraObjectData;
use crate::scene::capture_height_map::CaptureHeightMap;
use crate::scene::debug_line::DebugLineManager;
use crate::scene::fft_ocean::FFTOcean;
use crate::scene::font::{FontManager, RenderTextInfo};
use crate::scene::light::DirectionalLight;
use crate::scene::material_instance::PipelineBindingData;
use crate::scene::precomputed_atmosphere::{Atmosphere, PushConstant_PrecomputedAtmosphere};
use crate::scene::render_element::RenderElementData;
use crate::scene::scene_manager::{BoundBoxInstanceData, SceneManager};
use crate::scene::ui::UIManager;
use crate::utilities::system::{ptr_as_mut, ptr_as_ref};
use crate::vulkan_context::buffer::{self, BufferData, ShaderBufferData};
use crate::vulkan_context::debug_utils::ScopedDebugLabel;
use crate::vulkan_context::descriptor::DescriptorResourceInfo;
use crate::vulkan_context::geometry_buffer::GeometryData;
use crate::vulkan_context::render_pass::{PipelineData, RenderPassDataCreateInfo};
use crate::vulkan_context::texture::{self, TextureData};
use crate::vulkan_context::vulkan_context::{self, FrameArray, MipLevels, SwapchainArray};
use ash::ext;
use ash::{Device, vk};
use nalgebra::{Matrix4, Vector2, Vector3, Vector4};
use serde::{Deserialize, Serialize};

pub type RenderTargetDataMap = HashMap<RenderTargetType, TextureData>;

pub const DEFAULT_PIPELINE: &str = "";

#[derive(Clone, Copy, Debug)]
pub enum ShadowCullVolume {
    OrthoViewProjection(Matrix4<f32>),
    Sphere(Vector3<f32>, f32),
}

// NOTE: Ensure enum values match in scene_constants.glsl
#[derive(Clone, Debug, Copy, PartialEq)]
#[allow(non_camel_case_types)]
pub enum RenderMode {
    DepthPrepass = 0,
    GBuffer = 1,
    Forward = 2,
    Shadow = 3,
    CaptureHeightMap = 4,
}

// NOTE: Ensure enum values match in effect/common.glsl
#[derive(Serialize, Deserialize, Clone, Copy, Debug, PartialEq)]
pub enum BlendMode {
    AlphaBlend = 0,
    Additive = 1,
    Opaque = 2,
}

impl Default for BlendMode {
    fn default() -> Self {
        BlendMode::AlphaBlend
    }
}

// NOTE: Ensure enum values match in scene_constants.glsl
#[derive(Clone, Debug, Copy, PartialEq)]
pub enum RenderObjectType {
    Static = 0,
    Skeletal = 1,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Serialize, Deserialize, Display, EnumCount, EnumIter, FromRepr)]
pub enum RenderQualityLevel {
    Low,
    Medium,
    High,
    Ultra,
    Custom,
}

impl RenderQualityLevel {
    pub fn display_name(&self) -> &'static str {
        match self {
            RenderQualityLevel::Low => "Low",
            RenderQualityLevel::Medium => "Medium",
            RenderQualityLevel::High => "High",
            RenderQualityLevel::Ultra => "Ultra",
            RenderQualityLevel::Custom => "Custom",
        }
    }
}

impl Default for RenderQualityLevel {
    fn default() -> Self {
        RenderQualityLevel::Medium
    }
}

#[derive(
    Clone, Copy, Debug, PartialEq, Eq, Hash, Serialize, Deserialize, Display, EnumCount, EnumIter, FromRepr, Default,
)]
#[repr(u32)]
pub enum ToneMappingMode {
    #[default]
    AgX = 0,
    AcesFilmic = 1,
}

impl ToneMappingMode {
    pub fn display_name(&self) -> &'static str {
        match self {
            ToneMappingMode::AgX => "AgX",
            ToneMappingMode::AcesFilmic => "ACES Filmic",
        }
    }
}

#[derive(
    Clone, Copy, Debug, PartialEq, Eq, Hash, Serialize, Deserialize, Display, EnumCount, EnumIter, FromRepr, Default,
)]
#[repr(usize)]
pub enum ColorGradingLut {
    #[default]
    None = 0,
    Vibrant = 1,
    WarmGolden = 2,
    CoolCrisp = 3,
    Filmic = 4,
    Pastel = 5,
}

impl ColorGradingLut {
    pub fn display_name(&self) -> &'static str {
        match self {
            ColorGradingLut::None => "Off",
            ColorGradingLut::Vibrant => "Stylized Vibrant",
            ColorGradingLut::WarmGolden => "Warm Golden",
            ColorGradingLut::CoolCrisp => "Cool Crisp",
            ColorGradingLut::Filmic => "Filmic",
            ColorGradingLut::Pastel => "Soft Pastel",
        }
    }

    pub fn texture_name(&self) -> &'static str {
        match self {
            ColorGradingLut::None => "lut/lut_neutral",
            ColorGradingLut::Vibrant => "lut/lut_vibrant",
            ColorGradingLut::WarmGolden => "lut/lut_warm_golden",
            ColorGradingLut::CoolCrisp => "lut/lut_cool_crisp",
            ColorGradingLut::Filmic => "lut/lut_filmic",
            ColorGradingLut::Pastel => "lut/lut_pastel",
        }
    }
}

#[derive(
    Clone, Copy, Debug, PartialEq, Eq, Hash, Serialize, Deserialize, Display, EnumCount, EnumIter, FromRepr, Default,
)]
#[repr(usize)]
pub enum PointLightShadowMode {
    #[default]
    #[serde(alias = "ContactShadow")]
    None = 0,
    DualParaboloidShadow = 1,
}

impl PointLightShadowMode {
    pub fn display_name(&self) -> &'static str {
        match self {
            PointLightShadowMode::None => "None",
            PointLightShadowMode::DualParaboloidShadow => "Dual Paraboloid Shadow",
        }
    }
}

pub const DPSM_BONE_COUNT_OFFSET: usize = std::mem::offset_of!(
    crate::renderer::push_constants::PushConstant_RenderObjectBase,
    _bone_count
);
const DPSM_BONE_COUNT_MASK: u32 = 0xFFFF;
const DPSM_VIEW_SHIFT: u32 = 16;

#[inline]
pub fn pack_dpsm_view_into_bone_count(bone_count: u32, light_idx: u32, hemi: u32) -> u32 {
    let dpsm_view = ((light_idx & 0x7FFF) << 1) | (hemi & 1);
    (bone_count & DPSM_BONE_COUNT_MASK) | (dpsm_view << DPSM_VIEW_SHIFT)
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub enum OceanQuality {
    Low = 0,
    Medium = 1,
    High = 2,
    Ultra = 3,
}

impl OceanQuality {
    pub fn display_name(&self) -> &'static str {
        match self {
            OceanQuality::Low => "Low",
            OceanQuality::Medium => "Medium",
            OceanQuality::High => "High",
            OceanQuality::Ultra => "Ultra",
        }
    }
}

impl Default for OceanQuality {
    fn default() -> Self {
        OceanQuality::Medium
    }
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum RenderOption {
    RenderSSR = 1 << 0,
    RenderOcean = 1 << 1,
    RenderAtmosphere = 1 << 2,
    RenderSky = 1 << 3,
    RenderShadow = 1 << 4,
    RenderSSAO = 1 << 5,
    RenderSSGI = 1 << 6,
    RenderHalfLambert = 1 << 7,
    RenderShadowTint = 1 << 8,
    RenderRimLight = 1 << 9,
    RenderFoliageSSS = 1 << 10,
    RenderPCSS = 1 << 11,
    RenderContactShadow = 1 << 12,
    RenderBloom = 1 << 13,
    RenderHeightFog = 1 << 14,
    RenderAutoExposure = 1 << 15,
    RenderGodRays = 1 << 16,
    RenderDepthOfField = 1 << 17,
    RenderStylizedOutline = 1 << 18,
    RenderVolumetricFog = 1 << 19,
    RenderPointLightDPSM = 1 << 21,
    RenderOceanCaustics = 1 << 22,
    ALL = 0xffffffff,
}

pub struct RendererData<'a> {
    pub _renderer_context: *const RendererContext<'a>,
    pub _effect_manager: *const EffectManager<'a>,
    pub _scene_constants: shader_buffer_data::SceneConstants,
    pub _view_constants: shader_buffer_data::ViewConstants,
    pub _debug_render_target: RenderTargetType,
    pub _debug_render_target_layer: u32,
    pub _debug_render_target_miplevel: u32,
    pub _render_target_data_map: RenderTargetDataMap,
    pub _height_map_readback_buffers: FrameArray<BufferData>,
    pub _shader_buffer_data_map: ShaderBufferDataMap<'a>,
    pub _render_context_bloom: RenderContext_Bloom<'a>,
    pub _render_context_shadow_ao: RenderContext_ShadowAO,
    pub _render_context_taa: RenderContext_TAA<'a>,
    pub _render_context_hiz: RenderContext_HierarchicalMinZ,
    pub _render_context_scene_color_downsampling: RenderContext_SceneColorDownSampling,
    pub _render_context_ssr: RenderContext_TAA_Simple<'a>,
    pub _render_context_ssgi: RenderContext_TAA_Simple<'a>,
    pub _render_context_composite_gbuffer: RenderContext_CompositeGBuffer,
    pub _render_context_volumetric_fog: RenderContext_VolumetricFog,
    pub _render_context_point_light_shadow: RenderContext_PointLightShadow<'a>,
    pub _render_context_render_final: RenderContext_RenderFinal,
    pub _render_context_clear_render_targets: RenderContext_ClearRenderTargets<'a>,
    pub _render_context_light_probe: RenderContext_LightProbe<'a>,
    pub _fft_ocean: FFTOcean<'a>,
    pub _atmosphere: Atmosphere<'a>,
    pub _render_option: u32,
    pub _csm_cascade_count: u32,
    pub _tone_mapping_mode: ToneMappingMode,
    pub _color_grading_lut: ColorGradingLut,
    pub _exposure: f32,
    pub _dof_intensity: f32,
    pub _bloom_intensity: f32,
    pub _god_rays_intensity: f32,
    pub _height_fog_intensity: f32,
    pub _motion_blur_intensity: f32,
    pub _wind_direction: Vector2<f32>,
    pub _wind_strength: f32,
    pub _wind_speed: f32,
    pub _wind_time: f32,
    pub _wetness: f32,
    pub _rain_intensity: f32,
    pub _moon_light_color: Vector3<f32>,
    pub _is_render_scene: bool,
    pub _need_precompute_environment: bool,
}

impl<'a> RendererData<'a> {
    pub fn initialize_renderer_data(
        &mut self,
        renderer_context: *const RendererContext<'a>,
        effect_manager: *const EffectManager<'a>,
    ) {
        self._renderer_context = renderer_context;
        self._effect_manager = effect_manager;

        let renderer_context_ref = ptr_as_ref(renderer_context);

        ShaderBufferDataType::register_shader_buffer_data_list(
            renderer_context_ref.get_device(),
            renderer_context_ref.get_device_memory_properties(),
            renderer_context_ref.get_debug_utils(),
            &mut self._shader_buffer_data_map,
        );

        self.create_render_targets(renderer_context_ref);

        self.get_fft_ocean_mut().register_fft_ocean_textures(renderer_context_ref);
    }

    pub fn prepare_framebuffer_and_descriptors(
        &mut self,
        device: &Device,
        debug_utils_device: &ext::debug_utils::Device,
    ) {
        let engine_resources = get_engine_resources();
        // Bloom
        self._render_context_bloom.initialize(
            device,
            debug_utils_device,
            engine_resources,
            self._render_target_data_map.get(&RenderTargetType::Bloom0).as_ref().unwrap(),
            self._render_target_data_map.get(&RenderTargetType::BloomTemp0).as_ref().unwrap(),
        );

        // Temporal AA
        self._render_context_taa.initialize(
            device,
            debug_utils_device,
            engine_resources,
            self._render_target_data_map.get(&RenderTargetType::PostProcessedColor).as_ref().unwrap(),
            self._render_target_data_map.get(&RenderTargetType::TAAResolve).as_ref().unwrap(),
        );

        // Hierarchical Min
        self._render_context_hiz.initialize(
            device,
            debug_utils_device,
            engine_resources,
            self._render_target_data_map.get(&RenderTargetType::HierarchicalMinZ).as_ref().unwrap(),
        );

        // SceneColor Down sampling
        self._render_context_scene_color_downsampling.initialize(
            device,
            debug_utils_device,
            engine_resources,
            self._render_target_data_map.get(&RenderTargetType::SceneColor).as_ref().unwrap(),
        );

        // SSR
        self._render_context_ssr.initialize(
            device,
            debug_utils_device,
            engine_resources,
            self._render_target_data_map.get(&RenderTargetType::SSR).as_ref().unwrap(),
            self._render_target_data_map.get(&RenderTargetType::SSRResolved).as_ref().unwrap(),
            self._render_target_data_map.get(&RenderTargetType::SSRResolvedPrev).as_ref().unwrap(),
            RenderTargetType::SSRResolved,
            RenderTargetType::SSRResolvedPrev,
        );

        // SSGI
        self._render_context_ssgi.initialize(
            device,
            debug_utils_device,
            engine_resources,
            self._render_target_data_map.get(&RenderTargetType::SSGI).as_ref().unwrap(),
            self._render_target_data_map.get(&RenderTargetType::SSGIResolved).as_ref().unwrap(),
            self._render_target_data_map.get(&RenderTargetType::SSGIResolvedPrev).as_ref().unwrap(),
            RenderTargetType::SSGIResolved,
            RenderTargetType::SSGIResolvedPrev,
        );

        // Composite GBuffer
        self._render_context_composite_gbuffer.initialize(
            device,
            debug_utils_device,
            engine_resources,
            self._render_target_data_map.get(&RenderTargetType::SSRResolved).as_ref().unwrap(),
            self._render_target_data_map.get(&RenderTargetType::SSRResolvedPrev).as_ref().unwrap(),
            self._render_target_data_map.get(&RenderTargetType::SSGIResolved).as_ref().unwrap(),
            self._render_target_data_map.get(&RenderTargetType::SSGIResolvedPrev).as_ref().unwrap(),
        );

        // 3D Froxel Volumetric Fog
        self._render_context_volumetric_fog.initialize(
            device,
            debug_utils_device,
            engine_resources,
            self._render_target_data_map.get(&RenderTargetType::VolumetricFogInject).as_ref().unwrap(),
            self._render_target_data_map.get(&RenderTargetType::VolumetricFogInjectPrev).as_ref().unwrap(),
        );

        // Dual-Paraboloid Point Light Shadow
        self._render_context_point_light_shadow.initialize(
            device,
            debug_utils_device,
            engine_resources,
            self._render_target_data_map.get(&RenderTargetType::PointLightShadow).as_ref().unwrap(),
        );

        // Render Final (Color Grading LUT descriptors)
        self._render_context_render_final.initialize(device, debug_utils_device, engine_resources);

        // RenderContext_LightProbe
        self._render_context_light_probe.initialize(
            device,
            debug_utils_device,
            engine_resources,
            self._render_target_data_map.get(&RenderTargetType::LightProbeColor).as_ref().unwrap(),
            self._render_target_data_map.get(&RenderTargetType::LightProbeColorOnlySky).as_ref().unwrap(),
            self._render_target_data_map.get(&RenderTargetType::LightProbeColorOnlySkyPrev).as_ref().unwrap(),
            self._render_target_data_map.get(&RenderTargetType::LightProbeColorForward).as_ref().unwrap(),
            self._render_target_data_map.get(&RenderTargetType::LightProbeColorForwardPrev).as_ref().unwrap(),
            self._render_target_data_map.get(&RenderTargetType::LightProbeAtmosphereColor).as_ref().unwrap(),
            self._render_target_data_map.get(&RenderTargetType::LightProbeAtmosphereInscatter).as_ref().unwrap(),
            &[
                &self._shader_buffer_data_map.get(&ShaderBufferDataType::LightProbeViewConstants0).as_ref().unwrap(),
                &self._shader_buffer_data_map.get(&ShaderBufferDataType::LightProbeViewConstants1).as_ref().unwrap(),
                &self._shader_buffer_data_map.get(&ShaderBufferDataType::LightProbeViewConstants2).as_ref().unwrap(),
                &self._shader_buffer_data_map.get(&ShaderBufferDataType::LightProbeViewConstants3).as_ref().unwrap(),
                &self._shader_buffer_data_map.get(&ShaderBufferDataType::LightProbeViewConstants4).as_ref().unwrap(),
                &self._shader_buffer_data_map.get(&ShaderBufferDataType::LightProbeViewConstants5).as_ref().unwrap(),
            ],
        );

        // Always prepare ocean framebuffers/descriptors so RenderOcean can be toggled safely at runtime
        self.get_fft_ocean_mut().prepare_framebuffer_and_descriptors(self);

        if self.has_render_option(RenderOption::RenderAtmosphere) {
            self.get_atmosphere_mut().prepare_framebuffer_and_descriptors(self);
        }

        // TEST CODE
        if self.get_renderer_context().get_use_ray_tracing() {
            let material_instance = engine_resources.get_material_instance_data("ray_tracing/ray_tracing").borrow();
            let render_ray_tracing_pipeline_binding_data = material_instance.get_default_pipeline_binding_data();
            let top_level_descriptor_resource_info =
                self.get_renderer_context()._ray_tracing_test_data.get_top_level_descriptor_resource_info();
            let _render_ray_tracing_descriptor_sets = utility::create_descriptor_sets_by_semantic(
                device,
                debug_utils_device,
                render_ray_tracing_pipeline_binding_data,
                &[(
                    ray_tracing::SEMANTIC_TOP_LEVEL_ACCELERATION_STRUCTURE.to_string(),
                    utility::create_swapchain_array(top_level_descriptor_resource_info.clone()),
                )],
            );
        }

        // Last - Clear Render Targets
        self._render_context_clear_render_targets.initialize(
            device,
            debug_utils_device,
            engine_resources,
            &[
                (
                    *self._render_target_data_map.get(&RenderTargetType::LightProbeColor).as_ref().unwrap(),
                    vulkan_context::get_color_clear_zero(),
                ),
                (
                    *self._render_target_data_map.get(&RenderTargetType::LightProbeColorOnlySky).as_ref().unwrap(),
                    vulkan_context::get_color_clear_zero(),
                ),
                (
                    *self._render_target_data_map.get(&RenderTargetType::LightProbeColorOnlySkyPrev).as_ref().unwrap(),
                    vulkan_context::get_color_clear_zero(),
                ),
                (
                    *self._render_target_data_map.get(&RenderTargetType::LightProbeColorForward).as_ref().unwrap(),
                    vulkan_context::get_color_clear_zero(),
                ),
                (
                    *self._render_target_data_map.get(&RenderTargetType::LightProbeColorForwardPrev).as_ref().unwrap(),
                    vulkan_context::get_color_clear_zero(),
                ),
                (
                    *self._render_target_data_map.get(&RenderTargetType::Bloom0).as_ref().unwrap(),
                    vulkan_context::get_color_clear_zero(),
                ),
                (
                    *self._render_target_data_map.get(&RenderTargetType::SceneColor).as_ref().unwrap(),
                    vulkan_context::get_color_clear_zero(),
                ),
                (
                    *self._render_target_data_map.get(&RenderTargetType::PostProcessedColor).as_ref().unwrap(),
                    vulkan_context::get_color_clear_zero(),
                ),
                (
                    *self._render_target_data_map.get(&RenderTargetType::SSRResolved).as_ref().unwrap(),
                    vulkan_context::get_color_clear_zero(),
                ),
                (
                    *self._render_target_data_map.get(&RenderTargetType::SSRResolvedPrev).as_ref().unwrap(),
                    vulkan_context::get_color_clear_zero(),
                ),
                (
                    *self._render_target_data_map.get(&RenderTargetType::SSGI).as_ref().unwrap(),
                    vulkan_context::get_color_clear_zero(),
                ),
                (
                    *self._render_target_data_map.get(&RenderTargetType::SSGIResolved).as_ref().unwrap(),
                    vulkan_context::get_color_clear_zero(),
                ),
                (
                    *self._render_target_data_map.get(&RenderTargetType::SSGIResolvedPrev).as_ref().unwrap(),
                    vulkan_context::get_color_clear_zero(),
                ),
                (
                    *self._render_target_data_map.get(&RenderTargetType::TAAResolve).as_ref().unwrap(),
                    vulkan_context::get_color_clear_zero(),
                ),
                (
                    *self._render_target_data_map.get(&RenderTargetType::FFT_A).as_ref().unwrap(),
                    vulkan_context::get_color_clear_zero(),
                ),
                (
                    *self._render_target_data_map.get(&RenderTargetType::FFT_B).as_ref().unwrap(),
                    vulkan_context::get_color_clear_zero(),
                ),
                (
                    *self._render_target_data_map.get(&RenderTargetType::HierarchicalMinZ).as_ref().unwrap(),
                    vulkan_context::get_color_clear_zero(),
                ),
                (
                    *self
                        ._render_target_data_map
                        .get(&RenderTargetType::PRECOMPUTED_ATMOSPHERE_COLOR_RESOLVED)
                        .as_ref()
                        .unwrap(),
                    vulkan_context::get_color_clear_zero(),
                ),
                (
                    *self
                        ._render_target_data_map
                        .get(&RenderTargetType::PRECOMPUTED_ATMOSPHERE_COLOR_RESOLVED_PREV)
                        .as_ref()
                        .unwrap(),
                    vulkan_context::get_color_clear_zero(),
                ),
                (
                    *self
                        ._render_target_data_map
                        .get(&RenderTargetType::PRECOMPUTED_ATMOSPHERE_OPTIONAL_SINGLE_MIE_SCATTERING)
                        .as_ref()
                        .unwrap(),
                    vulkan_context::get_color_clear_zero(),
                ),
                (
                    *self._render_target_data_map.get(&RenderTargetType::SceneDepth).as_ref().unwrap(),
                    vulkan_context::get_default_depth_clear_value(),
                ),
                (
                    *self._render_target_data_map.get(&RenderTargetType::Shadow).as_ref().unwrap(),
                    vulkan_context::get_default_depth_clear_value(),
                ),
                (
                    *self._render_target_data_map.get(&RenderTargetType::LightProbeDepth).as_ref().unwrap(),
                    vulkan_context::get_default_depth_clear_value(),
                ),
            ],
        );
    }

    pub fn destroy_framebuffer_and_descriptors(&mut self, device: &Device) {
        self.get_fft_ocean_mut().destroy_fft_ocean(self.get_renderer_context().get_device());
        self.get_atmosphere_mut().destroy_atmosphere(self.get_renderer_context().get_device());
        self._render_context_bloom.destroy(device);
        self._render_context_taa.destroy(device);
        self._render_context_shadow_ao.destroy(device);
        self._render_context_hiz.destroy(device);
        self._render_context_scene_color_downsampling.destroy(device);
        self._render_context_ssr.destroy(device);
        self._render_context_ssgi.destroy(device);
        self._render_context_composite_gbuffer.destroy(device);
        self._render_context_volumetric_fog.destroy();
        self._render_context_point_light_shadow.destroy(device);
        self._render_context_render_final.destroy(device);
        self._render_context_clear_render_targets.destroy(device);
        self._render_context_light_probe.destroy(device);
    }

    pub fn has_render_option(&self, option: RenderOption) -> bool {
        (self._render_option & (option as u32)) != 0
    }

    pub fn toggle_render_option(&mut self, option: RenderOption) {
        self._render_option ^= option as u32;
        constants::get_engine_config_mut()._current_render_option = self._render_option;
    }

    pub fn set_render_option(&mut self, option: RenderOption, enable: bool) {
        if enable {
            self._render_option |= option as u32;
        } else {
            self._render_option &= !(option as u32);
        }
        constants::get_engine_config_mut()._current_render_option = self._render_option;
    }

    pub fn set_csm_cascade_count(&mut self, cascade_count: u32) {
        self._csm_cascade_count = cascade_count.min(constants::CSM_CASCADE_COUNT as u32);
    }

    pub fn get_csm_cascade_count(&self) -> u32 {
        self._csm_cascade_count
    }

    pub fn set_ocean_quality(&mut self, quality: OceanQuality) {
        self._fft_ocean.set_ocean_quality(quality);
    }

    pub fn get_ocean_quality(&self) -> OceanQuality {
        self._fft_ocean.get_ocean_quality()
    }

    pub fn set_render_scene(&mut self, enable: bool) {
        self._is_render_scene = enable;
    }

    pub fn get_shader_buffer_data_from_str(&self, buffer_data_name: &str) -> &ShaderBufferData<'_> {
        self.get_shader_buffer_data(&ShaderBufferDataType::from_str(buffer_data_name).unwrap())
    }
    pub fn get_render_target_from_str(&self, render_target_type_str: &str) -> &TextureData {
        self.get_render_target(RenderTargetType::from_str(render_target_type_str).unwrap())
    }
    pub fn get_render_pass_data_create_infos(&self) -> Vec<RenderPassDataCreateInfo> {
        render_pass::get_render_pass_data_create_infos(self)
    }
    pub fn create_render_targets(&mut self, renderer_context: &RendererContext) {
        log::info!("create_render_targets");
        let render_target_create_infos = render_target::get_render_target_create_infos(renderer_context);
        for render_target_create_info in render_target_create_infos.iter() {
            let render_target_type: RenderTargetType =
                RenderTargetType::from_str(render_target_create_info._texture_name.as_str()).unwrap();
            let texture_data = renderer_context.create_render_target(render_target_create_info);
            self._render_target_data_map.insert(render_target_type, texture_data);
        }

        // Create persistent per-frame HOST_VISIBLE staging buffers for non-stalling CaptureHeightMap readbacks
        self._height_map_readback_buffers.clear();
        if let Some(height_map_texture) = self._render_target_data_map.get(&RenderTargetType::CaptureHeightMap) {
            let buffer_size = (height_map_texture._image_width as vk::DeviceSize)
                * (height_map_texture._image_height as vk::DeviceSize)
                * (std::mem::size_of::<f32>() as vk::DeviceSize);
            if buffer_size > 0 {
                for frame_idx in 0..MAX_FRAME_COUNT {
                    let buffer_name = format!("capture_height_map_readback_{}", frame_idx);
                    let staging_buffer = buffer::create_buffer_data(
                        renderer_context.get_device(),
                        renderer_context.get_device_memory_properties(),
                        renderer_context.get_debug_utils(),
                        buffer_name.as_str(),
                        buffer_size,
                        vk::BufferUsageFlags::TRANSFER_DST,
                        vk::MemoryPropertyFlags::HOST_VISIBLE | vk::MemoryPropertyFlags::HOST_COHERENT,
                    );
                    self._height_map_readback_buffers.push(staging_buffer);
                }
            }
        }
    }
    pub fn get_height_map_readback_buffer(&self, frame_index: usize) -> Option<&BufferData> {
        self._height_map_readback_buffers.get(frame_index)
    }
    pub fn destroy_render_targets(&mut self, device: &Device) {
        for staging_buffer in self._height_map_readback_buffers.iter() {
            buffer::destroy_buffer_data(device, staging_buffer);
        }
        self._height_map_readback_buffers.clear();
        for render_target_data in self._render_target_data_map.values() {
            texture::destroy_texture_data(device, render_target_data);
        }
        self._render_target_data_map.clear();
    }

    pub fn destroy_uniform_buffers(&mut self, device: &Device) {
        for shader_buffer_data in self._shader_buffer_data_map.values_mut() {
            buffer::destroy_shader_buffer_data(device, shader_buffer_data);
        }
        self._shader_buffer_data_map.clear();
    }

    pub fn pre_update_render_scene(&mut self, delta_time: f64) {
        if self.has_render_option(RenderOption::RenderAtmosphere) {
            self._atmosphere.update();
        }

        if self.has_render_option(RenderOption::RenderOcean) {
            self._fft_ocean.update(delta_time);
        }

        if self.has_render_option(RenderOption::RenderShadow) {
            self._render_context_shadow_ao.update();
        }

        // Keep SSR and SSGI temporal ping-pong indices strictly in lockstep for CompositeGBuffer descriptor selection
        self._render_context_ssr.update();
        self._render_context_ssgi.update();
        self._render_context_volumetric_fog.swap_ping_pong();
    }

    pub fn upload_uniform_buffers(
        &mut self,
        command_buffer: vk::CommandBuffer,
        frame_index: usize,
        swapchain_index: u32,
        renderer_context: &RendererContext<'a>,
        scene_manager: &SceneManager,
        main_camera: &CameraObjectData,
        main_light: &DirectionalLight,
        capture_height_map: &CaptureHeightMap<'a>,
        elapsed_time: f64,
        delta_time: f64,
        elapsed_frame: u64,
    ) {
        // update constants
        self._wind_time += (delta_time as f32).max(0.0) * self._wind_speed;
        self._scene_constants.update_scene_constants(
            renderer_context._swapchain_data._swapchain_extent.width,
            renderer_context._swapchain_data._swapchain_extent.height,
            elapsed_frame,
            elapsed_time,
            delta_time,
            self._fft_ocean.get_height(),
            get_effect_manager().get_gpu_particle_count_buffer_offset(frame_index),
            get_effect_manager().get_gpu_particle_update_buffer_offset(frame_index),
            scene_manager.get_render_point_light_count(),
            self._render_option,
            self._dof_intensity,
            self._bloom_intensity,
            self._god_rays_intensity,
            self._height_fog_intensity,
            self._motion_blur_intensity,
            self._wind_direction,
            self._wind_strength,
            self._wind_time,
            self._wetness,
            self._rain_intensity,
            self._moon_light_color,
        );
        self._view_constants.update_view_constants(&main_camera, capture_height_map);

        // upload constants
        self.upload_shader_buffer_data(
            command_buffer,
            swapchain_index,
            &ShaderBufferDataType::SceneConstants,
            &self._scene_constants,
        );
        self.upload_shader_buffer_data(
            command_buffer,
            swapchain_index,
            &ShaderBufferDataType::ViewConstants,
            &self._view_constants,
        );
        let mut light_data = main_light.get_light_data().clone();
        light_data._dpsm_params[2] = if self.has_render_option(RenderOption::RenderPointLightDPSM) {
            (scene_manager.get_render_shadow_point_light_count().max(0) as usize)
                .min(constants::MAX_SHADOW_POINT_LIGHTS) as i32
        } else {
            0
        };
        self.upload_shader_buffer_data(
            command_buffer,
            swapchain_index,
            &ShaderBufferDataType::LightData,
            &light_data,
        );
        self.upload_shader_buffer_data(
            command_buffer,
            swapchain_index,
            &ShaderBufferDataType::PointLightData,
            scene_manager.get_render_point_lights(),
        );
        self.upload_shader_buffer_data(
            command_buffer,
            swapchain_index,
            &ShaderBufferDataType::LocalLightingData,
            scene_manager.get_render_local_lighting_data(),
        );
        self.upload_shader_buffer_data(
            command_buffer,
            swapchain_index,
            &ShaderBufferDataType::ShadowAOConstants,
            &self._render_context_shadow_ao._shadow_ao_constants,
        );
        self.upload_shader_buffer_data(
            command_buffer,
            swapchain_index,
            &ShaderBufferDataType::AtmosphereConstants,
            &self._atmosphere._atmosphere_constants,
        );
        self.upload_shader_buffer_data(
            command_buffer,
            swapchain_index,
            &ShaderBufferDataType::OceanRippleData,
            self._fft_ocean.get_ocean_ripple_data(),
        );

        let transform_matrix_count = scene_manager.get_render_element_transform_count();
        if 0 < transform_matrix_count {
            let transform_matrices: &[Matrix4<f32>] =
                &scene_manager.get_render_element_transform_matrices()[..transform_matrix_count];
            self.upload_shader_buffer_data_list(
                command_buffer,
                swapchain_index,
                &ShaderBufferDataType::TransformMatrices,
                transform_matrices,
            );
        }

        let transform_offset_count = scene_manager.get_render_element_transform_offset_count();
        if 0 < transform_offset_count {
            let transform_offsets: &[Vector4<i32>] =
                &scene_manager.get_render_element_transform_offsets()[..transform_offset_count];
            self.upload_shader_buffer_data_list(
                command_buffer,
                swapchain_index,
                &ShaderBufferDataType::TransformOffsets,
                transform_offsets,
            );
        }
    }

    pub fn create_renderer_data() -> RendererData<'a> {
        RendererData {
            _renderer_context: std::ptr::null(),
            _effect_manager: std::ptr::null(),
            _scene_constants: shader_buffer_data::SceneConstants::default(),
            _view_constants: shader_buffer_data::ViewConstants::default(),
            _debug_render_target: RenderTargetType::BackBuffer,
            _debug_render_target_layer: 0,
            _debug_render_target_miplevel: 0,
            _render_target_data_map: RenderTargetDataMap::new(),
            _height_map_readback_buffers: Vec::new(),
            _shader_buffer_data_map: ShaderBufferDataMap::new(),
            _render_context_bloom: RenderContext_Bloom::default(),
            _render_context_shadow_ao: RenderContext_ShadowAO::default(),
            _render_context_taa: RenderContext_TAA::default(),
            _render_context_hiz: RenderContext_HierarchicalMinZ::default(),
            _render_context_scene_color_downsampling: RenderContext_SceneColorDownSampling::default(),
            _render_context_ssr: RenderContext_TAA_Simple::default(),
            _render_context_ssgi: RenderContext_TAA_Simple::default(),
            _render_context_composite_gbuffer: RenderContext_CompositeGBuffer::default(),
            _render_context_volumetric_fog: RenderContext_VolumetricFog::default(),
            _render_context_point_light_shadow: RenderContext_PointLightShadow::default(),
            _render_context_render_final: RenderContext_RenderFinal::default(),
            _render_context_clear_render_targets: RenderContext_ClearRenderTargets::default(),
            _render_context_light_probe: RenderContext_LightProbe::default(),
            _fft_ocean: FFTOcean::default(),
            _atmosphere: Atmosphere::create_atmosphere(true),
            _render_option: constants::get_engine_config()._current_render_option,
            _csm_cascade_count: constants::get_engine_config()._csm_cascade_count,
            _tone_mapping_mode: constants::get_engine_config()._tone_mapping_mode,
            _color_grading_lut: constants::get_engine_config()._color_grading_lut,
            _exposure: constants::get_engine_config()._exposure,
            _dof_intensity: constants::get_engine_config()._dof_intensity,
            _bloom_intensity: constants::get_engine_config()._bloom_intensity,
            _god_rays_intensity: constants::get_engine_config()._god_rays_intensity,
            _height_fog_intensity: constants::get_engine_config()._height_fog_intensity,
            _motion_blur_intensity: constants::get_engine_config()._motion_blur_intensity,
            _wind_direction: Vector2::new(1.0, 0.0),
            _wind_strength: 0.30,
            _wind_speed: 1.0,
            _wind_time: 0.0,
            _wetness: 0.0,
            _rain_intensity: 0.0,
            _moon_light_color: Vector3::new(0.6, 0.5, 0.85) * 0.2,
            _is_render_scene: true,
            _need_precompute_environment: true,
        }
    }

    pub fn set_moon_light_color(&mut self, color: Vector3<f32>) {
        self._moon_light_color = Vector3::new(color.x.max(0.0), color.y.max(0.0), color.z.max(0.0));
    }

    pub fn get_moon_light_color(&self) -> Vector3<f32> {
        self._moon_light_color
    }

    pub fn set_wind_params(&mut self, direction: Vector2<f32>, strength: f32, speed: f32) {
        let dir_norm = direction.norm();
        self._wind_direction = if dir_norm > 1e-4 {
            direction / dir_norm
        } else {
            Vector2::new(1.0, 0.0)
        };
        self._wind_strength = strength.max(0.0);
        self._wind_speed = speed.max(0.0);
    }

    pub fn get_wind_direction(&self) -> Vector2<f32> {
        self._wind_direction
    }

    pub fn get_wind_strength(&self) -> f32 {
        self._wind_strength
    }

    pub fn get_wind_speed(&self) -> f32 {
        self._wind_speed
    }

    pub fn get_wind_time(&self) -> f32 {
        self._wind_time
    }

    pub fn set_weather_surface_params(&mut self, wetness: f32, rain_intensity: f32) {
        self._wetness = wetness.clamp(0.0, 1.0);
        self._rain_intensity = rain_intensity.clamp(0.0, 1.0);
    }

    pub fn get_wetness(&self) -> f32 {
        self._wetness
    }

    pub fn get_rain_intensity(&self) -> f32 {
        self._rain_intensity
    }

    pub fn get_effect_manager(&self) -> &EffectManager<'a> {
        ptr_as_ref(self._effect_manager)
    }
    pub fn get_effect_manager_mut(&self) -> &mut EffectManager<'a> {
        ptr_as_mut(self._effect_manager)
    }
    pub fn get_renderer_context(&self) -> &RendererContext<'a> {
        ptr_as_ref(self._renderer_context)
    }
    pub fn get_renderer_context_mut(&self) -> &mut RendererContext<'a> {
        ptr_as_mut(self._renderer_context)
    }

    pub fn get_fft_ocean(&self) -> &FFTOcean<'a> {
        &self._fft_ocean
    }
    pub fn get_fft_ocean_mut(&self) -> &mut FFTOcean<'a> {
        ptr_as_mut(&self._fft_ocean)
    }
    pub fn get_atmosphere_mut(&self) -> &mut Atmosphere<'a> {
        ptr_as_mut(&self._atmosphere)
    }
    pub fn get_shader_buffer_data(&self, buffer_data_type: &ShaderBufferDataType) -> &ShaderBufferData<'a> {
        &self._shader_buffer_data_map.get(buffer_data_type).unwrap()
    }

    pub fn next_debug_render_target(&mut self) {
        self._debug_render_target_miplevel = 0;
        let next_enum_value: i32 = self._debug_render_target as i32 + 1;
        const MAX_BOUND: i32 = RenderTargetType::MaxBound as i32;
        self._debug_render_target = if next_enum_value < MAX_BOUND {
            unsafe { std::mem::transmute(next_enum_value) }
        } else {
            unsafe { std::mem::transmute(0) }
        };
        if self._debug_render_target == RenderTargetType::DynamicFontAtlas {
            crate::core::engine_service_locator::get_ui_manager()
                ._font_data
                .borrow()
                .sync_dynamic_font_atlas_render_target(self.get_renderer_context());
        }
        log::info!(
            "Current DebugRenderTarget: {:?} mip({})",
            self._debug_render_target,
            self._debug_render_target_miplevel
        );
    }

    pub fn prev_debug_render_target(&mut self) {
        self._debug_render_target_miplevel = 0;
        let enum_to_int: i32 = self._debug_render_target as i32;
        self._debug_render_target = if 0 == enum_to_int {
            unsafe { std::mem::transmute(RenderTargetType::MaxBound as i32 - 1) }
        } else {
            unsafe { std::mem::transmute(enum_to_int - 1) }
        };
        if self._debug_render_target == RenderTargetType::DynamicFontAtlas {
            crate::core::engine_service_locator::get_ui_manager()
                ._font_data
                .borrow()
                .sync_dynamic_font_atlas_render_target(self.get_renderer_context());
        }
        log::info!(
            "Current DebugRenderTarget: {:?} mip({})",
            self._debug_render_target,
            self._debug_render_target_miplevel
        );
    }

    pub fn next_debug_render_target_miplevel(&mut self) {
        let texture_data: &TextureData = self.get_render_target(self._debug_render_target);
        self._debug_render_target_miplevel = texture_data._image_mip_levels.min(self._debug_render_target_miplevel + 1);
        log::info!(
            "Current DebugRenderTarget: {:?} mip({})",
            self._debug_render_target,
            self._debug_render_target_miplevel
        );
    }

    pub fn prev_debug_render_target_miplevel(&mut self) {
        if 0 < self._debug_render_target_miplevel {
            self._debug_render_target_miplevel -= 1;
        }
        log::info!(
            "Current DebugRenderTarget: {:?} mip({})",
            self._debug_render_target,
            self._debug_render_target_miplevel
        );
    }

    pub fn get_render_target(&self, render_target_type: RenderTargetType) -> &TextureData {
        &self._render_target_data_map.get(&render_target_type).unwrap()
    }

    pub fn get_render_target_memory_usage(&self) -> (usize, usize) {
        let count = self._render_target_data_map.len();
        let total_bytes: usize =
            self._render_target_data_map.values().map(|texture_data| texture_data.get_memory_usage_bytes()).sum();
        (count, total_bytes)
    }

    pub fn get_render_target_memory_bytes(&self, render_target_type: RenderTargetType) -> usize {
        self._render_target_data_map.get(&render_target_type).map(|t| t.get_memory_usage_bytes()).unwrap_or(0)
    }

    pub fn upload_shader_buffer_data<T>(
        &self,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        shader_buffer_data_type: &ShaderBufferDataType,
        upload_data: &T,
    ) {
        let shader_buffer_data = self.get_shader_buffer_data(shader_buffer_data_type);
        self.get_renderer_context().upload_shader_buffer_data(
            command_buffer,
            swapchain_index,
            shader_buffer_data,
            upload_data,
        );
    }

    pub fn upload_shader_buffer_data_list<T: Copy>(
        &self,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        shader_buffer_data_type: &ShaderBufferDataType,
        upload_data: &[T],
    ) {
        let shader_buffer_data = self.get_shader_buffer_data(shader_buffer_data_type);
        self.get_renderer_context().upload_shader_buffer_data_list(
            command_buffer,
            swapchain_index,
            shader_buffer_data,
            upload_data,
        );
    }

    pub fn upload_shader_buffer_data_offset<T>(
        &self,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        shader_buffer_data_type: &ShaderBufferDataType,
        upload_data: &T,
        offset: vk::DeviceSize,
    ) {
        let shader_buffer_data = self.get_shader_buffer_data(shader_buffer_data_type);
        self.get_renderer_context().upload_shader_buffer_data_offset(
            command_buffer,
            swapchain_index,
            shader_buffer_data,
            upload_data,
            offset,
        );
    }

    pub fn upload_shader_buffer_data_list_offset<T: Copy>(
        &self,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        shader_buffer_data_type: &ShaderBufferDataType,
        upload_data: &[T],
        offset: vk::DeviceSize,
    ) {
        let shader_buffer_data = self.get_shader_buffer_data(shader_buffer_data_type);
        self.get_renderer_context().upload_shader_buffer_data_list_offset(
            command_buffer,
            swapchain_index,
            shader_buffer_data,
            upload_data,
            offset,
        );
    }

    pub fn clear_render_targets(
        &self,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        renderer_context: &RendererContext<'a>,
        _quad_geometry_data: &GeometryData,
    ) {
        let engine_resources = get_engine_resources();
        let _label_clear_render_targets = ScopedDebugLabel::create_scoped_cmd_label(
            renderer_context.get_debug_utils(),
            command_buffer,
            "clear_render_targets",
        );
        let material_instance_data = engine_resources.get_material_instance_data("common/clear_render_target").borrow();
        for (_, framebuffers) in self._render_context_clear_render_targets._color_framebuffer_data_list.iter() {
            let default_frame_buffer = &framebuffers[0][0];
            let mut render_pass_pipeline_name = String::from("clear");
            for attachment_format in default_frame_buffer._framebuffer_info._framebuffer_color_attachment_formats.iter()
            {
                render_pass_pipeline_name.push_str(&format!("_{:?}", attachment_format));
            }
            for attachment_format in default_frame_buffer._framebuffer_info._framebuffer_depth_attachment_formats.iter()
            {
                render_pass_pipeline_name.push_str(&format!("_{:?}", attachment_format));
            }
            render_pass_pipeline_name.push_str("/clear");
            let pipeline_binding_data = material_instance_data.get_pipeline_binding_data(&render_pass_pipeline_name);
            for layer in 0..framebuffers.len() {
                for mip_level in 0..framebuffers[layer].len() {
                    renderer_context.begin_render_pass_pipeline(
                        command_buffer,
                        swapchain_index,
                        &pipeline_binding_data.get_render_pass_data().borrow(),
                        &pipeline_binding_data.get_pipeline_data().borrow(),
                        Some(&framebuffers[layer][mip_level]),
                    );
                    renderer_context.end_render_pass(command_buffer);
                }
            }
        }

        // Clear 3D Froxel Volumetric Fog textures directly via vkCmdClearColorImage
        let fog_subresource_range = vk::ImageSubresourceRange {
            aspect_mask: vk::ImageAspectFlags::COLOR,
            base_mip_level: 0,
            level_count: 1,
            base_array_layer: 0,
            layer_count: 1,
        };
        let clear_zero = vk::ClearColorValue {
            float32: [0.0, 0.0, 0.0, 0.0],
        };
        let clear_identity_transmittance = vk::ClearColorValue {
            float32: [0.0, 0.0, 0.0, 1.0],
        };
        unsafe {
            renderer_context.get_device().cmd_clear_color_image(
                command_buffer,
                self.get_render_target(RenderTargetType::VolumetricFogInject)._image,
                vk::ImageLayout::GENERAL,
                &clear_zero,
                &[fog_subresource_range],
            );
            renderer_context.get_device().cmd_clear_color_image(
                command_buffer,
                self.get_render_target(RenderTargetType::VolumetricFogInjectPrev)._image,
                vk::ImageLayout::GENERAL,
                &clear_zero,
                &[fog_subresource_range],
            );
            renderer_context.get_device().cmd_clear_color_image(
                command_buffer,
                self.get_render_target(RenderTargetType::VolumetricFogAccum)._image,
                vk::ImageLayout::GENERAL,
                &clear_identity_transmittance,
                &[fog_subresource_range],
            );
            let point_shadow_range = vk::ImageSubresourceRange {
                aspect_mask: vk::ImageAspectFlags::DEPTH,
                base_mip_level: 0,
                level_count: 1,
                base_array_layer: 0,
                layer_count: 1,
            };
            let clear_depth_zero = vk::ClearDepthStencilValue { depth: 0.0, stencil: 0 };
            renderer_context.get_device().cmd_clear_depth_stencil_image(
                command_buffer,
                self.get_render_target(RenderTargetType::PointLightShadow)._image,
                vk::ImageLayout::GENERAL,
                &clear_depth_zero,
                &[point_shadow_range],
            );
        }
        let clear_barrier = vk::MemoryBarrier::default()
            .src_access_mask(vk::AccessFlags::TRANSFER_WRITE)
            .dst_access_mask(vk::AccessFlags::SHADER_READ | vk::AccessFlags::SHADER_WRITE);
        renderer_context.pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::TRANSFER,
            vk::PipelineStageFlags::COMPUTE_SHADER | vk::PipelineStageFlags::FRAGMENT_SHADER,
            vk::DependencyFlags::empty(),
            &[clear_barrier],
            &[],
            &[],
        );
    }

    pub fn copy_cube_map(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        render_pass_pipeline_data_name: &str,
        mip_level_descriptor_sets: &MipLevels<SwapchainArray<vk::DescriptorSet>>,
        image_width: u32,
        push_constant_data: Option<&PushConstant_BlendCubeMap>,
    ) {
        let engine_resources = get_engine_resources();
        let copy_cube_map_material_instance =
            engine_resources.get_material_instance_data("common/copy_cube_map").borrow();
        let pipeline_binding_data =
            copy_cube_map_material_instance.get_pipeline_binding_data(render_pass_pipeline_data_name);
        let pipeline_data = pipeline_binding_data.get_pipeline_data().borrow();
        renderer_context.begin_compute_pipeline(command_buffer, &pipeline_data);
        let mip_levels = mip_level_descriptor_sets.len();
        for mip_level in 0..mip_levels {
            if let Some(push_constant_data) = push_constant_data {
                renderer_context.upload_push_constant_data(command_buffer, &pipeline_data, push_constant_data);
            }
            let descriptor_sets = Some(&mip_level_descriptor_sets[mip_level]);
            renderer_context.bind_descriptor_sets(
                command_buffer,
                swapchain_index,
                pipeline_binding_data,
                descriptor_sets,
            );
            let dispatch_count: u32 = (image_width >> mip_level).max(1).div_ceil(constants::COMPUTE_WORKGROUP_SIZE_2D);
            renderer_context.dispatch_compute_pipeline(command_buffer, dispatch_count, dispatch_count, 1);
        }
    }

    pub fn convolve_cube_map_irradiance(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        convolve_descriptor_sets: &MipLevels<SwapchainArray<vk::DescriptorSet>>,
        image_width: u32,
    ) {
        let memory_barrier = vk::MemoryBarrier::default()
            .src_access_mask(vk::AccessFlags::SHADER_WRITE)
            .dst_access_mask(vk::AccessFlags::SHADER_READ);
        renderer_context.pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::DependencyFlags::empty(),
            &[memory_barrier],
            &[],
            &[],
        );

        let engine_resources = get_engine_resources();
        let copy_cube_map_material_instance =
            engine_resources.get_material_instance_data("common/copy_cube_map").borrow();
        let pipeline_binding_data =
            copy_cube_map_material_instance.get_pipeline_binding_data("copy_cube_map/convolve_irradiance");
        let pipeline_data = pipeline_binding_data.get_pipeline_data().borrow();
        renderer_context.begin_compute_pipeline(command_buffer, &pipeline_data);

        for (index, descriptor_sets) in convolve_descriptor_sets.iter().enumerate() {
            let dst_mip = RenderContext_LightProbe::IRRADIANCE_DST_MIP_START + index as u32;
            renderer_context.bind_descriptor_sets(
                command_buffer,
                swapchain_index,
                pipeline_binding_data,
                Some(descriptor_sets),
            );
            let dispatch_count: u32 = (image_width >> dst_mip).max(1).div_ceil(constants::COMPUTE_WORKGROUP_SIZE_2D);
            renderer_context.dispatch_compute_pipeline(command_buffer, dispatch_count, dispatch_count, 1);
        }

        renderer_context.pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::DependencyFlags::empty(),
            &[memory_barrier],
            &[],
            &[],
        );
    }

    pub fn prefilter_cube_map_specular(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        prefilter_descriptor_sets: &MipLevels<SwapchainArray<vk::DescriptorSet>>,
        image_width: u32,
    ) {
        let memory_barrier = vk::MemoryBarrier::default()
            .src_access_mask(vk::AccessFlags::SHADER_WRITE)
            .dst_access_mask(vk::AccessFlags::SHADER_READ);
        renderer_context.pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::DependencyFlags::empty(),
            &[memory_barrier],
            &[],
            &[],
        );

        let engine_resources = get_engine_resources();
        let copy_cube_map_material_instance =
            engine_resources.get_material_instance_data("common/copy_cube_map").borrow();
        let pipeline_binding_data =
            copy_cube_map_material_instance.get_pipeline_binding_data("copy_cube_map/prefilter_specular");
        let pipeline_data = pipeline_binding_data.get_pipeline_data().borrow();
        renderer_context.begin_compute_pipeline(command_buffer, &pipeline_data);

        let max_spec_mip = (RenderContext_LightProbe::PREFILTER_SPECULAR_MIP_END - 1).max(1) as f32;
        for (index, descriptor_sets) in prefilter_descriptor_sets.iter().enumerate() {
            let dst_mip = RenderContext_LightProbe::PREFILTER_SPECULAR_MIP_START + index as u32;
            let roughness = (dst_mip as f32 / max_spec_mip).clamp(0.05, 1.0);
            let push_constant = PushConstant_BlendCubeMap {
                _blend_ratio: roughness,
                ..Default::default()
            };
            renderer_context.upload_push_constant_data(command_buffer, &pipeline_data, &push_constant);
            renderer_context.bind_descriptor_sets(
                command_buffer,
                swapchain_index,
                pipeline_binding_data,
                Some(descriptor_sets),
            );
            let dispatch_count: u32 = (image_width >> dst_mip).max(1).div_ceil(constants::COMPUTE_WORKGROUP_SIZE_2D);
            renderer_context.dispatch_compute_pipeline(command_buffer, dispatch_count, dispatch_count, 1);
        }

        renderer_context.pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::DependencyFlags::empty(),
            &[memory_barrier],
            &[],
            &[],
        );
    }

    pub fn reset_render_light_probe_time(&mut self) {
        self._render_context_light_probe.reset_light_probe_data()
    }

    pub fn render_light_probe(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        quad_geometry_data: &GeometryData,
        scene_manager: &SceneManager,
        main_camera: &CameraObjectData,
        capture_height_map: &CaptureHeightMap<'a>,
        static_render_elements: &Vec<RenderElementData>,
    ) {
        let engine_resources = get_engine_resources();
        let material_instance_data =
            engine_resources.get_material_instance_data("precomputed_atmosphere/precomputed_atmosphere").borrow();
        let render_atmosphere_pipeline_binding_data =
            material_instance_data.get_pipeline_binding_data("render_atmosphere/default");
        let composite_atmosphere_pipeline_binding_data =
            material_instance_data.get_pipeline_binding_data("composite_atmosphere/default");
        let downsampling_material_instance =
            engine_resources.get_material_instance_data("common/downsampling").borrow();
        let downsampling_pipeline_binding_data = downsampling_material_instance.get_default_pipeline_binding_data();
        let mut light_probe_view_constants = shader_buffer_data::ViewConstants::default();
        let light_probe_view_constant_types = [
            ShaderBufferDataType::LightProbeViewConstants0,
            ShaderBufferDataType::LightProbeViewConstants1,
            ShaderBufferDataType::LightProbeViewConstants2,
            ShaderBufferDataType::LightProbeViewConstants3,
            ShaderBufferDataType::LightProbeViewConstants4,
            ShaderBufferDataType::LightProbeViewConstants5,
        ];
        let render_atmosphere_push_constants = PushConstant_PrecomputedAtmosphere {
            _render_light_probe_mode: 1,
            ..Default::default()
        };
        let main_camera_position = main_camera._transform_object.get_position();

        // copy only_sky to only_sky_prev
        self.copy_cube_map(
            renderer_context,
            command_buffer,
            swapchain_index,
            "copy_cube_map/copy",
            &self._render_context_light_probe._only_sky_copy_descriptor_sets,
            constants::LIGHT_PROBE_SIZE,
            None,
        );

        // render atmosphere, inscatter
        for layer_index in 0..constants::CUBE_LAYER_COUNT {
            let mut light_probe_camera = scene_manager.get_light_probe_camera(layer_index).borrow_mut();
            light_probe_camera._transform_object.set_position(main_camera_position);
            light_probe_camera.update_camera_object_data();
            light_probe_view_constants.update_view_constants(&light_probe_camera, capture_height_map);
            self.upload_shader_buffer_data(
                command_buffer,
                swapchain_index,
                &light_probe_view_constant_types[layer_index].clone(),
                &light_probe_view_constants,
            );

            // render atmosphere
            let atm_quality_tier = Atmosphere::get_effective_atmosphere_quality_tier(
                constants::get_render_quality_level(),
                self._fft_ocean.get_ocean_quality(),
            );
            let atm_spec_key = Atmosphere::compute_atmosphere_specialization_key(self._render_option, atm_quality_tier);
            renderer_context.render_render_pass_pipeline_specialized(
                command_buffer,
                swapchain_index,
                render_atmosphere_pipeline_binding_data,
                quad_geometry_data,
                Some(&self._render_context_light_probe._render_atmosphere_framebuffer_data_list[layer_index]),
                Some(&self._render_context_light_probe._render_atmosphere_descriptor_sets[layer_index]),
                Some(&render_atmosphere_push_constants),
                atm_spec_key,
            );

            // composite atmosphere for only sky
            renderer_context.render_render_pass_pipeline(
                command_buffer,
                swapchain_index,
                composite_atmosphere_pipeline_binding_data,
                quad_geometry_data,
                Some(
                    &self._render_context_light_probe._composite_atmosphere_framebuffer_data_list_only_sky[layer_index],
                ),
                Some(&self._render_context_light_probe._composite_atmosphere_descriptor_sets[layer_index]),
                Some(&render_atmosphere_push_constants),
            );

            // Ensure mip 0 color attachment write completes before compute downsampling reads it
            let graphics_to_compute_barrier = vk::MemoryBarrier::default()
                .src_access_mask(vk::AccessFlags::COLOR_ATTACHMENT_WRITE)
                .dst_access_mask(vk::AccessFlags::SHADER_READ);
            renderer_context.pipeline_barrier(
                command_buffer,
                vk::PipelineStageFlags::COLOR_ATTACHMENT_OUTPUT,
                vk::PipelineStageFlags::COMPUTE_SHADER,
                vk::DependencyFlags::empty(),
                &[graphics_to_compute_barrier],
                &[],
                &[],
            );

            // downsampling for only sky (specular mips 0..IRRADIANCE_DST_MIP_START)
            renderer_context.begin_compute_pipeline(
                command_buffer,
                &downsampling_pipeline_binding_data.get_pipeline_data().borrow(),
            );
            let mip_level_descriptor_sets =
                &self._render_context_light_probe._only_sky_downsampling_descriptor_sets[layer_index];
            let specular_mip_count =
                (RenderContext_LightProbe::IRRADIANCE_DST_MIP_START as usize - 1).min(mip_level_descriptor_sets.len());
            for mip_level in 0..specular_mip_count {
                let descriptor_sets = Some(&mip_level_descriptor_sets[mip_level]);
                renderer_context.bind_descriptor_sets(
                    command_buffer,
                    swapchain_index,
                    downsampling_pipeline_binding_data,
                    descriptor_sets,
                );
                let dispatch_count = (constants::LIGHT_PROBE_SIZE >> (mip_level + 1))
                    .max(1)
                    .div_ceil(constants::COMPUTE_WORKGROUP_SIZE_2D);
                renderer_context.dispatch_compute_pipeline(command_buffer, dispatch_count, dispatch_count, 1);
                let memory_barrier = vk::MemoryBarrier::default()
                    .src_access_mask(vk::AccessFlags::SHADER_WRITE)
                    .dst_access_mask(vk::AccessFlags::SHADER_READ);
                renderer_context.pipeline_barrier(
                    command_buffer,
                    vk::PipelineStageFlags::COMPUTE_SHADER,
                    vk::PipelineStageFlags::COMPUTE_SHADER,
                    vk::DependencyFlags::empty(),
                    &[memory_barrier],
                    &[],
                    &[],
                );
            }
        }

        // convolve cosine-weighted diffuse irradiance for only sky
        self.convolve_cube_map_irradiance(
            renderer_context,
            command_buffer,
            swapchain_index,
            &self._render_context_light_probe._only_sky_convolve_irradiance_descriptor_sets,
            constants::LIGHT_PROBE_SIZE,
        );

        // prefilter GGX specular mip chain for only sky
        self.prefilter_cube_map_specular(
            renderer_context,
            command_buffer,
            swapchain_index,
            &self._render_context_light_probe._only_sky_prefilter_specular_descriptor_sets,
            constants::LIGHT_PROBE_SIZE,
        );

        // render static object for light probe
        if constants::RENDER_OBJECT_FOR_LIGHT_PROBE {
            // copy light_probe_forward to light_probe_forward_prev
            self.copy_cube_map(
                renderer_context,
                command_buffer,
                swapchain_index,
                "copy_cube_map/copy",
                &self._render_context_light_probe._light_probe_forward_copy_descriptor_sets,
                constants::LIGHT_PROBE_SIZE,
                None,
            );

            for layer_index in 0..constants::CUBE_LAYER_COUNT {
                // clear light probe depth
                const CLEAR_LIGHT_PROBE_PIPELINES: [&str; 6] = [
                    "clear_light_probe_depth_0/clear",
                    "clear_light_probe_depth_1/clear",
                    "clear_light_probe_depth_2/clear",
                    "clear_light_probe_depth_3/clear",
                    "clear_light_probe_depth_4/clear",
                    "clear_light_probe_depth_5/clear",
                ];
                renderer_context.render_material_instance(
                    command_buffer,
                    swapchain_index,
                    "common/clear_framebuffer",
                    CLEAR_LIGHT_PROBE_PIPELINES[layer_index],
                    &quad_geometry_data,
                    None,
                    None,
                    None,
                );

                // composite atmosphere
                renderer_context.render_render_pass_pipeline(
                    command_buffer,
                    swapchain_index,
                    composite_atmosphere_pipeline_binding_data,
                    quad_geometry_data,
                    Some(&self._render_context_light_probe._composite_atmosphere_framebuffer_data_list[layer_index]),
                    Some(&self._render_context_light_probe._composite_atmosphere_descriptor_sets[layer_index]),
                    Some(&render_atmosphere_push_constants),
                );

                // render forward for light probe
                self.render_solid_object(
                    renderer_context,
                    command_buffer,
                    swapchain_index,
                    render_forward_for_light_probe::get_render_pass_name(RenderObjectType::Static, layer_index as u32),
                    static_render_elements,
                );

                // downsampling light probe (specular mips 0..IRRADIANCE_DST_MIP_START)
                renderer_context.begin_compute_pipeline(
                    command_buffer,
                    &downsampling_pipeline_binding_data.get_pipeline_data().borrow(),
                );
                let mip_level_descriptor_sets =
                    &self._render_context_light_probe._light_probe_downsampling_descriptor_sets[layer_index];
                let specular_mip_count = (RenderContext_LightProbe::IRRADIANCE_DST_MIP_START as usize - 1)
                    .min(mip_level_descriptor_sets.len());
                for mip_level in 0..specular_mip_count {
                    let descriptor_sets = Some(&mip_level_descriptor_sets[mip_level]);
                    renderer_context.bind_descriptor_sets(
                        command_buffer,
                        swapchain_index,
                        downsampling_pipeline_binding_data,
                        descriptor_sets,
                    );
                    let dispatch_count = (constants::LIGHT_PROBE_SIZE >> (mip_level + 1))
                        .max(1)
                        .div_ceil(constants::COMPUTE_WORKGROUP_SIZE_2D);
                    renderer_context.dispatch_compute_pipeline(command_buffer, dispatch_count, dispatch_count, 1);
                    let memory_barrier = vk::MemoryBarrier::default()
                        .src_access_mask(vk::AccessFlags::SHADER_WRITE)
                        .dst_access_mask(vk::AccessFlags::SHADER_READ);
                    renderer_context.pipeline_barrier(
                        command_buffer,
                        vk::PipelineStageFlags::COMPUTE_SHADER,
                        vk::PipelineStageFlags::COMPUTE_SHADER,
                        vk::DependencyFlags::empty(),
                        &[memory_barrier],
                        &[],
                        &[],
                    );
                }
            }

            // convolve cosine-weighted diffuse irradiance for forward light probe
            self.convolve_cube_map_irradiance(
                renderer_context,
                command_buffer,
                swapchain_index,
                &self._render_context_light_probe._light_probe_forward_convolve_irradiance_descriptor_sets,
                constants::LIGHT_PROBE_SIZE,
            );

            // prefilter GGX specular mip chain for forward light probe
            self.prefilter_cube_map_specular(
                renderer_context,
                command_buffer,
                swapchain_index,
                &self._render_context_light_probe._light_probe_forward_prefilter_specular_descriptor_sets,
                constants::LIGHT_PROBE_SIZE,
            );
        }
    }

    pub fn render_solid_object(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        render_pass_name: &str,
        render_elements: &Vec<RenderElementData>,
    ) {
        self.render_solid_object_with_viewport(
            renderer_context,
            command_buffer,
            swapchain_index,
            render_pass_name,
            render_elements,
            None,
            None,
            false,
            None,
        );
    }

    pub fn render_solid_object_with_viewport(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        render_pass_name: &str,
        render_elements: &Vec<RenderElementData>,
        custom_viewport_scissor: Option<(vk::Viewport, vk::Rect2D)>,
        custom_framebuffer: Option<&crate::vulkan_context::framebuffer::FramebufferData<'a>>,
        use_dpsm_pipeline: bool,
        cull_volume: Option<ShadowCullVolume>,
    ) {
        if 0 == render_elements.len() {
            return;
        }

        let _label_render_solid_object = ScopedDebugLabel::create_scoped_cmd_label(
            renderer_context.get_debug_utils(),
            command_buffer,
            render_pass_name,
        );

        unsafe {
            let mut prev_render_pass: vk::RenderPass = vk::RenderPass::null();
            let mut prev_pipeline_data: *const PipelineData = std::ptr::null();
            let mut prev_pipeline_binding_data: *const PipelineBindingData = std::ptr::null();
            for render_element in render_elements.iter() {
                if let Some(volume) = cull_volume {
                    let visible = match volume {
                        ShadowCullVolume::OrthoViewProjection(ref vp) => {
                            render_element._bounding_box.intersects_ortho_view_projection(vp)
                        }
                        ShadowCullVolume::Sphere(ref center, radius) => {
                            render_element._bounding_box.intersects_sphere(center, radius)
                        }
                    };
                    if !visible {
                        continue;
                    }
                }
                let material_instance = render_element._material_instance_data.borrow();
                let render_pass_pipeline_data_names =
                    material_instance.get_render_pass_pipeline_data_names(render_pass_name);
                for render_pass_pipeline_data_name in render_pass_pipeline_data_names.iter() {
                    let pipeline_binding_data: *const PipelineBindingData =
                        material_instance.get_pipeline_binding_data(&render_pass_pipeline_data_name);
                    let render_pass_data = &(*pipeline_binding_data).get_render_pass_data().borrow();
                    let pipeline_data = (*pipeline_binding_data).get_pipeline_data();
                    let pipeline_data_ptr: *const PipelineData = pipeline_data.as_ptr();
                    let pipeline_data: &PipelineData = &pipeline_data.borrow();

                    if prev_pipeline_data != pipeline_data_ptr {
                        let pipeline_override =
                            if use_dpsm_pipeline && pipeline_data._dpsm_pipeline != vk::Pipeline::null() {
                                Some(pipeline_data._dpsm_pipeline)
                            } else {
                                None
                            };
                        if prev_render_pass != render_pass_data._render_pass {
                            if prev_render_pass != vk::RenderPass::null() {
                                renderer_context.end_render_pass(command_buffer);
                            }
                            renderer_context.begin_render_pass_pipeline_with_override(
                                command_buffer,
                                swapchain_index,
                                render_pass_data,
                                pipeline_data,
                                custom_framebuffer,
                                pipeline_override,
                            );
                            if let Some((viewport, scissor)) = custom_viewport_scissor {
                                renderer_context.set_viewport_and_scissor(command_buffer, viewport, scissor);
                            }
                            prev_render_pass = render_pass_data._render_pass;
                        } else {
                            renderer_context.bind_graphics_pipeline_only(
                                command_buffer,
                                render_pass_data,
                                pipeline_data,
                                custom_framebuffer,
                                custom_viewport_scissor,
                                pipeline_override,
                            );
                        }
                        prev_pipeline_data = pipeline_data_ptr;
                        prev_pipeline_binding_data = std::ptr::null();
                    }

                    if prev_pipeline_binding_data != pipeline_binding_data {
                        prev_pipeline_binding_data = pipeline_binding_data;
                        renderer_context.bind_descriptor_sets(
                            command_buffer,
                            swapchain_index,
                            &(*pipeline_binding_data),
                            None,
                        );
                    }

                    // upload push constants
                    for push_constant_data in render_element._push_constant_data_list.iter() {
                        renderer_context.upload_push_constant_data(
                            command_buffer,
                            pipeline_data,
                            push_constant_data._push_constant.as_ref(),
                        );
                    }

                    renderer_context.draw_elements_instanced(
                        command_buffer,
                        &render_element._geometry_data.borrow(),
                        &[],
                        render_element._num_render_instances,
                    )
                }
            }
            if prev_render_pass != vk::RenderPass::null() {
                renderer_context.end_render_pass(command_buffer);
            }
        }
    }

    pub fn render_dpsm_shadow_objects(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        render_pass_name: &str,
        render_elements: &[RenderElementData],
        custom_framebuffer: &crate::vulkan_context::framebuffer::FramebufferData<'a>,
        point_lights: &[crate::scene::light::PointLightData],
        tile_w: u32,
        tile_h: u32,
    ) {
        let dpsm_light_count = point_lights.len().min(constants::MAX_SHADOW_POINT_LIGHTS);
        if render_elements.is_empty() || dpsm_light_count == 0 {
            return;
        }

        let _label_render_dpsm = ScopedDebugLabel::create_scoped_cmd_label(
            renderer_context.get_debug_utils(),
            command_buffer,
            render_pass_name,
        );

        let mut view_rects = [(vk::Viewport::default(), vk::Rect2D::default()); constants::MAX_SHADOW_POINT_LIGHTS * 2];
        for light_idx in 0..dpsm_light_count {
            for hemi in 0..2usize {
                let view_idx = light_idx * 2 + hemi;
                view_rects[view_idx] = (
                    vk::Viewport {
                        x: (light_idx as u32 * tile_w) as f32,
                        y: (hemi as u32 * tile_h) as f32,
                        width: tile_w as f32,
                        height: tile_h as f32,
                        min_depth: 0.0,
                        max_depth: 1.0,
                    },
                    vk::Rect2D {
                        offset: vk::Offset2D {
                            x: (light_idx as u32 * tile_w) as i32,
                            y: (hemi as u32 * tile_h) as i32,
                        },
                        extent: vk::Extent2D {
                            width: tile_w,
                            height: tile_h,
                        },
                    },
                );
            }
        }

        unsafe {
            let mut prev_render_pass: vk::RenderPass = vk::RenderPass::null();
            let mut prev_pipeline_data: *const PipelineData = std::ptr::null();
            let mut prev_pipeline_binding_data: *const PipelineBindingData = std::ptr::null();
            let mut active_view_idx: usize = usize::MAX;

            for render_element in render_elements.iter() {
                let mut light_mask: u32 = 0;
                for (light_idx, pl) in point_lights[..dpsm_light_count].iter().enumerate() {
                    if render_element._bounding_box.intersects_sphere(&pl._light_position, pl._radius.max(0.1)) {
                        light_mask |= 1u32 << light_idx;
                    }
                }
                if light_mask == 0 {
                    continue;
                }

                let material_instance = render_element._material_instance_data.borrow();
                let render_pass_pipeline_data_names =
                    material_instance.get_render_pass_pipeline_data_names(render_pass_name);
                let geometry_data = render_element._geometry_data.borrow();
                for render_pass_pipeline_data_name in render_pass_pipeline_data_names.iter() {
                    let pipeline_binding_data: *const PipelineBindingData =
                        material_instance.get_pipeline_binding_data(render_pass_pipeline_data_name);
                    let render_pass_data = &(*pipeline_binding_data).get_render_pass_data().borrow();
                    let pipeline_data = (*pipeline_binding_data).get_pipeline_data();
                    let pipeline_data_ptr: *const PipelineData = pipeline_data.as_ptr();
                    let pipeline_data: &PipelineData = &pipeline_data.borrow();

                    if prev_pipeline_data != pipeline_data_ptr {
                        let pipeline_override = if pipeline_data._dpsm_pipeline != vk::Pipeline::null() {
                            Some(pipeline_data._dpsm_pipeline)
                        } else {
                            None
                        };
                        if prev_render_pass != render_pass_data._render_pass {
                            if prev_render_pass != vk::RenderPass::null() {
                                renderer_context.end_render_pass(command_buffer);
                            }
                            renderer_context.begin_render_pass_pipeline_with_override(
                                command_buffer,
                                swapchain_index,
                                render_pass_data,
                                pipeline_data,
                                Some(custom_framebuffer),
                                pipeline_override,
                            );
                            prev_render_pass = render_pass_data._render_pass;
                        } else {
                            renderer_context.bind_graphics_pipeline_only(
                                command_buffer,
                                render_pass_data,
                                pipeline_data,
                                Some(custom_framebuffer),
                                None,
                                pipeline_override,
                            );
                        }
                        prev_pipeline_data = pipeline_data_ptr;
                        prev_pipeline_binding_data = std::ptr::null();
                        active_view_idx = usize::MAX;
                    }

                    if prev_pipeline_binding_data != pipeline_binding_data {
                        prev_pipeline_binding_data = pipeline_binding_data;
                        renderer_context.bind_descriptor_sets(
                            command_buffer,
                            swapchain_index,
                            &(*pipeline_binding_data),
                            None,
                        );
                    }

                    // Upload any secondary push constants once per element; pack DPSM view into base _bone_count
                    for push_constant_data in render_element._push_constant_data_list.iter().skip(1) {
                        renderer_context.upload_push_constant_data(
                            command_buffer,
                            pipeline_data,
                            push_constant_data._push_constant.as_ref(),
                        );
                    }

                    let base_pc_bytes =
                        render_element._push_constant_data_list.first().map(|pc| pc._push_constant.convert_to_bytes());
                    let orig_bone_count = base_pc_bytes
                        .filter(|bytes| bytes.len() >= DPSM_BONE_COUNT_OFFSET + 4)
                        .map(|bytes| {
                            u32::from_ne_bytes([
                                bytes[DPSM_BONE_COUNT_OFFSET],
                                bytes[DPSM_BONE_COUNT_OFFSET + 1],
                                bytes[DPSM_BONE_COUNT_OFFSET + 2],
                                bytes[DPSM_BONE_COUNT_OFFSET + 3],
                            ])
                        })
                        .unwrap_or(0);
                    let mut uploaded_full_base_pc = false;

                    for light_idx in 0..dpsm_light_count {
                        if (light_mask & (1u32 << light_idx)) == 0 {
                            continue;
                        }
                        for hemi in 0..2usize {
                            let view_idx = light_idx * 2 + hemi;
                            if active_view_idx != view_idx {
                                let (viewport, scissor) = view_rects[view_idx];
                                renderer_context.set_viewport_and_scissor(command_buffer, viewport, scissor);
                                active_view_idx = view_idx;
                            }

                            if let Some(raw_bytes) = base_pc_bytes {
                                let packed_bone_count =
                                    pack_dpsm_view_into_bone_count(orig_bone_count, light_idx as u32, hemi as u32);
                                if !uploaded_full_base_pc {
                                    if raw_bytes.len() >= DPSM_BONE_COUNT_OFFSET + 4 && raw_bytes.len() <= 256 {
                                        let mut patched = [0u8; 256];
                                        patched[..raw_bytes.len()].copy_from_slice(raw_bytes);
                                        patched[DPSM_BONE_COUNT_OFFSET..DPSM_BONE_COUNT_OFFSET + 4]
                                            .copy_from_slice(&packed_bone_count.to_ne_bytes());
                                        renderer_context.upload_push_constant_bytes(
                                            command_buffer,
                                            pipeline_data,
                                            0,
                                            &patched[..raw_bytes.len()],
                                        );
                                    } else {
                                        renderer_context.upload_push_constant_bytes(
                                            command_buffer,
                                            pipeline_data,
                                            0,
                                            raw_bytes,
                                        );
                                        if raw_bytes.len() >= DPSM_BONE_COUNT_OFFSET + 4 {
                                            renderer_context.upload_push_constant_bytes(
                                                command_buffer,
                                                pipeline_data,
                                                DPSM_BONE_COUNT_OFFSET as u32,
                                                &packed_bone_count.to_ne_bytes(),
                                            );
                                        }
                                    }
                                    uploaded_full_base_pc = true;
                                } else if raw_bytes.len() >= DPSM_BONE_COUNT_OFFSET + 4 {
                                    renderer_context.upload_push_constant_bytes(
                                        command_buffer,
                                        pipeline_data,
                                        DPSM_BONE_COUNT_OFFSET as u32,
                                        &packed_bone_count.to_ne_bytes(),
                                    );
                                }
                            }

                            renderer_context.draw_elements_instanced(
                                command_buffer,
                                &geometry_data,
                                &[],
                                render_element._num_render_instances,
                            );
                        }
                    }
                }
            }
            if prev_render_pass != vk::RenderPass::null() {
                renderer_context.end_render_pass(command_buffer);
            }
        }
    }

    // TEST_CODE
    fn render_ray_tracing(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
    ) {
        let engine_resources = get_engine_resources();
        // image barrier
        let scene_color = self.get_render_target(RenderTargetType::PostProcessedColor);
        let range = vk::ImageSubresourceRange {
            aspect_mask: vk::ImageAspectFlags::COLOR,
            base_mip_level: 0,
            level_count: 1,
            base_array_layer: 0,
            layer_count: 1,
        };
        let barrier = vk::ImageMemoryBarrier::default()
            .src_access_mask(vk::AccessFlags::empty())
            .dst_access_mask(vk::AccessFlags::SHADER_WRITE)
            .old_layout(vk::ImageLayout::UNDEFINED)
            .new_layout(vk::ImageLayout::GENERAL)
            .image(scene_color._image)
            .subresource_range(range);

        renderer_context.pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::ALL_COMMANDS,
            vk::PipelineStageFlags::ALL_COMMANDS,
            vk::DependencyFlags::empty(),
            &[],
            &[],
            &[barrier],
        );

        let ray_tracing_properties = renderer_context.get_ray_tracing_properties();
        let material_instance = engine_resources.get_material_instance_data("ray_tracing/ray_tracing").borrow();
        let pipeline_binding_data = material_instance.get_default_pipeline_binding_data();
        let pipeline_data = &pipeline_binding_data.get_pipeline_data().borrow();

        if let Some(ref shader_binding_table) = pipeline_data._shader_binding_table {
            let handle_size = ray_tracing_properties.shader_group_handle_size as u64;
            //let handle_size = ray_tracing_properties.shader_group_base_alignment as u64;

            // |[ raygen shader ]|[ hit shader  ]|[ miss shader ]|
            // |                 |               |               |
            // | 0               | 1             | 2             | 3

            let sbt_raygen_buffer = shader_binding_table._buffer;
            let sbt_raygen_offset = 0;

            let sbt_miss_buffer = shader_binding_table._buffer;
            let sbt_miss_offset = 2 * handle_size;
            let sbt_miss_stride = handle_size;

            let sbt_hit_buffer = shader_binding_table._buffer;
            let sbt_hit_offset = 1 * handle_size;
            let sbt_hit_stride = handle_size;

            let sbt_call_buffer = vk::Buffer::null();
            let sbt_call_offset = 0;
            let sbt_call_stride = 0;

            assert_eq!(
                vk::PipelineBindPoint::RAY_TRACING_NV,
                pipeline_binding_data.get_pipeline_bind_point(),
                "diff PipelineBindPoint"
            );

            unsafe {
                renderer_context._device.cmd_bind_pipeline(
                    command_buffer,
                    pipeline_binding_data.get_pipeline_bind_point(),
                    pipeline_data._pipeline,
                );

                renderer_context.bind_descriptor_sets(command_buffer, swapchain_index, pipeline_binding_data, None);

                renderer_context._ray_tracing.cmd_trace_rays(
                    command_buffer,
                    sbt_raygen_buffer,
                    sbt_raygen_offset,
                    sbt_miss_buffer,
                    sbt_miss_offset,
                    sbt_miss_stride,
                    sbt_hit_buffer,
                    sbt_hit_offset,
                    sbt_hit_stride,
                    sbt_call_buffer,
                    sbt_call_offset,
                    sbt_call_stride,
                    scene_color._image_width,
                    scene_color._image_height,
                    1,
                )
            }
        }
    }

    pub fn render_translucent(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        static_translucent_elements: &Vec<RenderElementData>,
        skeletal_translucent_elements: &Vec<RenderElementData>,
    ) {
        self.render_solid_object(
            renderer_context,
            command_buffer,
            swapchain_index,
            render_forward::get_render_pass_name(RenderObjectType::Static),
            static_translucent_elements,
        );
        self.render_solid_object(
            renderer_context,
            command_buffer,
            swapchain_index,
            render_forward::get_render_pass_name(RenderObjectType::Skeletal),
            skeletal_translucent_elements,
        );
        get_effect_manager().render_effects(command_buffer, swapchain_index, self);
    }

    pub fn render_bound_box(
        &self,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        renderer_context: &RendererContext<'a>,
        geometry_data: &GeometryData,
        bound_box_matrices: &Vec<BoundBoxInstanceData>,
    ) {
        let engine_resources = get_engine_resources();
        let instance_count = constants::MAX_BOUND_BOX_INSTANCE_COUNT.min(bound_box_matrices.len()) as u32;
        if 0 < instance_count {
            let material_instance_data =
                engine_resources.get_material_instance_data("common/render_bound_box").borrow();
            let pipeline_binding_data = material_instance_data.get_default_pipeline_binding_data();
            let descriptor_sets = Some(&pipeline_binding_data._descriptor_sets);

            // upload storage buffer
            renderer_context.upload_shader_buffer_data_list(
                command_buffer,
                swapchain_index,
                renderer_context.get_shader_buffer_data_from_str("BoundBoxInstanceDataBuffer"),
                &bound_box_matrices[..instance_count as usize],
            );

            // render
            renderer_context.render_render_pass_pipeline_instanced(
                command_buffer,
                swapchain_index,
                pipeline_binding_data,
                geometry_data,
                &[],
                instance_count,
                None,
                descriptor_sets,
                None,
            );
        }
    }

    pub fn render_taa(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        quad_geometry_data: &GeometryData,
    ) {
        // render_taa
        let _label_render_taa =
            ScopedDebugLabel::create_scoped_cmd_label(renderer_context.get_debug_utils(), command_buffer, "render_taa");
        renderer_context.render_material_instance(
            command_buffer,
            swapchain_index,
            "common/render_taa",
            DEFAULT_PIPELINE,
            &quad_geometry_data,
            None,
            None,
            None,
        );

        // copy PostProcessedColor -> TAAResolve
        let framebuffer = Some(&self._render_context_taa._taa_resolve_framebuffer_data);
        let descriptor_sets = Some(&self._render_context_taa._taa_descriptor_sets);
        let push_constants = PushConstant_RenderCopy::default();
        renderer_context.render_material_instance(
            command_buffer,
            swapchain_index,
            "common/render_copy",
            DEFAULT_PIPELINE,
            quad_geometry_data,
            framebuffer,
            descriptor_sets,
            Some(&push_constants),
        );
    }

    pub fn render_bloom(
        &self,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        quad_geometry_data: &GeometryData,
        renderer_context: &RendererContext<'a>,
    ) {
        let engine_resources = get_engine_resources();
        let _label_render_bloom = ScopedDebugLabel::create_scoped_cmd_label(
            renderer_context.get_debug_utils(),
            command_buffer,
            "render_bloom",
        );
        // render_bloom_highlight
        let render_bloom_material_instance_data =
            engine_resources.get_material_instance_data("common/render_bloom").borrow();
        let pipeline_binding_data =
            render_bloom_material_instance_data.get_pipeline_binding_data("render_bloom/render_bloom_highlight");
        renderer_context.render_render_pass_pipeline(
            command_buffer,
            swapchain_index,
            pipeline_binding_data,
            quad_geometry_data,
            None,
            None,
            Some(&self._render_context_bloom._bloom_push_constants),
        );

        // render_bloom_downsampling
        let pipeline_binding_data =
            render_bloom_material_instance_data.get_pipeline_binding_data("render_bloom/render_bloom_downsampling");
        let framebuffer_count = self._render_context_bloom._bloom_downsample_framebuffer_data_list.len();
        for i in 0..framebuffer_count {
            renderer_context.render_render_pass_pipeline(
                command_buffer,
                swapchain_index,
                pipeline_binding_data,
                quad_geometry_data,
                Some(&self._render_context_bloom._bloom_downsample_framebuffer_data_list[i]),
                Some(&self._render_context_bloom._bloom_downsample_descriptor_sets[i]),
                None,
            );
        }

        // render_gaussian_blur
        let render_gaussian_blur_material_instance_data =
            engine_resources.get_material_instance_data("common/render_gaussian_blur").borrow();
        let pipeline_binding_data = render_gaussian_blur_material_instance_data.get_default_pipeline_binding_data();
        let framebuffer_count = self._render_context_bloom._bloom_temp_framebuffer_data_list.len();
        for i in 0..framebuffer_count {
            renderer_context.render_render_pass_pipeline(
                command_buffer,
                swapchain_index,
                pipeline_binding_data,
                quad_geometry_data,
                Some(&self._render_context_bloom._bloom_temp_framebuffer_data_list[i]),
                Some(&self._render_context_bloom._bloom_temp_descriptor_sets[i]),
                Some(&PushConstant_GaussianBlur {
                    _blur_scale: if 0 == (i % 2) {
                        Vector2::new(1.0, 0.0)
                    } else {
                        Vector2::new(0.0, 1.0)
                    },
                    ..Default::default()
                }),
            );
        }
    }

    pub fn render_ssr(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        quad_geometry_data: &GeometryData,
    ) {
        // Screen Space Reflection
        let _label_render_ssr =
            ScopedDebugLabel::create_scoped_cmd_label(renderer_context.get_debug_utils(), command_buffer, "render_ssr");
        renderer_context.render_material_instance(
            command_buffer,
            swapchain_index,
            "common/render_ssr",
            DEFAULT_PIPELINE,
            &quad_geometry_data,
            None,
            None,
            None,
        );

        // Resolve Screen Space Reflection
        let (framebuffer, descriptor_sets) = match self._render_context_ssr._current_taa_resolved {
            RenderTargetType::SSRResolved => (
                Some(&self._render_context_ssr._framebuffer_data0),
                Some(&self._render_context_ssr._descriptor_sets0),
            ),
            RenderTargetType::SSRResolvedPrev => (
                Some(&self._render_context_ssr._framebuffer_data1),
                Some(&self._render_context_ssr._descriptor_sets1),
            ),
            _ => panic!("error"),
        };
        renderer_context.render_material_instance(
            command_buffer,
            swapchain_index,
            "common/render_taa",
            DEFAULT_PIPELINE,
            quad_geometry_data,
            framebuffer,
            descriptor_sets,
            None,
        );
    }

    pub fn render_ssgi(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        quad_geometry_data: &GeometryData,
    ) {
        let _label_render_ssgi = ScopedDebugLabel::create_scoped_cmd_label(
            renderer_context.get_debug_utils(),
            command_buffer,
            "render_ssgi",
        );
        renderer_context.render_material_instance(
            command_buffer,
            swapchain_index,
            "common/render_ssgi",
            DEFAULT_PIPELINE,
            &quad_geometry_data,
            None,
            None,
            None,
        );

        // Temporal resolve for half-resolution SSGI
        let (framebuffer, descriptor_sets) = match self._render_context_ssgi._current_taa_resolved {
            RenderTargetType::SSGIResolved => (
                Some(&self._render_context_ssgi._framebuffer_data0),
                Some(&self._render_context_ssgi._descriptor_sets0),
            ),
            RenderTargetType::SSGIResolvedPrev => (
                Some(&self._render_context_ssgi._framebuffer_data1),
                Some(&self._render_context_ssgi._descriptor_sets1),
            ),
            _ => panic!("error"),
        };
        renderer_context.render_material_instance(
            command_buffer,
            swapchain_index,
            "common/render_taa",
            DEFAULT_PIPELINE,
            quad_geometry_data,
            framebuffer,
            descriptor_sets,
            None,
        );
    }

    pub fn render_shadow_ao(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        quad_geometry_data: &GeometryData,
    ) {
        // render shadow ao
        let _label_render_shadow_ao = ScopedDebugLabel::create_scoped_cmd_label(
            renderer_context.get_debug_utils(),
            command_buffer,
            "render_shadow_ao",
        );

        renderer_context.render_material_instance_specialized(
            command_buffer,
            swapchain_index,
            "common/render_shadow_ao",
            DEFAULT_PIPELINE,
            quad_geometry_data,
            None,
            None,
            None,
            self._render_option,
        );
    }

    pub fn composite_gbuffer(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        quad_geometry_data: &GeometryData,
    ) {
        let _label_composite_gbuffer = ScopedDebugLabel::create_scoped_cmd_label(
            renderer_context.get_debug_utils(),
            command_buffer,
            "composite_gbuffer",
        );
        let descriptor_sets = match self._render_context_ssr._current_taa_resolved {
            RenderTargetType::SSRResolved => Some(&self._render_context_composite_gbuffer._descriptor_sets0),
            RenderTargetType::SSRResolvedPrev => Some(&self._render_context_composite_gbuffer._descriptor_sets1),
            _ => panic!("error"),
        };
        renderer_context.render_material_instance_specialized(
            command_buffer,
            swapchain_index,
            "common/composite_gbuffer",
            DEFAULT_PIPELINE,
            &quad_geometry_data,
            None,
            descriptor_sets,
            None,
            self._render_option,
        );
    }

    pub fn generate_min_z(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        quad_geometry_data: &GeometryData,
    ) {
        let _label_generate_min_z = ScopedDebugLabel::create_scoped_cmd_label(
            renderer_context.get_debug_utils(),
            command_buffer,
            "generate_min_z",
        );
        let engine_resources = get_engine_resources();

        // Copy Scene Depth
        let push_constants = PushConstant_RenderCopy::default();
        renderer_context.render_material_instance(
            command_buffer,
            swapchain_index,
            "common/generate_min_z",
            "generate_min_z/render_copy",
            &quad_geometry_data,
            None,
            None,
            Some(&push_constants),
        );

        // Generate Hierarchical Min Z
        let pre_barrier = vk::MemoryBarrier::default()
            .src_access_mask(vk::AccessFlags::COLOR_ATTACHMENT_WRITE)
            .dst_access_mask(vk::AccessFlags::SHADER_READ);
        renderer_context.pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::COLOR_ATTACHMENT_OUTPUT,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::DependencyFlags::empty(),
            &[pre_barrier],
            &[],
            &[],
        );

        let material_instance_data = engine_resources.get_material_instance_data("common/generate_min_z").borrow();
        let pipeline_binding_data = material_instance_data.get_pipeline_binding_data("generate_min_z/generate_min_z");
        let pipeline_data = &pipeline_binding_data.get_pipeline_data().borrow();
        let dispatch_count = self._render_context_hiz._descriptor_sets.len();
        let mip_barrier = vk::MemoryBarrier::default()
            .src_access_mask(vk::AccessFlags::SHADER_WRITE)
            .dst_access_mask(vk::AccessFlags::SHADER_READ);
        renderer_context.begin_compute_pipeline(command_buffer, pipeline_data);
        for mip_level in 0..dispatch_count {
            let descriptor_sets = Some(&self._render_context_hiz._descriptor_sets[mip_level]);
            renderer_context.bind_descriptor_sets(
                command_buffer,
                swapchain_index,
                pipeline_binding_data,
                descriptor_sets,
            );
            let dispatch_x = (self._render_context_hiz._dispatch_group_x >> (mip_level + 1))
                .max(1)
                .div_ceil(constants::COMPUTE_WORKGROUP_SIZE_2D);
            let dispatch_y = (self._render_context_hiz._dispatch_group_y >> (mip_level + 1))
                .max(1)
                .div_ceil(constants::COMPUTE_WORKGROUP_SIZE_2D);
            renderer_context.dispatch_compute_pipeline(command_buffer, dispatch_x, dispatch_y, 1);
            if mip_level + 1 < dispatch_count {
                renderer_context.pipeline_barrier(
                    command_buffer,
                    vk::PipelineStageFlags::COMPUTE_SHADER,
                    vk::PipelineStageFlags::COMPUTE_SHADER,
                    vk::DependencyFlags::empty(),
                    &[mip_barrier],
                    &[],
                    &[],
                );
            }
        }
        renderer_context.pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::PipelineStageFlags::FRAGMENT_SHADER,
            vk::DependencyFlags::empty(),
            &[mip_barrier],
            &[],
            &[],
        );
    }

    pub fn scene_color_downsampling(
        &self,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        renderer_context: &RendererContext<'a>,
    ) {
        let _label_scene_color_downsampling = ScopedDebugLabel::create_scoped_cmd_label(
            renderer_context.get_debug_utils(),
            command_buffer,
            "scene_color_downsampling",
        );

        // Ensure prior SceneColor mip 0 color attachment writes are visible before compute downsampling
        let pre_barrier = vk::MemoryBarrier::default()
            .src_access_mask(vk::AccessFlags::COLOR_ATTACHMENT_WRITE)
            .dst_access_mask(vk::AccessFlags::SHADER_READ);
        renderer_context.pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::COLOR_ATTACHMENT_OUTPUT,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::DependencyFlags::empty(),
            &[pre_barrier],
            &[],
            &[],
        );

        let engine_resources = get_engine_resources();
        let material_instance_data = engine_resources.get_material_instance_data("common/downsampling").borrow();
        let pipeline_binding_data = material_instance_data.get_default_pipeline_binding_data();
        let pipeline_data = &pipeline_binding_data.get_pipeline_data().borrow();
        let dispatch_count = self._render_context_scene_color_downsampling._descriptor_sets.len();
        let mip_barrier = vk::MemoryBarrier::default()
            .src_access_mask(vk::AccessFlags::SHADER_WRITE)
            .dst_access_mask(vk::AccessFlags::SHADER_READ);
        renderer_context.begin_compute_pipeline(command_buffer, pipeline_data);
        for mip_level in 0..dispatch_count {
            let descriptor_sets = Some(&self._render_context_scene_color_downsampling._descriptor_sets[mip_level]);
            renderer_context.bind_descriptor_sets(
                command_buffer,
                swapchain_index,
                pipeline_binding_data,
                descriptor_sets,
            );
            let dispatch_x = (self._render_context_scene_color_downsampling._dispatch_group_x >> (mip_level + 1))
                .max(1)
                .div_ceil(constants::COMPUTE_WORKGROUP_SIZE_2D);
            let dispatch_y = (self._render_context_scene_color_downsampling._dispatch_group_y >> (mip_level + 1))
                .max(1)
                .div_ceil(constants::COMPUTE_WORKGROUP_SIZE_2D);
            renderer_context.dispatch_compute_pipeline(command_buffer, dispatch_x, dispatch_y, 1);
            // Synchronize each mip level before the next compute dispatch reads it
            renderer_context.pipeline_barrier(
                command_buffer,
                vk::PipelineStageFlags::COMPUTE_SHADER,
                vk::PipelineStageFlags::COMPUTE_SHADER,
                vk::DependencyFlags::empty(),
                &[mip_barrier],
                &[],
                &[],
            );
        }

        // Ensure all downsampled SceneColor mips are visible to subsequent fragment shaders (Ocean, God Rays, Auto-Exposure)
        renderer_context.pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::PipelineStageFlags::FRAGMENT_SHADER,
            vk::DependencyFlags::empty(),
            &[mip_barrier],
            &[],
            &[],
        );
    }

    pub fn copy_scene_color_opaque(&self, command_buffer: vk::CommandBuffer, renderer_context: &RendererContext<'a>) {
        let src = self.get_render_target(RenderTargetType::SceneColor);
        let dst = self.get_render_target(RenderTargetType::SceneColorOpaqueCopy);
        let src_width = src._image_width;
        let src_height = src._image_height;
        let dst_width = dst._image_width;
        let dst_height = dst._image_height;
        if src_width == 0 || src_height == 0 || dst_width == 0 || dst_height == 0 {
            return;
        }

        // Wait for composite_gbuffer color writes to SceneColor mip 0 and prior ocean reads from SceneColorOpaqueCopy
        let pre_copy_barrier = vk::MemoryBarrier::default()
            .src_access_mask(vk::AccessFlags::COLOR_ATTACHMENT_WRITE | vk::AccessFlags::SHADER_READ)
            .dst_access_mask(vk::AccessFlags::TRANSFER_READ | vk::AccessFlags::TRANSFER_WRITE);
        renderer_context.pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::COLOR_ATTACHMENT_OUTPUT | vk::PipelineStageFlags::FRAGMENT_SHADER,
            vk::PipelineStageFlags::TRANSFER,
            vk::DependencyFlags::empty(),
            &[pre_copy_barrier],
            &[],
            &[],
        );

        let subresource = vk::ImageSubresourceLayers {
            aspect_mask: vk::ImageAspectFlags::COLOR,
            mip_level: 0,
            base_array_layer: 0,
            layer_count: 1,
        };
        if src_width == dst_width && src_height == dst_height {
            let copy_region = vk::ImageCopy {
                src_subresource: subresource,
                src_offset: vk::Offset3D { x: 0, y: 0, z: 0 },
                dst_subresource: subresource,
                dst_offset: vk::Offset3D { x: 0, y: 0, z: 0 },
                extent: vk::Extent3D {
                    width: src_width,
                    height: src_height,
                    depth: 1,
                },
            };
            unsafe {
                renderer_context.get_device().cmd_copy_image(
                    command_buffer,
                    src._image,
                    vk::ImageLayout::GENERAL,
                    dst._image,
                    vk::ImageLayout::GENERAL,
                    &[copy_region],
                );
            }
        } else {
            let blit_region = vk::ImageBlit {
                src_subresource: subresource,
                src_offsets: [
                    vk::Offset3D { x: 0, y: 0, z: 0 },
                    vk::Offset3D {
                        x: src_width as i32,
                        y: src_height as i32,
                        z: 1,
                    },
                ],
                dst_subresource: subresource,
                dst_offsets: [
                    vk::Offset3D { x: 0, y: 0, z: 0 },
                    vk::Offset3D {
                        x: dst_width as i32,
                        y: dst_height as i32,
                        z: 1,
                    },
                ],
            };
            unsafe {
                renderer_context.get_device().cmd_blit_image(
                    command_buffer,
                    src._image,
                    vk::ImageLayout::GENERAL,
                    dst._image,
                    vk::ImageLayout::GENERAL,
                    &[blit_region],
                    vk::Filter::LINEAR,
                );
            }
        }

        // Ensure copy finishes before render_ocean samples SceneColorOpaqueCopy and writes SceneColor mip 0
        let post_copy_barrier = vk::MemoryBarrier::default()
            .src_access_mask(vk::AccessFlags::TRANSFER_READ | vk::AccessFlags::TRANSFER_WRITE)
            .dst_access_mask(vk::AccessFlags::SHADER_READ | vk::AccessFlags::COLOR_ATTACHMENT_WRITE);
        renderer_context.pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::TRANSFER,
            vk::PipelineStageFlags::FRAGMENT_SHADER | vk::PipelineStageFlags::COLOR_ATTACHMENT_OUTPUT,
            vk::DependencyFlags::empty(),
            &[post_copy_barrier],
            &[],
            &[],
        );
    }

    pub fn render_volumetric_fog(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
    ) {
        let _label_volumetric_fog = ScopedDebugLabel::create_scoped_cmd_label(
            renderer_context.get_debug_utils(),
            command_buffer,
            "render_volumetric_fog",
        );

        let engine_resources = get_engine_resources();
        let material_instance = engine_resources.get_material_instance_data("common/render_volumetric_fog").borrow();
        let ping_pong = self._render_context_volumetric_fog._ping_pong_index;

        // Pass 1: Inject scattering + extinction into 3D froxel grid with temporal reprojection
        let inject_binding = material_instance.get_pipeline_binding_data("render_volumetric_fog/inject");
        let group_x = constants::VOLUMETRIC_FOG_GRID_WIDTH.div_ceil(8).max(1);
        let group_y = constants::VOLUMETRIC_FOG_GRID_HEIGHT.div_ceil(8).max(1);
        let group_z = constants::VOLUMETRIC_FOG_GRID_DEPTH.div_ceil(4).max(1);
        renderer_context.dispatch_render_pass_pipeline(
            command_buffer,
            swapchain_index,
            inject_binding,
            group_x,
            group_y,
            group_z,
            Some(&self._render_context_volumetric_fog._inject_descriptor_sets[ping_pong]),
            None,
        );

        let inject_to_integrate_barrier = vk::MemoryBarrier::default()
            .src_access_mask(vk::AccessFlags::SHADER_WRITE)
            .dst_access_mask(vk::AccessFlags::SHADER_READ);
        renderer_context.pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::DependencyFlags::empty(),
            &[inject_to_integrate_barrier],
            &[],
            &[],
        );

        // Pass 2: Front-to-back transmittance & in-scattering integration along Z
        let integrate_binding = material_instance.get_pipeline_binding_data("render_volumetric_fog/integrate");
        renderer_context.dispatch_render_pass_pipeline(
            command_buffer,
            swapchain_index,
            integrate_binding,
            group_x,
            group_y,
            1,
            Some(&self._render_context_volumetric_fog._integrate_descriptor_sets[ping_pong]),
            None,
        );

        let integrate_to_fragment_barrier = vk::MemoryBarrier::default()
            .src_access_mask(vk::AccessFlags::SHADER_WRITE)
            .dst_access_mask(vk::AccessFlags::SHADER_READ);
        renderer_context.pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::PipelineStageFlags::FRAGMENT_SHADER,
            vk::DependencyFlags::empty(),
            &[integrate_to_fragment_barrier],
            &[],
            &[],
        );
    }

    pub fn render_pre_process(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        quad_geometry_data: &GeometryData,
    ) {
        // Generate Hierarchical Min Z
        {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "HiZ_MinZ");
            self.generate_min_z(renderer_context, command_buffer, swapchain_index, quad_geometry_data);
        }

        // Screen Space Reflection
        if self.has_render_option(RenderOption::RenderSSR) {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "SSR");
            self.render_ssr(renderer_context, command_buffer, swapchain_index, quad_geometry_data);
        }

        // Screen Space Global Illumination
        if self.has_render_option(RenderOption::RenderSSGI) {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "SSGI");
            self.render_ssgi(renderer_context, command_buffer, swapchain_index, quad_geometry_data);
        }

        // ShadowAO (runs when either CSM Shadows or GTAO is enabled)
        if self.has_render_option(RenderOption::RenderShadow) || self.has_render_option(RenderOption::RenderSSAO) {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "ShadowAO");
            self.render_shadow_ao(renderer_context, command_buffer, swapchain_index, quad_geometry_data);
        }

        // 3D Froxel Volumetric Fog
        if self.has_render_option(RenderOption::RenderVolumetricFog)
            && self.has_render_option(RenderOption::RenderHeightFog)
            && self._height_fog_intensity > 0.001
        {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "VolumetricFog");
            self.render_volumetric_fog(renderer_context, command_buffer, swapchain_index);
        }

        // Composite GBuffer
        {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "CompositeGBuffer");
            self.composite_gbuffer(renderer_context, command_buffer, swapchain_index, quad_geometry_data);
        }

        // SceneColor Downsampling:
        // When RenderAtmosphere is enabled, SceneColor mip chain is generated once after atmosphere compositing.
        // Ocean refraction and SSR sample a dedicated full-res SceneColorOpaqueCopy captured right before render_ocean.
        if !self.has_render_option(RenderOption::RenderAtmosphere) {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "SceneColorMips");
            self.scene_color_downsampling(command_buffer, swapchain_index, renderer_context);
        }
    }

    pub fn render_post_process(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        quad_geometry_data: &GeometryData,
    ) {
        // TAA
        {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "TAA");
            self.render_taa(renderer_context, command_buffer, swapchain_index, quad_geometry_data);
        }

        // Bloom
        if self.has_render_option(RenderOption::RenderBloom) && self._bloom_intensity > 0.001 {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "Bloom");
            self.render_bloom(command_buffer, swapchain_index, quad_geometry_data, renderer_context);
        }

        // Motion Blur
        {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "MotionBlur");
            renderer_context.render_material_instance(
                command_buffer,
                swapchain_index,
                "common/render_motion_blur",
                DEFAULT_PIPELINE,
                &quad_geometry_data,
                None,
                None,
                None,
            );
        }
    }

    pub fn render_scene(
        &mut self,
        command_buffer: vk::CommandBuffer,
        frame_index: usize,
        swapchain_index: u32,
        renderer_context: &RendererContext<'a>,
        scene_manager: &mut SceneManager<'a>,
        debug_line_manager: &mut DebugLineManager,
        font_manager: &mut FontManager,
        ui_manager: &mut UIManager,
        elapsed_time: f64,
        delta_time: f64,
        elapsed_frame: u64,
    ) {
        let _label_render_scene = ScopedDebugLabel::create_scoped_cmd_label(
            renderer_context.get_debug_utils(),
            command_buffer,
            "render_scene",
        );

        let engine_resources = get_engine_resources();
        let main_camera = scene_manager.get_main_camera();
        let main_light = scene_manager.get_main_light().borrow();
        let cube_mesh = engine_resources.get_mesh_data("cube").borrow();
        let cube_geometry_data = cube_mesh.get_default_geometry_data().borrow();
        let quad_mesh = engine_resources.get_mesh_data("quad").borrow();
        let quad_geometry_data = quad_mesh.get_default_geometry_data().borrow();
        let static_render_elements = scene_manager.get_static_render_elements();
        let static_translucent_render_elements = scene_manager.get_static_translucent_render_elements();
        let static_shadow_render_elements = scene_manager.get_static_shadow_render_elements();
        let skeletal_render_elements = scene_manager.get_skeletal_render_elements();
        let skeletal_translucent_render_elements = scene_manager.get_skeletal_translucent_render_elements();
        let skeletal_shadow_render_elements = scene_manager.get_skeletal_shadow_render_elements();
        let capture_height_map = scene_manager.get_capture_height_map_mut();

        // pre update
        self.pre_update_render_scene(delta_time);

        // Upload Uniform Buffers
        {
            let _label_upload_uniform_buffers = ScopedDebugLabel::create_scoped_cmd_label(
                renderer_context.get_debug_utils(),
                command_buffer,
                "upload_uniform_buffers",
            );

            self.upload_uniform_buffers(
                command_buffer,
                frame_index,
                swapchain_index,
                renderer_context,
                scene_manager,
                &main_camera,
                &main_light,
                capture_height_map,
                elapsed_time,
                delta_time,
                elapsed_frame,
            );
        }

        // capture height map (complete ready async readbacks first, then record any pending capture + inline copy)
        {
            if capture_height_map.need_to_read_back_height_map(renderer_context.get_render_frame()) {
                capture_height_map.read_back_height_map(command_buffer, renderer_context, self);
            }

            if capture_height_map.need_to_render_height_map() {
                capture_height_map.render_capture_height_map(
                    command_buffer,
                    frame_index,
                    swapchain_index,
                    &quad_geometry_data,
                    renderer_context,
                    self,
                );
            }
        }

        if !self._is_render_scene {
            {
                let _label_clear_swapchain = ScopedDebugLabel::create_scoped_cmd_label(
                    renderer_context.get_debug_utils(),
                    command_buffer,
                    "clear_swapchain",
                );
                let clear_framebuffer = engine_resources.get_framebuffer_data("clear_swapchain").borrow();
                let render_pass_begin_info = clear_framebuffer._render_pass_begin_infos[swapchain_index as usize];
                unsafe {
                    let device = renderer_context.get_device();
                    device.cmd_begin_render_pass(command_buffer, &render_pass_begin_info, vk::SubpassContents::INLINE);
                    device.cmd_end_render_pass(command_buffer);
                }
            }

            {
                let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "RenderUI");
                let _label_render_ui = ScopedDebugLabel::create_scoped_cmd_label(
                    renderer_context.get_debug_utils(),
                    command_buffer,
                    "render_ui",
                );
                ui_manager.render_ui(command_buffer, swapchain_index, &renderer_context);
            }
            {
                let _label_render_text = ScopedDebugLabel::create_scoped_cmd_label(
                    renderer_context.get_debug_utils(),
                    command_buffer,
                    "render_text",
                );
                let render_text_info = RenderTextInfo {
                    _render_font_size: 24,
                    _initial_column: 0,
                    _initial_row: 0,
                    _render_text_offset: Vector2::new(10.0, 10.0),
                };
                font_manager.render_text(command_buffer, swapchain_index, &renderer_context, &render_text_info);
            }
            return;
        }

        if self._need_precompute_environment {
            self._need_precompute_environment = false;
            let _label_precompute_environment = ScopedDebugLabel::create_scoped_cmd_label(
                renderer_context.get_debug_utils(),
                command_buffer,
                "precompute_environment",
            );

            self.clear_render_targets(command_buffer, swapchain_index, renderer_context, &quad_geometry_data);

            if self.has_render_option(RenderOption::RenderAtmosphere) {
                self._atmosphere.precompute(command_buffer, swapchain_index, &quad_geometry_data, renderer_context);
            }
        }

        // clear gbuffer
        {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "ClearGBuffer");
            let _label_clear_gbuffer = ScopedDebugLabel::create_scoped_cmd_label(
                renderer_context.get_debug_utils(),
                command_buffer,
                "clear_gbuffer",
            );
            renderer_context.render_material_instance(
                command_buffer,
                swapchain_index,
                "common/clear_framebuffer",
                "clear_gbuffer/clear",
                &quad_geometry_data,
                None,
                None,
                None,
            );
        }

        // depth prepass solid object
        {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "DepthPrepass");
            let _label_render_solid_object = ScopedDebugLabel::create_scoped_cmd_label(
                renderer_context.get_debug_utils(),
                command_buffer,
                "depth_prepass_object",
            );
            self.render_solid_object(
                renderer_context,
                command_buffer,
                swapchain_index,
                depth_prepass::get_render_pass_name(RenderObjectType::Static),
                &static_render_elements,
            );
            self.render_solid_object(
                renderer_context,
                command_buffer,
                swapchain_index,
                depth_prepass::get_render_pass_name(RenderObjectType::Skeletal),
                &skeletal_render_elements,
            );
        }

        // render CSM shadow atlas (up to 4 cascades in 2x2 tiles of RenderTargetType::Shadow; 0 disables shadows)
        let active_csm_cascades = if self.has_render_option(RenderOption::RenderShadow) {
            (self._csm_cascade_count as usize).min(constants::CSM_CASCADE_COUNT)
        } else {
            0
        };
        if active_csm_cascades > 0 {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "ShadowCSM");
            let _label_render_shadow = ScopedDebugLabel::create_scoped_cmd_label(
                renderer_context.get_debug_utils(),
                command_buffer,
                "render_shadow_csm",
            );
            renderer_context.render_material_instance(
                command_buffer,
                swapchain_index,
                "common/clear_framebuffer",
                "clear_shadow/clear",
                &quad_geometry_data,
                None,
                None,
                None,
            );

            let shadow_target = self.get_render_target(RenderTargetType::Shadow);
            let grid_dim = constants::CSM_ATLAS_GRID_DIM.max(1);
            let tile_w = (shadow_target._image_width / grid_dim).max(1);
            let tile_h = (shadow_target._image_height / grid_dim).max(1);
            let light_buffer = self.get_shader_buffer_data(&ShaderBufferDataType::LightData);
            let active_cascade_offset =
                std::mem::offset_of!(crate::scene::light::LightData, _active_shadow_cascade) as vk::DeviceSize;

            for cascade_idx in 0..active_csm_cascades {
                let tile_x = (cascade_idx as u32) % grid_dim;
                let tile_y = (cascade_idx as u32) / grid_dim;
                let viewport = vk::Viewport {
                    x: (tile_x * tile_w) as f32,
                    y: (tile_y * tile_h) as f32,
                    width: tile_w as f32,
                    height: tile_h as f32,
                    min_depth: 0.0,
                    max_depth: 1.0,
                };
                let scissor = vk::Rect2D {
                    offset: vk::Offset2D {
                        x: (tile_x * tile_w) as i32,
                        y: (tile_y * tile_h) as i32,
                    },
                    extent: vk::Extent2D {
                        width: tile_w,
                        height: tile_h,
                    },
                };

                renderer_context.update_shader_buffer_i32_at_offset(
                    command_buffer,
                    swapchain_index,
                    light_buffer,
                    active_cascade_offset,
                    cascade_idx as i32,
                );

                let cascade_cull = Some(ShadowCullVolume::OrthoViewProjection(
                    main_light._light_data._csm_view_projections[cascade_idx],
                ));
                self.render_solid_object_with_viewport(
                    renderer_context,
                    command_buffer,
                    swapchain_index,
                    render_shadow::get_render_pass_name(RenderObjectType::Static),
                    &static_shadow_render_elements,
                    Some((viewport, scissor)),
                    None,
                    false,
                    cascade_cull,
                );
                self.render_solid_object_with_viewport(
                    renderer_context,
                    command_buffer,
                    swapchain_index,
                    render_shadow::get_render_pass_name(RenderObjectType::Skeletal),
                    &skeletal_shadow_render_elements,
                    Some((viewport, scissor)),
                    None,
                    false,
                    cascade_cull,
                );
            }

            // Make all 4 shadow atlas cascades visible to subsequent fragment & volumetric compute shaders
            let shadow_barrier = vk::MemoryBarrier::default()
                .src_access_mask(vk::AccessFlags::DEPTH_STENCIL_ATTACHMENT_WRITE)
                .dst_access_mask(vk::AccessFlags::SHADER_READ);
            renderer_context.pipeline_barrier(
                command_buffer,
                vk::PipelineStageFlags::LATE_FRAGMENT_TESTS,
                vk::PipelineStageFlags::FRAGMENT_SHADER | vk::PipelineStageFlags::COMPUTE_SHADER,
                vk::DependencyFlags::empty(),
                &[shadow_barrier],
                &[],
                &[],
            );
        }

        // render Dual-Paraboloid Point Light Shadow Atlas (up to 4 closest shadow-casting point lights x 2 hemispheres)
        if self.has_render_option(RenderOption::RenderPointLightDPSM) {
            let dpsm_light_count = (scene_manager.get_render_shadow_point_light_count().max(0) as usize)
                .min(constants::MAX_SHADOW_POINT_LIGHTS);
            if dpsm_light_count > 0 {
                let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "ShadowDPSM");
                let _label_dpsm = ScopedDebugLabel::create_scoped_cmd_label(
                    renderer_context.get_debug_utils(),
                    command_buffer,
                    "render_point_light_shadow_dpsm",
                );

                // Clear the 2048x1024 D32_SFLOAT dual-paraboloid atlas to Reverse-Z far (0.0)
                let point_shadow_target = self.get_render_target(RenderTargetType::PointLightShadow);
                let clear_range = vk::ImageSubresourceRange {
                    aspect_mask: vk::ImageAspectFlags::DEPTH,
                    base_mip_level: 0,
                    level_count: 1,
                    base_array_layer: 0,
                    layer_count: 1,
                };
                let clear_depth = vk::ClearDepthStencilValue { depth: 0.0, stencil: 0 };
                unsafe {
                    renderer_context.get_device().cmd_clear_depth_stencil_image(
                        command_buffer,
                        point_shadow_target._image,
                        vk::ImageLayout::GENERAL,
                        &clear_depth,
                        &[clear_range],
                    );
                }
                let clear_to_depth_barrier =
                    vk::MemoryBarrier::default().src_access_mask(vk::AccessFlags::TRANSFER_WRITE).dst_access_mask(
                        vk::AccessFlags::DEPTH_STENCIL_ATTACHMENT_READ
                            | vk::AccessFlags::DEPTH_STENCIL_ATTACHMENT_WRITE,
                    );
                renderer_context.pipeline_barrier(
                    command_buffer,
                    vk::PipelineStageFlags::TRANSFER,
                    vk::PipelineStageFlags::EARLY_FRAGMENT_TESTS | vk::PipelineStageFlags::LATE_FRAGMENT_TESTS,
                    vk::DependencyFlags::empty(),
                    &[clear_to_depth_barrier],
                    &[],
                    &[],
                );

                let tile_w = (point_shadow_target._image_width / constants::MAX_SHADOW_POINT_LIGHTS as u32).max(1);
                let tile_h = (point_shadow_target._image_height / 2).max(1);
                let render_point_lights =
                    &scene_manager.get_render_point_lights()._point_light_data[..dpsm_light_count];
                if let Some(static_fb) = self._render_context_point_light_shadow._static_framebuffer_data.as_ref() {
                    self.render_dpsm_shadow_objects(
                        renderer_context,
                        command_buffer,
                        swapchain_index,
                        render_shadow::get_render_pass_name(RenderObjectType::Static),
                        &static_shadow_render_elements,
                        static_fb,
                        render_point_lights,
                        tile_w,
                        tile_h,
                    );
                }
                if let Some(skeletal_fb) = self._render_context_point_light_shadow._skeletal_framebuffer_data.as_ref() {
                    self.render_dpsm_shadow_objects(
                        renderer_context,
                        command_buffer,
                        swapchain_index,
                        render_shadow::get_render_pass_name(RenderObjectType::Skeletal),
                        &skeletal_shadow_render_elements,
                        skeletal_fb,
                        render_point_lights,
                        tile_w,
                        tile_h,
                    );
                }

                // Ensure DPSM atlas writes are visible to fragment & volumetric fog compute shaders
                let dpsm_barrier = vk::MemoryBarrier::default()
                    .src_access_mask(vk::AccessFlags::DEPTH_STENCIL_ATTACHMENT_WRITE)
                    .dst_access_mask(vk::AccessFlags::SHADER_READ);
                renderer_context.pipeline_barrier(
                    command_buffer,
                    vk::PipelineStageFlags::LATE_FRAGMENT_TESTS,
                    vk::PipelineStageFlags::FRAGMENT_SHADER | vk::PipelineStageFlags::COMPUTE_SHADER,
                    vk::DependencyFlags::empty(),
                    &[dpsm_barrier],
                    &[],
                    &[],
                );
            }
        }

        // fft-simulation (skip when ocean is disabled or completely outside camera frustum)
        let is_ocean_visible =
            self.has_render_option(RenderOption::RenderOcean) && self._fft_ocean.is_ocean_visible(&main_camera);
        if is_ocean_visible {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "FFTOceanSim");
            if !self._fft_ocean.is_slope_variance_computed() {
                self._fft_ocean.compute_slope_variance_texture(
                    command_buffer,
                    swapchain_index,
                    &quad_geometry_data,
                    renderer_context,
                );
            }
            let _label_fft_simulation = ScopedDebugLabel::create_scoped_cmd_label(
                renderer_context.get_debug_utils(),
                command_buffer,
                "fft_simulation",
            );
            self._fft_ocean.simulate_fft_waves(command_buffer, swapchain_index, &quad_geometry_data, renderer_context);
        }

        // light probe
        if self._render_context_light_probe._next_refresh_time <= elapsed_time
            || self._render_context_light_probe._light_probe_capture_count < MAX_FRAME_COUNT
        {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "LightProbe");
            let _label_render_light_probe = ScopedDebugLabel::create_scoped_cmd_label(
                renderer_context.get_debug_utils(),
                command_buffer,
                "render_light_probe",
            );
            self.render_light_probe(
                renderer_context,
                command_buffer,
                swapchain_index,
                &quad_geometry_data,
                scene_manager,
                &main_camera,
                capture_height_map,
                static_render_elements,
            );
            self._render_context_light_probe._next_refresh_time =
                elapsed_time + self._render_context_light_probe._light_probe_refresh_term;
            self._render_context_light_probe._light_probe_blend_time = 0.0;
            self._render_context_light_probe._light_probe_capture_count += 1;
        }

        let light_probe_term = self
            ._render_context_light_probe
            ._light_probe_blend_term
            .min(self._render_context_light_probe._light_probe_refresh_term);
        let force_immediate_blend = self._render_context_light_probe._force_immediate_blend
            || self._render_context_light_probe._light_probe_capture_count <= MAX_FRAME_COUNT;
        if force_immediate_blend || self._render_context_light_probe._light_probe_blend_time < light_probe_term {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "LightProbeBlend");
            let _label_copy_cube_map = ScopedDebugLabel::create_scoped_cmd_label(
                renderer_context.get_debug_utils(),
                command_buffer,
                "copy_cube_map",
            );
            let blend_ratio: f64 = if force_immediate_blend || light_probe_term <= 0.0 {
                self._render_context_light_probe._light_probe_blend_time = light_probe_term;
                self._render_context_light_probe._force_immediate_blend = false;
                1.0
            } else {
                self._render_context_light_probe._light_probe_blend_time += delta_time;
                1.0f64.min(self._render_context_light_probe._light_probe_blend_time / light_probe_term)
            };
            self.copy_cube_map(
                renderer_context,
                command_buffer,
                swapchain_index,
                "copy_cube_map/blend",
                if constants::RENDER_OBJECT_FOR_LIGHT_PROBE {
                    &self._render_context_light_probe._light_probe_blend_from_forward_descriptor_sets
                } else {
                    &self._render_context_light_probe._light_probe_blend_from_only_sky_descriptor_sets
                },
                constants::LIGHT_PROBE_SIZE,
                Some(&PushConstant_BlendCubeMap {
                    _blend_ratio: blend_ratio as f32,
                    _reserved0: 0,
                    _reserved1: 0,
                    _reserved2: 0,
                }),
            );

            // Ensure blended LightProbeColor compute writes are visible to fragment shaders
            let compute_to_fragment_barrier = vk::MemoryBarrier::default()
                .src_access_mask(vk::AccessFlags::SHADER_WRITE)
                .dst_access_mask(vk::AccessFlags::SHADER_READ);
            renderer_context.pipeline_barrier(
                command_buffer,
                vk::PipelineStageFlags::COMPUTE_SHADER,
                vk::PipelineStageFlags::FRAGMENT_SHADER,
                vk::DependencyFlags::empty(),
                &[compute_to_fragment_barrier],
                &[],
                &[],
            );
        }

        // render solid object
        {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "GBuffer");
            let _label_render_solid_object = ScopedDebugLabel::create_scoped_cmd_label(
                renderer_context.get_debug_utils(),
                command_buffer,
                "render_solid_object",
            );
            self.render_solid_object(
                renderer_context,
                command_buffer,
                swapchain_index,
                render_gbuffer::get_render_pass_name(RenderObjectType::Static),
                &static_render_elements,
            );
            self.render_solid_object(
                renderer_context,
                command_buffer,
                swapchain_index,
                render_gbuffer::get_render_pass_name(RenderObjectType::Skeletal),
                &skeletal_render_elements,
            );
        }

        // process gpu particles
        {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "GPUParticles");
            let _label_process_gpu_particles = ScopedDebugLabel::create_scoped_cmd_label(
                renderer_context.get_debug_utils(),
                command_buffer,
                "process_gpu_particles",
            );
            let effect_manager = get_effect_manager_mut();
            if effect_manager.get_need_to_clear_gpu_particle_buffer() {
                effect_manager.clear_gpu_particles(command_buffer, swapchain_index, renderer_context);
                effect_manager.set_need_to_clear_gpu_particle_buffer(false);
            }
            effect_manager.process_gpu_particles(command_buffer, swapchain_index, self);
        }

        // pre-process: min-z, ssr, shadow ao, gbuffer, downsampling scene color
        {
            let _label_pre_process = ScopedDebugLabel::create_scoped_cmd_label(
                renderer_context.get_debug_utils(),
                command_buffer,
                "pre_process",
            );
            self.render_pre_process(renderer_context, command_buffer, swapchain_index, &quad_geometry_data);
        }

        // render ocean
        if is_ocean_visible {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "RenderOcean");
            let _label_render_ocean = ScopedDebugLabel::create_scoped_cmd_label(
                renderer_context.get_debug_utils(),
                command_buffer,
                "render_ocean",
            );
            self.copy_scene_color_opaque(command_buffer, renderer_context);
            let scene_color = self.get_render_target(RenderTargetType::SceneColor);
            self._fft_ocean.render_ocean(
                command_buffer,
                swapchain_index,
                &renderer_context,
                self._render_option,
                scene_color._image_width,
                scene_color._image_height,
            );
        }

        // render atmosphere
        if self.has_render_option(RenderOption::RenderAtmosphere) {
            {
                let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "Atmosphere");
                let _label_render_atmosphere = ScopedDebugLabel::create_scoped_cmd_label(
                    renderer_context.get_debug_utils(),
                    command_buffer,
                    "render_atmosphere",
                );
                let render_light_probe_mode: bool = false;
                let atm_quality_tier = Atmosphere::get_effective_atmosphere_quality_tier(
                    constants::get_render_quality_level(),
                    self._fft_ocean.get_ocean_quality(),
                );
                self._atmosphere.render_precomputed_atmosphere(
                    command_buffer,
                    swapchain_index,
                    &quad_geometry_data,
                    &renderer_context,
                    render_light_probe_mode,
                    self._render_option,
                    atm_quality_tier,
                );
            }

            // Refresh SceneColor mip chain after atmosphere/sky so God Rays, Auto-Exposure, and next-frame SSR/SSGI see sky + sun + clouds
            {
                let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "SceneColorMipsPost");
                self.scene_color_downsampling(command_buffer, swapchain_index, renderer_context);
            }
        }

        // render translucent
        {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "Translucent");
            let _label_render_translucent = ScopedDebugLabel::create_scoped_cmd_label(
                renderer_context.get_debug_utils(),
                command_buffer,
                "render_translucent",
            );
            self.render_translucent(
                renderer_context,
                command_buffer,
                swapchain_index,
                static_translucent_render_elements,
                skeletal_translucent_render_elements,
            );
        }

        // TEST_CODE: ray tracing test
        if renderer_context.get_use_ray_tracing() {
            let _label_render_ray_tracing = ScopedDebugLabel::create_scoped_cmd_label(
                renderer_context.get_debug_utils(),
                command_buffer,
                "render_ray_tracing",
            );
            self.render_ray_tracing(renderer_context, command_buffer, swapchain_index);
        }

        // post-process: taa, bloom, motion blur
        {
            let _label_render_post_process = ScopedDebugLabel::create_scoped_cmd_label(
                renderer_context.get_debug_utils(),
                command_buffer,
                "render_post_process",
            );
            self.render_post_process(renderer_context, command_buffer, swapchain_index, &quad_geometry_data);
        }

        // Render Bound Box
        if constants::is_render_bound_box() {
            let bound_box_matrices = scene_manager.get_bound_boxes();
            let _label_render_debug_line = ScopedDebugLabel::create_scoped_cmd_label(
                renderer_context.get_debug_utils(),
                command_buffer,
                "render_bound_box",
            );

            self.render_bound_box(
                command_buffer,
                swapchain_index,
                &renderer_context,
                &cube_geometry_data,
                &bound_box_matrices,
            );
        }

        // Render Final (RCAS + Bloom + Tone Mapping + Color Grading LUT)
        {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "RenderFinal");
            let _label_render_final = ScopedDebugLabel::create_scoped_cmd_label(
                renderer_context.get_debug_utils(),
                command_buffer,
                "render_final",
            );
            let rcas_sharpness = if constants::is_enable_upscale() {
                constants::RCAS_SHARPNESS_UPSCALE
            } else {
                constants::RCAS_SHARPNESS_NATIVE
            };
            let color_grading_strength = if self._color_grading_lut == ColorGradingLut::None {
                0.0
            } else {
                1.0
            };
            let descriptor_sets = self._render_context_render_final.get_descriptor_sets(self._color_grading_lut);
            renderer_context.render_material_instance_specialized(
                command_buffer,
                swapchain_index,
                "common/render_final",
                DEFAULT_PIPELINE,
                &quad_geometry_data,
                None,
                descriptor_sets,
                Some(&PushConstant_RenderFinal {
                    _tone_mapping_mode: self._tone_mapping_mode as u32,
                    _exposure: self._exposure,
                    _rcas_sharpness: rcas_sharpness,
                    _color_grading_strength: color_grading_strength,
                }),
                self._render_option,
            );
        }

        // Render Debug Line
        {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "DebugLine");
            let _label_render_debug_line = ScopedDebugLabel::create_scoped_cmd_label(
                renderer_context.get_debug_utils(),
                command_buffer,
                "render_debug_line",
            );

            debug_line_manager.render_debug_line(command_buffer, swapchain_index, &renderer_context);
        }

        // Render UI
        {
            let _gpu_prof = renderer_context.begin_gpu_profile_scope(command_buffer, "RenderUI");
            let _label_render_ui = ScopedDebugLabel::create_scoped_cmd_label(
                renderer_context.get_debug_utils(),
                command_buffer,
                "render_ui",
            );
            ui_manager.render_ui(command_buffer, swapchain_index, &renderer_context);
        }

        // Render Debug
        if RenderTargetType::BackBuffer != self._debug_render_target {
            let _label_render_debug = ScopedDebugLabel::create_scoped_cmd_label(
                renderer_context.get_debug_utils(),
                command_buffer,
                "render_debug",
            );
            let mut render_debug_material_instance_data =
                get_engine_resources().get_material_instance_data(&"common/render_debug").borrow_mut();
            let mut render_debug_pipeline_binding_data =
                render_debug_material_instance_data.get_default_pipeline_binding_data_mut();
            renderer_context.begin_render_pass_pipeline(
                command_buffer,
                swapchain_index,
                &render_debug_pipeline_binding_data.get_render_pass_data().borrow(),
                &render_debug_pipeline_binding_data.get_pipeline_data().borrow(),
                None,
            );

            let debug_texture_data = self.get_render_target(self._debug_render_target);
            let descriptor_index = match debug_texture_data.get_image_view_type() {
                vk::ImageViewType::TYPE_2D => 1,
                vk::ImageViewType::TYPE_2D_ARRAY => 2,
                vk::ImageViewType::TYPE_3D => 3,
                vk::ImageViewType::CUBE => 4,
                _ => panic!("Not implemented."),
            };
            renderer_context.update_descriptor_set_mut(
                swapchain_index,
                &mut render_debug_pipeline_binding_data,
                descriptor_index,
                &DescriptorResourceInfo::DescriptorImageInfo(debug_texture_data.get_default_image_info()),
            );

            renderer_context.upload_push_constant_data(
                command_buffer,
                &render_debug_pipeline_binding_data.get_pipeline_data().borrow(),
                &PushConstant_RenderDebug {
                    _debug_target: debug_texture_data.get_image_view_type().as_raw() as u32,
                    _mip_level: self._debug_render_target_miplevel,
                    ..Default::default()
                },
            );

            renderer_context.bind_descriptor_sets(
                command_buffer,
                swapchain_index,
                &render_debug_pipeline_binding_data,
                None,
            );
            renderer_context.draw_elements(command_buffer, &quad_geometry_data);
            renderer_context.end_render_pass(command_buffer);
        }

        // Render Text
        {
            let _label_render_text = ScopedDebugLabel::create_scoped_cmd_label(
                renderer_context.get_debug_utils(),
                command_buffer,
                "render_text",
            );
            let render_text_info = RenderTextInfo {
                _render_font_size: 24,
                _initial_column: 0,
                _initial_row: 0,
                _render_text_offset: Vector2::new(10.0, 10.0),
            };
            font_manager.render_text(command_buffer, swapchain_index, &renderer_context, &render_text_info);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_pack_dpsm_view_into_bone_count() {
        assert_eq!(DPSM_BONE_COUNT_OFFSET, 20);
        for light_idx in 0..(constants::MAX_SHADOW_POINT_LIGHTS as u32) {
            for hemi in 0..2u32 {
                let packed = pack_dpsm_view_into_bone_count(128, light_idx, hemi);
                assert_eq!(packed & 0xFFFF, 128);
                let dpsm_view = packed >> 16;
                assert_eq!(dpsm_view & 1, hemi);
                assert_eq!(dpsm_view >> 1, light_idx);
            }
        }
    }

    #[test]
    fn test_point_light_shadow_mode_legacy_contact_shadow_alias() {
        let legacy: PointLightShadowMode = serde_json::from_str("\"ContactShadow\"").unwrap();
        assert_eq!(legacy, PointLightShadowMode::None);
        let none: PointLightShadowMode = serde_json::from_str("\"None\"").unwrap();
        assert_eq!(none, PointLightShadowMode::None);
        let dpsm: PointLightShadowMode = serde_json::from_str("\"DualParaboloidShadow\"").unwrap();
        assert_eq!(dpsm, PointLightShadowMode::DualParaboloidShadow);
    }
}
