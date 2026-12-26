mod environment_passes;
mod render_passes;
mod render_scene;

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
    RenderRetroPixelArt = 1 << 23,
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
    pub _cave_mural_draws: Vec<crate::render_pass::common::render_cave_mural::PushConstant_RenderCaveMural>,
    pub _cave_mural_dirty: bool,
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
            _cave_mural_draws: Vec::new(),
            _cave_mural_dirty: true,
        }
    }

    pub fn set_cave_mural_draws(
        &mut self,
        draws: Vec<crate::render_pass::common::render_cave_mural::PushConstant_RenderCaveMural>,
    ) {
        self._cave_mural_draws = draws;
        self._cave_mural_dirty = true;
    }

    pub fn mark_cave_mural_dirty(&mut self) {
        self._cave_mural_dirty = true;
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
