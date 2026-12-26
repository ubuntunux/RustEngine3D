use std::borrow::Cow;
use std::ffi::{CStr, CString};
use std::os::raw::c_char;
use std::rc::Rc;
use std::vec::Vec;

use ash::ext;
use ash::khr;
use ash::nv;
use ash::prelude::VkResult;
use ash::vk::CommandBuffer;
use ash::{Device, Entry, Instance, vk};
use nalgebra::Vector2;
use winit;
use winit::raw_window_handle::HasDisplayHandle;
use winit::window::Window;

use crate::constants;
use crate::core::engine_core::TimeData;
use crate::core::engine_service_locator::{
    get_engine_resources, get_engine_resources_mut, get_renderer_data, get_renderer_data_mut, get_scene_manager_mut,
};
use crate::effect::effect_manager::EffectManager;
use crate::renderer::image_sampler::{self, ImageSamplerData};
use crate::renderer::push_constants::PushConstant;
use crate::renderer::renderer_data::RendererData;
use crate::scene::debug_line::DebugLineManager;
use crate::scene::font::FontManager;
use crate::scene::material_instance::PipelineBindingData;
use crate::scene::scene_manager::SceneManager;
use crate::scene::ui::UIManager;
use crate::utilities::system;
use crate::utilities::system::{ptr_as_mut, ptr_as_ref};
use crate::vulkan_context::buffer::ShaderBufferData;
use crate::vulkan_context::debug_utils::ScopedDebugLabel;
use crate::vulkan_context::descriptor::{self, DescriptorResourceInfo};
use crate::vulkan_context::framebuffer::FramebufferData;
use crate::vulkan_context::geometry_buffer::{self, GeometryData};
use crate::vulkan_context::gpu_profiler::{GpuProfiler, ScopedGpuProfile};
use crate::vulkan_context::pipeline_cache::{self, PipelineCacheData};
use crate::vulkan_context::ray_tracing::RayTracingData;
use crate::vulkan_context::render_pass::{PipelineData, RenderPassData, RenderPassDataCreateInfo};
use crate::vulkan_context::swapchain::{self, SwapchainData};
use crate::vulkan_context::texture::{TextureCreateInfo, TextureData};
use crate::vulkan_context::vulkan_context::{FrameArray, RenderFeatures, SwapchainArray};
use crate::vulkan_context::{buffer, command_buffer, device, queue, sync, texture};

pub unsafe extern "system" fn vulkan_debug_callback(
    message_severity: vk::DebugUtilsMessageSeverityFlagsEXT,
    message_type: vk::DebugUtilsMessageTypeFlagsEXT,
    p_callback_data: *const vk::DebugUtilsMessengerCallbackDataEXT,
    _user_data: *mut std::os::raw::c_void,
) -> vk::Bool32 {
    let callback_data = unsafe { *p_callback_data };
    let message_id_number: i32 = callback_data.message_id_number;
    let message_id_name = if callback_data.p_message_id_name.is_null() {
        Cow::from("")
    } else {
        unsafe { CStr::from_ptr(callback_data.p_message_id_name).to_string_lossy() }
    };
    let message = if callback_data.p_message.is_null() {
        Cow::from("")
    } else {
        unsafe { CStr::from_ptr(callback_data.p_message).to_string_lossy() }
    };
    println!(
        "[{:?}]:{:?} [{} ({})] : {}",
        message_severity,
        message_type,
        message_id_name,
        &message_id_number.to_string(),
        message,
    );
    vk::FALSE
}

pub fn get_debug_message_level(
    debug_message_level: vk::DebugUtilsMessageSeverityFlagsEXT,
) -> vk::DebugUtilsMessageSeverityFlagsEXT {
    match debug_message_level {
        vk::DebugUtilsMessageSeverityFlagsEXT::INFO => {
            vk::DebugUtilsMessageSeverityFlagsEXT::INFO
                | vk::DebugUtilsMessageSeverityFlagsEXT::WARNING
                | vk::DebugUtilsMessageSeverityFlagsEXT::ERROR
        }
        vk::DebugUtilsMessageSeverityFlagsEXT::WARNING => {
            vk::DebugUtilsMessageSeverityFlagsEXT::WARNING | vk::DebugUtilsMessageSeverityFlagsEXT::ERROR
        }
        vk::DebugUtilsMessageSeverityFlagsEXT::ERROR => vk::DebugUtilsMessageSeverityFlagsEXT::ERROR,
        _ => {
            vk::DebugUtilsMessageSeverityFlagsEXT::VERBOSE
                | vk::DebugUtilsMessageSeverityFlagsEXT::INFO
                | vk::DebugUtilsMessageSeverityFlagsEXT::WARNING
                | vk::DebugUtilsMessageSeverityFlagsEXT::ERROR
        }
    }
}

pub struct PendingScreenshotRequest {
    pub _path: std::path::PathBuf,
    pub _result_tx: std::sync::mpsc::Sender<Result<(u32, u32), String>>,
}

pub fn convert_swapchain_pixels_to_rgba(raw_bytes: &mut [u8], format: vk::Format) -> Result<(), String> {
    match format {
        vk::Format::B8G8R8A8_UNORM | vk::Format::B8G8R8A8_SRGB => {
            for px in raw_bytes.chunks_exact_mut(4) {
                px.swap(0, 2);
                px[3] = 255;
            }
            Ok(())
        }
        vk::Format::R8G8B8A8_UNORM | vk::Format::R8G8B8A8_SRGB => {
            for px in raw_bytes.chunks_exact_mut(4) {
                px[3] = 255;
            }
            Ok(())
        }
        _ => Err(format!("Unsupported swapchain format for screenshot: {:?}", format)),
    }
}

pub struct RendererContext<'a> {
    _is_first_rendering: bool,
    _elapsed_frame: u64,
    _frame_index: i32,
    _swapchain_index: u32,
    _need_recreate_swapchain: bool,
    _need_recreate_render_targets: bool,
    // last present result, used to log only when the result changes (avoid per-frame log spam)
    _last_present_result: vk::Result,
    // prevents an infinite recreate loop while the swapchain stays SUBOPTIMAL (e.g. alt+tab, focus lost)
    _is_suboptimal_recreate_requested: bool,
    pub _entry: Entry,
    pub _instance: Instance,
    pub _device: Device,
    pub _device_properties: vk::PhysicalDeviceProperties,
    pub _device_memory_properties: vk::PhysicalDeviceMemoryProperties,
    pub _physical_device: vk::PhysicalDevice,
    pub _surface: vk::SurfaceKHR,
    pub _surface_instance: khr::surface::Instance,
    pub _swapchain_data: SwapchainData,
    pub _swapchain_support_details: swapchain::SwapchainSupportDetails,
    pub _swapchain_device: khr::swapchain::Device,
    pub _swapchain_instance: khr::swapchain::Instance,
    pub _debug_utils_device: Option<ext::debug_utils::Device>,
    pub _debug_utils_instance: Option<ext::debug_utils::Instance>,
    pub _debug_call_back: vk::DebugUtilsMessengerEXT,
    pub _image_available_semaphores: FrameArray<vk::Semaphore>,
    pub _render_finished_semaphores: FrameArray<vk::Semaphore>,
    pub _queue_family_data_list: queue::QueueFamilyDataList,
    pub _frame_fences: Vec<vk::Fence>,
    pub _command_pool: vk::CommandPool,
    pub _transfer_command_pool: vk::CommandPool,
    pub _deferred_destroy_buffers: std::cell::RefCell<Vec<Vec<buffer::BufferData>>>,
    pub _command_buffers: SwapchainArray<CommandBuffer>,
    pub _render_features: RenderFeatures,
    pub _image_samplers: ImageSamplerData,
    pub _pipeline_cache_data: PipelineCacheData,
    pub _gpu_profiler: GpuProfiler,
    pub _ray_tracing: Rc<nv::ray_tracing::Device>,
    pub _ray_tracing_properties: vk::PhysicalDeviceRayTracingPropertiesNV<'a>,
    pub _ray_tracing_test_data: RayTracingData<'a>,
    pub _renderer_data: Box<RendererData<'a>>,
    pub _pending_screenshot: Option<PendingScreenshotRequest>,
}

impl<'a> RendererContext<'a> {
    pub fn create_renderer_context(
        app_name: &str,
        app_version: u32,
        window_size: &Vector2<i32>,
        window: &Window,
    ) -> Box<RendererContext<'a>> {
        unsafe {
            log::info!(
                "create_renderer_context: {}, width: {}, height: {}",
                constants::ENGINE_NAME,
                window_size.x,
                window_size.y
            );
            let engine_config = constants::get_engine_config().clone();
            let entry = Entry::linked();
            let surface_extensions =
                ash_window::enumerate_required_extensions(window.display_handle().unwrap().as_raw()).unwrap();
            let required_layer_names = device::get_instance_layers(&entry, &engine_config._required_instance_layers);
            let required_instance_layers: Vec<*const c_char> =
                required_layer_names.iter().map(|layer| layer.as_ptr()).collect();
            let device_extensions: Vec<CString> = engine_config
                ._required_device_extensions
                .iter()
                .map(|str| CString::new(str.as_str()).unwrap())
                .collect();
            let mut device_extension_names_raw: Vec<*const c_char> =
                device_extensions.iter().map(|extension| extension.as_ptr()).collect();
            let device_extensions_for_ray_tracing: Vec<CString> = if engine_config._use_ray_tracing {
                engine_config
                    ._required_ray_tracing_extensions
                    .iter()
                    .map(|str| CString::new(str.as_str()).unwrap())
                    .collect()
            } else {
                Vec::new()
            };
            let instance: Instance = device::create_vk_instance(
                &entry,
                &app_name,
                app_version,
                &surface_extensions,
                &required_instance_layers,
            );
            let surface = device::create_vk_surface(&entry, &instance, window);
            let surface_instance = khr::surface::Instance::new(&entry, &instance);
            let (physical_device, swapchain_support_details, physical_device_features, has_ray_tracing_extensions) =
                device::select_physical_device(
                    &instance,
                    &surface_instance,
                    surface,
                    &device_extensions,
                    &device_extensions_for_ray_tracing,
                )
                .unwrap();
            let device_properties: vk::PhysicalDeviceProperties =
                instance.get_physical_device_properties(physical_device);
            let device_memory_properties: vk::PhysicalDeviceMemoryProperties =
                instance.get_physical_device_memory_properties(physical_device);
            let device_name = CStr::from_ptr(device_properties.device_name.as_ptr() as *const c_char);
            let enable_ray_tracing = has_ray_tracing_extensions && engine_config._use_ray_tracing;

            log::info!("PhysicalDeviceProperties");
            log::info!(
                "    device: {:?} {:?} vendor_id: {:?} device_id: {:?}",
                device_name,
                device_properties.device_type,
                device_properties.vendor_id,
                device_properties.device_id
            );
            log::info!(
                "    driver_version: {}.{}.{}",
                vk::api_version_major(device_properties.driver_version),
                vk::api_version_minor(device_properties.driver_version),
                vk::api_version_patch(device_properties.driver_version)
            );
            log::info!(
                "    vulakn api_version: {}.{}.{}",
                vk::api_version_major(device_properties.api_version),
                vk::api_version_minor(device_properties.api_version),
                vk::api_version_patch(device_properties.api_version)
            );
            log::info!("    limits: {:?}", device_properties.limits);

            // ray tracing properties
            let ray_tracing_properties: vk::PhysicalDeviceRayTracingPropertiesNV = {
                let mut props_rt = vk::PhysicalDeviceRayTracingPropertiesNV::default();
                {
                    let mut props = vk::PhysicalDeviceProperties2::default().push_next(&mut props_rt);
                    instance.get_physical_device_properties2(physical_device, &mut props);
                }
                log::info!("NV Ray Tracing Properties:");
                log::info!("    has_ray_tracing_extensions: {:?}", has_ray_tracing_extensions);
                log::info!("    ray_tracing_properties: {:?}", props_rt);
                props_rt
            };

            if enable_ray_tracing {
                for extension in device_extensions_for_ray_tracing.iter() {
                    device_extension_names_raw.push(extension.as_ptr());
                }
            }

            let msaa_samples = device::get_max_usable_sample_count(&device_properties);
            let queue_family_indices = queue::get_queue_family_indices(
                &instance,
                &surface_instance,
                surface,
                physical_device,
                engine_config._is_concurrent_mode,
            );
            let render_features = RenderFeatures {
                _physical_device_features: vk::PhysicalDeviceFeatures {
                    shader_clip_distance: if engine_config._shader_clip_distance { 1 } else { 0 },
                    ..physical_device_features.clone()
                },
                _msaa_samples: msaa_samples,
                _use_ray_tracing: enable_ray_tracing,
            };
            let graphics_queue_index = queue_family_indices._graphics_queue_index;
            let present_queue_index = queue_family_indices._present_queue_index;
            let queue_family_index_set: Vec<u32> = if graphics_queue_index == present_queue_index {
                vec![graphics_queue_index]
            } else {
                vec![graphics_queue_index, present_queue_index]
            };
            let device = device::create_device(
                &instance,
                physical_device,
                &render_features,
                &queue_family_index_set,
                &device_extension_names_raw,
            );

            // debug utils
            let debug_call_back: vk::DebugUtilsMessengerEXT;
            let debug_utils_device: Option<ext::debug_utils::Device>;
            let debug_utils_instance: Option<ext::debug_utils::Instance>;
            if vk::DebugUtilsMessageSeverityFlagsEXT::empty() != engine_config._debug_message_level {
                let debug_message_level = get_debug_message_level(engine_config._debug_message_level);
                let debug_info = vk::DebugUtilsMessengerCreateInfoEXT {
                    message_severity: debug_message_level,
                    message_type: vk::DebugUtilsMessageTypeFlagsEXT::GENERAL
                        | vk::DebugUtilsMessageTypeFlagsEXT::VALIDATION
                        | vk::DebugUtilsMessageTypeFlagsEXT::PERFORMANCE,
                    pfn_user_callback: Some(vulkan_debug_callback),
                    ..Default::default()
                };
                debug_utils_device = Some(ext::debug_utils::Device::new(&instance, &device));
                debug_utils_instance = Some(ext::debug_utils::Instance::new(&entry, &instance));
                debug_call_back =
                    debug_utils_instance.as_ref().unwrap().create_debug_utils_messenger(&debug_info, None).unwrap();
            } else {
                debug_utils_device = None;
                debug_utils_instance = None;
                debug_call_back = vk::DebugUtilsMessengerEXT::null();
            }

            let ray_tracing = Rc::new(nv::ray_tracing::Device::new(&instance, &device));
            let queue_map = queue::create_queues(&device, &queue_family_index_set);
            let default_queue: &vk::Queue = queue_map.get(&queue_family_index_set[0]).unwrap();
            let transfer_queue_index = queue_family_indices._transfer_queue_index;
            let queue_family_data_list = queue::QueueFamilyDataList {
                _graphics_queue: queue_map.get(&graphics_queue_index).unwrap_or(default_queue).clone(),
                _present_queue: queue_map.get(&present_queue_index).unwrap_or(default_queue).clone(),
                _transfer_queue: queue_map.get(&transfer_queue_index).unwrap_or(default_queue).clone(),
                _queue_family_index_list: queue_family_index_set.clone(),
                _queue_family_count: queue_map.len() as u32,
                _queue_family_indices: queue_family_indices.clone(),
            };
            let swapchain_device = khr::swapchain::Device::new(&instance, &device);
            let swapchain_instance = khr::swapchain::Instance::new(&entry, &instance);
            let swapchain_data: SwapchainData = swapchain::create_swapchain_data(
                &device,
                debug_utils_device.as_ref().unwrap(),
                &swapchain_device,
                surface,
                &swapchain_support_details,
                &queue_family_data_list,
                window_size.x as u32,
                window_size.y as u32,
                engine_config._enable_immediate_mode,
            );
            let image_available_semaphores = sync::create_semaphores(&device);
            let render_finished_semaphores = sync::create_semaphores(&device);
            let frame_fences = sync::create_fences(&device);
            let command_pool = command_buffer::create_command_pool(&device, &queue_family_data_list);
            let transfer_command_pool = command_buffer::create_command_pool_with_flags(
                &device,
                transfer_queue_index,
                vk::CommandPoolCreateFlags::RESET_COMMAND_BUFFER | vk::CommandPoolCreateFlags::TRANSIENT,
            );
            let command_buffers =
                command_buffer::create_command_buffers(&device, command_pool, constants::SWAPCHAIN_IMAGE_COUNT as u32);

            // pipeline cache
            let pipeline_cache_data = pipeline_cache::create_pipeline_cache_data(
                &device,
                debug_utils_device.as_ref(),
                app_name,
                &device_properties,
            );

            // gpu timestamp profiler
            let queue_family_properties = instance.get_physical_device_queue_family_properties(physical_device);
            let graphics_timestamp_valid_bits = queue_family_properties
                .get(queue_family_data_list._queue_family_indices._graphics_queue_index as usize)
                .map(|prop| prop.timestamp_valid_bits)
                .unwrap_or(0);
            let gpu_profiler = GpuProfiler::create(
                &device,
                debug_utils_device.as_ref(),
                &device_properties,
                graphics_timestamp_valid_bits,
            );

            // renderer data
            let renderer_data = Box::new(RendererData::create_renderer_data());

            Box::new(RendererContext {
                _is_first_rendering: true,
                _elapsed_frame: 0,
                _frame_index: 0,
                _swapchain_index: 0,
                _need_recreate_swapchain: false,
                _need_recreate_render_targets: false,
                _last_present_result: vk::Result::SUCCESS,
                _is_suboptimal_recreate_requested: false,
                _entry: entry,
                _instance: instance,
                _device: device,
                _device_properties: device_properties,
                _device_memory_properties: device_memory_properties,
                _physical_device: physical_device,
                _surface: surface,
                _surface_instance: surface_instance,
                _swapchain_data: swapchain_data,
                _swapchain_support_details: swapchain_support_details,
                _swapchain_device: swapchain_device,
                _swapchain_instance: swapchain_instance,
                _debug_utils_device: debug_utils_device,
                _debug_utils_instance: debug_utils_instance,
                _debug_call_back: debug_call_back,
                _image_available_semaphores: image_available_semaphores,
                _render_finished_semaphores: render_finished_semaphores,
                _queue_family_data_list: queue_family_data_list,
                _frame_fences: frame_fences,
                _command_pool: command_pool,
                _transfer_command_pool: transfer_command_pool,
                _deferred_destroy_buffers: std::cell::RefCell::new(
                    (0..constants::MAX_FRAME_COUNT).map(|_| Vec::new()).collect(),
                ),
                _command_buffers: command_buffers,
                _render_features: render_features,
                _image_samplers: ImageSamplerData::default(),
                _pipeline_cache_data: pipeline_cache_data,
                _gpu_profiler: gpu_profiler,
                _ray_tracing: ray_tracing,
                _ray_tracing_properties: ray_tracing_properties,
                _ray_tracing_test_data: RayTracingData::create_ray_tracing_data(),
                _renderer_data: renderer_data,
                _pending_screenshot: None,
            })
        }
    }

    pub fn initialize_renderer_context(&mut self, effect_manager: *const EffectManager<'a>) {
        self._swapchain_index = 0;
        self._frame_index = 0;
        self._need_recreate_swapchain = false;
        self._need_recreate_render_targets = false;
        let enable_anisotropy =
            !cfg!(target_os = "android") && self._render_features._physical_device_features.sampler_anisotropy != 0;
        self._image_samplers =
            image_sampler::create_image_samplers(self.get_device(), self.get_debug_utils(), enable_anisotropy);
        get_renderer_data_mut().initialize_renderer_data(self, effect_manager);

        // TEST CODE
        if self.get_use_ray_tracing() {
            self.create_ray_tracing_test_data();
        }
    }

    pub fn get_image_sampler_data(&self) -> &ImageSamplerData {
        &self._image_samplers
    }
    pub fn get_image_sampler_data_mut(&self) -> &mut ImageSamplerData {
        ptr_as_mut(&self._image_samplers)
    }
    pub fn get_renderer_data(&self) -> &RendererData<'a> {
        self._renderer_data.as_ref()
    }
    pub fn get_renderer_data_mut(&self) -> &mut RendererData<'a> {
        ptr_as_mut(self._renderer_data.as_ref())
    }
    pub fn get_render_target_memory_usage(&self) -> (usize, usize) {
        self._renderer_data.get_render_target_memory_usage()
    }
    pub fn get_need_recreate_swapchain(&self) -> bool {
        self._need_recreate_swapchain
    }
    pub fn set_need_recreate_swapchain(&mut self, value: bool) {
        log::info!("set_need_recreate_swapchain: {}", value);
        self._need_recreate_swapchain = value;
    }
    pub fn get_need_recreate_render_targets(&self) -> bool {
        self._need_recreate_render_targets
    }
    pub fn set_need_recreate_render_targets(&mut self, value: bool) {
        log::info!("set_need_recreate_render_targets: {}", value);
        self._need_recreate_render_targets = value;
    }
    pub fn request_recreate_render_targets(&mut self) {
        self.set_need_recreate_render_targets(true);
        self.set_need_recreate_swapchain(true);
    }
    pub fn get_instance(&self) -> &Instance {
        &self._instance
    }
    pub fn get_device(&self) -> &Device {
        &self._device
    }
    pub fn get_pipeline_cache(&self) -> vk::PipelineCache {
        self._pipeline_cache_data.get_pipeline_cache()
    }
    pub fn save_pipeline_cache(&mut self) {
        pipeline_cache::save_pipeline_cache_data(&self._device, &mut self._pipeline_cache_data);
    }

    pub fn begin_gpu_profile_scope(&self, command_buffer: CommandBuffer, name: &'static str) -> ScopedGpuProfile<'_> {
        self._gpu_profiler.begin_scope(&self._device, command_buffer, name)
    }

    pub fn get_debug_utils(&self) -> &ext::debug_utils::Device {
        &self._debug_utils_device.as_ref().unwrap()
    }

    pub fn get_use_ray_tracing(&self) -> bool {
        self._render_features._use_ray_tracing
    }
    pub fn get_ray_tracing(&self) -> &nv::ray_tracing::Device {
        &self._ray_tracing
    }
    pub fn get_ray_tracing_properties(&self) -> &vk::PhysicalDeviceRayTracingPropertiesNV<'_> {
        &self._ray_tracing_properties
    }

    // TEST CODE
    pub fn get_ray_tracing_test_data(&self) -> &RayTracingData<'a> {
        &self._ray_tracing_test_data
    }
    pub fn create_ray_tracing_test_data(&mut self) {
        let mut ray_tracing_test_data = RayTracingData::create_ray_tracing_data();
        ray_tracing_test_data.initialize_ray_tracing_data(
            self.get_device(),
            self.get_device_memory_properties(),
            self.get_debug_utils(),
            self.get_ray_tracing(),
            self.get_command_pool(),
            self.get_graphics_queue(),
        );
        self._ray_tracing_test_data = ray_tracing_test_data;
    }
    pub fn destroy_ray_tracing_data(&mut self) {
        let mut ray_tracing_test_data = RayTracingData::create_ray_tracing_data();
        ray_tracing_test_data.destroy_ray_tracing_data(self.get_device(), self.get_ray_tracing());
    }
    pub fn get_device_properties(&self) -> &vk::PhysicalDeviceProperties {
        &self._device_properties
    }
    pub fn get_device_memory_properties(&self) -> &vk::PhysicalDeviceMemoryProperties {
        &self._device_memory_properties
    }
    pub fn get_physical_device(&self) -> vk::PhysicalDevice {
        self._physical_device
    }
    pub fn get_swap_chain_data(&self) -> &SwapchainData {
        &self._swapchain_data
    }
    pub fn get_swap_chain_image_views(&self) -> &SwapchainArray<vk::ImageView> {
        &self._swapchain_data._swapchain_image_views
    }
    pub fn get_swap_chain_support_details(&self) -> &swapchain::SwapchainSupportDetails {
        &self._swapchain_support_details
    }
    pub fn get_swap_chain_index(&self) -> u32 {
        self._swapchain_index
    }
    pub fn get_command_pool(&self) -> vk::CommandPool {
        self._command_pool
    }
    pub fn get_command_buffers(&self) -> &SwapchainArray<CommandBuffer> {
        &self._command_buffers
    }
    pub fn get_command_buffer(&self, index: usize) -> CommandBuffer {
        self._command_buffers[index]
    }
    pub fn get_current_command_buffer(&self) -> CommandBuffer {
        self._command_buffers[self._swapchain_index as usize]
    }
    pub fn get_graphics_queue(&self) -> vk::Queue {
        self._queue_family_data_list._graphics_queue
    }
    pub fn get_present_queue(&self) -> vk::Queue {
        self._queue_family_data_list._present_queue
    }
    pub fn get_transfer_queue(&self) -> vk::Queue {
        self._queue_family_data_list._transfer_queue
    }
    pub fn get_transfer_command_pool(&self) -> vk::CommandPool {
        self._transfer_command_pool
    }
    pub fn is_dedicated_transfer_queue(&self) -> bool {
        self._queue_family_data_list._queue_family_indices._transfer_queue_index
            != self._queue_family_data_list._queue_family_indices._graphics_queue_index
    }
    pub fn create_render_target<T: Copy>(&self, texture_create_info: &TextureCreateInfo<T>) -> TextureData {
        texture::create_render_target(
            self.get_instance(),
            self.get_device(),
            self.get_physical_device(),
            self.get_device_memory_properties(),
            self.get_command_pool(),
            self.get_graphics_queue(),
            self.get_debug_utils(),
            texture_create_info,
        )
    }
    pub fn create_texture<T: Copy>(&self, texture_create_info: &TextureCreateInfo<T>) -> TextureData {
        texture::create_texture_data(
            self.get_instance(),
            self.get_device(),
            self.get_physical_device(),
            self.get_device_memory_properties(),
            self.get_command_pool(),
            self.get_graphics_queue(),
            self.get_debug_utils(),
            texture_create_info,
        )
    }
    pub fn destroy_texture(&self, texture_data: &TextureData) {
        texture::destroy_texture_data(self.get_device(), texture_data);
    }
    pub fn update_texture_region(
        &self,
        texture_data: &TextureData,
        offset_x: u32,
        offset_y: u32,
        width: u32,
        height: u32,
        data: &[nalgebra::Vector4<u8>],
        row_pitch_pixels: u32,
    ) {
        texture::update_texture_data_region(
            self.get_device(),
            self.get_command_pool(),
            self.get_graphics_queue(),
            self.get_device_memory_properties(),
            self.get_debug_utils(),
            texture_data,
            offset_x,
            offset_y,
            width,
            height,
            data,
            row_pitch_pixels,
        );
    }
    pub fn update_texture_region_r8(
        &self,
        texture_data: &TextureData,
        offset_x: u32,
        offset_y: u32,
        width: u32,
        height: u32,
        data: &[u8],
        row_pitch_pixels: u32,
    ) {
        texture::update_texture_data_region_r8(
            self.get_device(),
            self.get_command_pool(),
            self.get_graphics_queue(),
            self.get_device_memory_properties(),
            self.get_debug_utils(),
            texture_data,
            offset_x,
            offset_y,
            width,
            height,
            data,
            row_pitch_pixels,
        );
    }
    pub fn record_update_texture_region_r8(
        &self,
        command_buffer: vk::CommandBuffer,
        texture_data: &TextureData,
        offset_x: u32,
        offset_y: u32,
        width: u32,
        height: u32,
        data: &[u8],
        row_pitch_pixels: u32,
    ) {
        if let Some(staging_buffer) = texture::record_update_texture_data_region_r8(
            self.get_device(),
            command_buffer,
            self.get_device_memory_properties(),
            self.get_debug_utils(),
            texture_data,
            offset_x,
            offset_y,
            width,
            height,
            data,
            row_pitch_pixels,
        ) {
            let frame_slot = (self._frame_index as usize) % (constants::MAX_FRAME_COUNT as usize);
            self._deferred_destroy_buffers.borrow_mut()[frame_slot].push(staging_buffer);
        }
    }
    fn flush_deferred_destroy_buffers(&self, frame_index: usize) {
        let mut slots = self._deferred_destroy_buffers.borrow_mut();
        if let Some(buffers) = slots.get_mut(frame_index) {
            for staging in buffers.drain(..) {
                buffer::destroy_buffer_data(self.get_device(), &staging);
            }
        }
    }
    pub fn create_geometry_buffer(
        &self,
        geometry_name: &String,
        geometry_create_info: &geometry_buffer::GeometryCreateInfo,
    ) -> GeometryData {
        geometry_buffer::create_geometry_data(
            self.get_device(),
            self.get_command_pool(),
            self.get_graphics_queue(),
            self.get_device_memory_properties(),
            self.get_debug_utils(),
            geometry_name,
            geometry_create_info,
        )
    }
    pub fn destroy_geometry_buffer(&self, geometry_data: &GeometryData) {
        geometry_buffer::destroy_geometry_data(self.get_device(), geometry_data);
    }
    pub fn destroy_renderer_context(&mut self) {
        self.device_wait_idle();
        if let Some(req) = self._pending_screenshot.take() {
            let _ = req._result_tx.send(Err("Renderer context destroyed before screenshot capture".to_string()));
        }
        for frame_slot in 0..(constants::MAX_FRAME_COUNT as usize) {
            self.flush_deferred_destroy_buffers(frame_slot);
        }
        if self.get_use_ray_tracing() {
            self.destroy_ray_tracing_data();
        }
        self.destroy_framebuffer_and_descriptors();
        self.destroy_uniform_buffers();
        self.destroy_image_samplers();
        self.destroy_render_targets();
        sync::destroy_semaphores(&self._device, &self._image_available_semaphores);
        sync::destroy_semaphores(&self._device, &self._render_finished_semaphores);
        sync::destroy_fences(&self._device, &self._frame_fences);
        command_buffer::destroy_command_buffers(&self._device, self._command_pool, &self._command_buffers);
        command_buffer::destroy_command_pool(&self._device, self._command_pool);
        command_buffer::destroy_command_pool(&self._device, self._transfer_command_pool);
        pipeline_cache::destroy_pipeline_cache_data(&self._device, &mut self._pipeline_cache_data);
        self._gpu_profiler.destroy(&self._device);
        swapchain::destroy_swapchain_data(&self._device, &self._swapchain_device, &self._swapchain_data);
        device::destroy_device(&self._device);
        device::destroy_vk_surface(&self._surface_instance, self._surface);
        unsafe {
            if self._debug_utils_instance.is_some() {
                self._debug_utils_instance.as_ref().unwrap().destroy_debug_utils_messenger(self._debug_call_back, None);
            }
        }
        device::destroy_vk_instance(&self._instance);
    }

    pub fn pipeline_barrier(
        &self,
        command_buffer: CommandBuffer,
        src_stage_mask: vk::PipelineStageFlags,
        dst_stage_mask: vk::PipelineStageFlags,
        dependency_flags: vk::DependencyFlags,
        memory_barriers: &[vk::MemoryBarrier],
        buffer_memory_barriers: &[vk::BufferMemoryBarrier],
        image_memory_barriers: &[vk::ImageMemoryBarrier],
    ) {
        unsafe {
            self._device.cmd_pipeline_barrier(
                command_buffer,
                src_stage_mask,
                dst_stage_mask,
                dependency_flags,
                memory_barriers,
                buffer_memory_barriers,
                image_memory_barriers,
            );
        }
    }

    pub fn dispatch_material_instance(
        &self,
        command_buffer: CommandBuffer,
        swapchain_index: u32,
        material_instance_name: &str,
        render_pass_pipeline_data_name: &str,
        group_count_x: u32,
        group_count_y: u32,
        group_count_z: u32,
        custom_descriptor_sets: Option<&SwapchainArray<vk::DescriptorSet>>,
        push_constant_data: Option<&dyn PushConstant>,
    ) {
        let engine_resources = get_engine_resources();
        let material_instance_data = engine_resources.get_material_instance_data(material_instance_name).borrow();
        let pipeline_binding_data = if render_pass_pipeline_data_name.is_empty() {
            material_instance_data.get_default_pipeline_binding_data()
        } else {
            material_instance_data.get_pipeline_binding_data(render_pass_pipeline_data_name)
        };

        self.dispatch_render_pass_pipeline(
            command_buffer,
            swapchain_index,
            pipeline_binding_data,
            group_count_x,
            group_count_y,
            group_count_z,
            custom_descriptor_sets,
            push_constant_data,
        );
    }

    pub fn dispatch_render_pass_pipeline(
        &self,
        command_buffer: CommandBuffer,
        swapchain_index: u32,
        pipeline_binding_data: &PipelineBindingData,
        group_count_x: u32,
        group_count_y: u32,
        group_count_z: u32,
        custom_descriptor_sets: Option<&SwapchainArray<vk::DescriptorSet>>,
        push_constant_data: Option<&dyn PushConstant>,
    ) {
        let pipeline_data = &pipeline_binding_data.get_pipeline_data().borrow();
        self.begin_compute_pipeline(command_buffer, pipeline_data);
        self.bind_descriptor_sets(
            command_buffer,
            swapchain_index,
            pipeline_binding_data,
            custom_descriptor_sets,
        );
        self.upload_pipeline_push_constant_or_default(command_buffer, pipeline_data, push_constant_data);
        self.dispatch_compute_pipeline(command_buffer, group_count_x, group_count_y, group_count_z);
    }

    pub fn render_material_instance(
        &self,
        command_buffer: CommandBuffer,
        swapchain_index: u32,
        material_instance_name: &str,
        render_pass_pipeline_data_name: &str,
        geometry_data: &GeometryData,
        custom_framebuffer_data: Option<&FramebufferData>,
        custom_descriptor_sets: Option<&SwapchainArray<vk::DescriptorSet>>,
        push_constant_data: Option<&dyn PushConstant>,
    ) {
        let engine_resources = get_engine_resources();
        let material_instance_data = engine_resources.get_material_instance_data(material_instance_name).borrow();
        let pipeline_binding_data = if render_pass_pipeline_data_name.is_empty() {
            material_instance_data.get_default_pipeline_binding_data()
        } else {
            material_instance_data.get_pipeline_binding_data(render_pass_pipeline_data_name)
        };
        self.render_render_pass_pipeline(
            command_buffer,
            swapchain_index,
            pipeline_binding_data,
            geometry_data,
            custom_framebuffer_data,
            custom_descriptor_sets,
            push_constant_data,
        );
    }

    pub fn render_material_instance_specialized(
        &self,
        command_buffer: CommandBuffer,
        swapchain_index: u32,
        material_instance_name: &str,
        render_pass_pipeline_data_name: &str,
        geometry_data: &GeometryData,
        custom_framebuffer_data: Option<&FramebufferData>,
        custom_descriptor_sets: Option<&SwapchainArray<vk::DescriptorSet>>,
        push_constant_data: Option<&dyn PushConstant>,
        render_option: u32,
    ) {
        let engine_resources = get_engine_resources();
        let material_instance_data = engine_resources.get_material_instance_data(material_instance_name).borrow();
        let pipeline_binding_data = if render_pass_pipeline_data_name.is_empty() {
            material_instance_data.get_default_pipeline_binding_data()
        } else {
            material_instance_data.get_pipeline_binding_data(render_pass_pipeline_data_name)
        };
        self.render_render_pass_pipeline_specialized(
            command_buffer,
            swapchain_index,
            pipeline_binding_data,
            geometry_data,
            custom_framebuffer_data,
            custom_descriptor_sets,
            push_constant_data,
            render_option,
        );
    }

    pub fn render_render_pass_pipeline_specialized(
        &self,
        command_buffer: CommandBuffer,
        swapchain_index: u32,
        pipeline_binding_data: &PipelineBindingData,
        geometry_data: &GeometryData,
        custom_framebuffer_data: Option<&FramebufferData>,
        custom_descriptor_sets: Option<&SwapchainArray<vk::DescriptorSet>>,
        push_constant_data: Option<&dyn PushConstant>,
        render_option: u32,
    ) {
        let specialized_pipeline = {
            let mut pipeline_data_mut = pipeline_binding_data.get_pipeline_data().borrow_mut();
            pipeline_data_mut.get_or_create_specialized_pipeline(
                &self._device,
                self.get_debug_utils(),
                self.get_pipeline_cache(),
                render_option,
            )
        };
        let render_pass_data = &pipeline_binding_data.get_render_pass_data().borrow();
        let pipeline_data = &pipeline_binding_data.get_pipeline_data().borrow();
        self.begin_render_pass_pipeline_with_override(
            command_buffer,
            swapchain_index,
            render_pass_data,
            pipeline_data,
            custom_framebuffer_data,
            Some(specialized_pipeline),
        );
        self.bind_descriptor_sets(
            command_buffer,
            swapchain_index,
            pipeline_binding_data,
            custom_descriptor_sets,
        );
        self.upload_pipeline_push_constant_or_default(command_buffer, pipeline_data, push_constant_data);
        self.draw_elements_instanced(command_buffer, geometry_data, &[], 1);
        self.end_render_pass(command_buffer);
    }

    pub fn render_render_pass_pipeline(
        &self,
        command_buffer: CommandBuffer,
        swapchain_index: u32,
        pipeline_binding_data: &PipelineBindingData,
        geometry_data: &GeometryData,
        custom_framebuffer_data: Option<&FramebufferData>,
        custom_descriptor_sets: Option<&SwapchainArray<vk::DescriptorSet>>,
        push_constant_data: Option<&dyn PushConstant>,
    ) {
        self.render_render_pass_pipeline_instanced(
            command_buffer,
            swapchain_index,
            pipeline_binding_data,
            geometry_data,
            &[],
            1,
            custom_framebuffer_data,
            custom_descriptor_sets,
            push_constant_data,
        );
    }

    pub fn render_render_pass_pipeline_instanced(
        &self,
        command_buffer: CommandBuffer,
        swapchain_index: u32,
        pipeline_binding_data: &PipelineBindingData,
        geometry_data: &GeometryData,
        instance_buffers: &[vk::Buffer],
        instance_count: u32,
        custom_framebuffer_data: Option<&FramebufferData>,
        custom_descriptor_sets: Option<&SwapchainArray<vk::DescriptorSet>>,
        push_constant_data: Option<&dyn PushConstant>,
    ) {
        let render_pass_data = &pipeline_binding_data.get_render_pass_data().borrow();
        let pipeline_data = &pipeline_binding_data.get_pipeline_data().borrow();
        self.begin_render_pass_pipeline(
            command_buffer,
            swapchain_index,
            render_pass_data,
            pipeline_data,
            custom_framebuffer_data,
        );
        self.bind_descriptor_sets(
            command_buffer,
            swapchain_index,
            pipeline_binding_data,
            custom_descriptor_sets,
        );
        self.upload_pipeline_push_constant_or_default(command_buffer, pipeline_data, push_constant_data);
        self.draw_elements_instanced(command_buffer, geometry_data, instance_buffers, instance_count);
        self.end_render_pass(command_buffer);
    }

    pub fn begin_compute_pipeline(&self, command_buffer: CommandBuffer, pipeline_data: &PipelineData) {
        unsafe {
            self._device.cmd_bind_pipeline(
                command_buffer,
                pipeline_data._pipeline_bind_point,
                pipeline_data._pipeline,
            );
        }
    }

    pub fn begin_render_pass_pipeline(
        &self,
        command_buffer: CommandBuffer,
        swapchain_index: u32,
        render_pass_data: &RenderPassData,
        pipeline_data: &PipelineData,
        custom_framebuffer: Option<&FramebufferData>,
    ) {
        self.begin_render_pass_pipeline_with_override(
            command_buffer,
            swapchain_index,
            render_pass_data,
            pipeline_data,
            custom_framebuffer,
            None,
        );
    }

    pub fn begin_render_pass_pipeline_with_override(
        &self,
        command_buffer: CommandBuffer,
        swapchain_index: u32,
        render_pass_data: &RenderPassData,
        pipeline_data: &PipelineData,
        custom_framebuffer: Option<&FramebufferData>,
        pipeline_override: Option<vk::Pipeline>,
    ) {
        let engine_resources = get_engine_resources();
        let framebuffer_data: *const FramebufferData = match custom_framebuffer {
            Some(custom_framebuffer) => custom_framebuffer,
            None => {
                engine_resources.get_framebuffer_data(render_pass_data.get_render_pass_data_name().as_str()).as_ptr()
            }
        };
        let pipeline_handle = pipeline_override.unwrap_or(pipeline_data._pipeline);
        unsafe {
            let render_pass_begin_info = (&(*framebuffer_data))._render_pass_begin_infos[swapchain_index as usize];
            let pipeline_bind_point = pipeline_data._pipeline_bind_point;
            let pipeline_dynamic_states = &pipeline_data._pipeline_dynamic_states;
            self._device.cmd_begin_render_pass(command_buffer, &render_pass_begin_info, vk::SubpassContents::INLINE);

            if pipeline_dynamic_states.contains(&vk::DynamicState::VIEWPORT) {
                self._device.cmd_set_viewport(
                    command_buffer,
                    0,
                    &[(*framebuffer_data)._framebuffer_info._framebuffer_view_port],
                );
            }

            if pipeline_dynamic_states.contains(&vk::DynamicState::SCISSOR) {
                self._device.cmd_set_scissor(
                    command_buffer,
                    0,
                    &[(*framebuffer_data)._framebuffer_info._framebuffer_scissor_rect],
                );
            }

            self._device.cmd_bind_pipeline(command_buffer, pipeline_bind_point, pipeline_handle);
        }
    }

    /// Rebinds a graphics pipeline (and its dynamic viewport/scissor state) without
    /// ending/restarting the currently active `vk::RenderPass`.
    pub fn bind_graphics_pipeline_only(
        &self,
        command_buffer: CommandBuffer,
        render_pass_data: &RenderPassData,
        pipeline_data: &PipelineData,
        custom_framebuffer: Option<&FramebufferData>,
        custom_viewport_scissor: Option<(vk::Viewport, vk::Rect2D)>,
        pipeline_override: Option<vk::Pipeline>,
    ) {
        let pipeline_handle = pipeline_override.unwrap_or(pipeline_data._pipeline);
        let pipeline_dynamic_states = &pipeline_data._pipeline_dynamic_states;
        unsafe {
            if let Some((viewport, scissor)) = custom_viewport_scissor {
                if pipeline_dynamic_states.contains(&vk::DynamicState::VIEWPORT) {
                    self._device.cmd_set_viewport(command_buffer, 0, &[viewport]);
                }
                if pipeline_dynamic_states.contains(&vk::DynamicState::SCISSOR) {
                    self._device.cmd_set_scissor(command_buffer, 0, &[scissor]);
                }
            } else if pipeline_dynamic_states.contains(&vk::DynamicState::VIEWPORT)
                || pipeline_dynamic_states.contains(&vk::DynamicState::SCISSOR)
            {
                let engine_resources = get_engine_resources();
                let framebuffer_data: *const FramebufferData = match custom_framebuffer {
                    Some(custom_framebuffer) => custom_framebuffer,
                    None => engine_resources
                        .get_framebuffer_data(render_pass_data.get_render_pass_data_name().as_str())
                        .as_ptr(),
                };
                if pipeline_dynamic_states.contains(&vk::DynamicState::VIEWPORT) {
                    self._device.cmd_set_viewport(
                        command_buffer,
                        0,
                        &[(*framebuffer_data)._framebuffer_info._framebuffer_view_port],
                    );
                }
                if pipeline_dynamic_states.contains(&vk::DynamicState::SCISSOR) {
                    self._device.cmd_set_scissor(
                        command_buffer,
                        0,
                        &[(*framebuffer_data)._framebuffer_info._framebuffer_scissor_rect],
                    );
                }
            }
            self._device.cmd_bind_pipeline(command_buffer, pipeline_data._pipeline_bind_point, pipeline_handle);
        }
    }

    pub fn set_viewport_and_scissor(&self, command_buffer: CommandBuffer, viewport: vk::Viewport, scissor: vk::Rect2D) {
        unsafe {
            self._device.cmd_set_viewport(command_buffer, 0, &[viewport]);
            self._device.cmd_set_scissor(command_buffer, 0, &[scissor]);
        }
    }

    pub fn bind_descriptor_sets(
        &self,
        command_buffer: CommandBuffer,
        swapchain_index: u32,
        pipeline_binding_data: &PipelineBindingData,
        custom_descriptor_sets: Option<&SwapchainArray<vk::DescriptorSet>>,
    ) {
        let pipeline_layout = pipeline_binding_data.get_pipeline_layout();
        let pipeline_bind_point = pipeline_binding_data.get_pipeline_bind_point();
        let descriptor_sets: &SwapchainArray<vk::DescriptorSet> = match custom_descriptor_sets {
            Some(custom_descriptor_sets) => custom_descriptor_sets,
            None => &pipeline_binding_data._descriptor_sets,
        };
        if false == descriptor_sets.is_empty() {
            let dynamic_offsets: &[u32] = &[];
            unsafe {
                self._device.cmd_bind_descriptor_sets(
                    command_buffer,
                    pipeline_bind_point,
                    pipeline_layout,
                    0,
                    &[descriptor_sets[swapchain_index as usize]],
                    dynamic_offsets,
                );
            }
        }
    }

    pub fn update_descriptor_set(
        &self,
        swapchain_index: u32,
        pipeline_binding_data: &PipelineBindingData,
        descriptor_index: usize,
        descriptor_resource_info: &DescriptorResourceInfo,
    ) {
        let write_descriptor_sets: &Vec<vk::WriteDescriptorSet> =
            &pipeline_binding_data._write_descriptor_sets[swapchain_index as usize];
        let write_descriptor_set =
            descriptor::create_write_descriptor_set(write_descriptor_sets, descriptor_index, descriptor_resource_info);
        let descriptor_copies: &[vk::CopyDescriptorSet] = &[];
        unsafe {
            self._device.update_descriptor_sets(&[write_descriptor_set], descriptor_copies);
        }
    }

    pub fn update_descriptor_set_mut(
        &self,
        swapchain_index: u32,
        pipeline_binding_data: &mut PipelineBindingData,
        descriptor_index: usize,
        descriptor_resource_info: &DescriptorResourceInfo,
    ) {
        let write_descriptor_sets: &mut Vec<vk::WriteDescriptorSet> =
            &mut pipeline_binding_data._write_descriptor_sets[swapchain_index as usize];
        descriptor::update_write_descriptor_set(write_descriptor_sets, descriptor_index, descriptor_resource_info);
        let write_descriptor_set_offset = write_descriptor_sets[descriptor_index];
        let descriptor_copies: &[vk::CopyDescriptorSet] = &[];
        unsafe {
            self._device.update_descriptor_sets(&[write_descriptor_set_offset], descriptor_copies);
        }
    }

    fn upload_pipeline_push_constant_or_default(
        &self,
        command_buffer: CommandBuffer,
        pipeline_data: &PipelineData,
        push_constant_data: Option<&dyn PushConstant>,
    ) {
        if let Some(push_constant_data) = push_constant_data {
            self.upload_push_constant_data(command_buffer, pipeline_data, push_constant_data);
        } else {
            for default_push_constant in pipeline_data._push_constant_data_list.iter() {
                unsafe {
                    self._device.cmd_push_constants(
                        command_buffer,
                        pipeline_data._pipeline_layout,
                        default_push_constant._stage_flags,
                        default_push_constant._offset,
                        default_push_constant._push_constant.convert_to_bytes(),
                    );
                }
            }
        }
    }

    pub fn upload_push_constant_data(
        &self,
        command_buffer: CommandBuffer,
        pipeline_data: &PipelineData,
        push_constant_data: &dyn PushConstant,
    ) {
        let constants: &[u8] = push_constant_data.convert_to_bytes();
        self.upload_push_constant_bytes(command_buffer, pipeline_data, 0, constants);
    }

    pub fn upload_push_constant_bytes(
        &self,
        command_buffer: CommandBuffer,
        pipeline_data: &PipelineData,
        offset: u32,
        constants: &[u8],
    ) {
        unsafe {
            self._device.cmd_push_constants(
                command_buffer,
                pipeline_data._pipeline_layout,
                vk::ShaderStageFlags::ALL,
                offset,
                constants,
            );
        }
    }

    // pub fn upload_push_constant_data2<T>(&self, command_buffer: vk::CommandBuffer, pipeline_data: &PipelineData, push_constant_data: &T) {
    //     let constants: &[u8] = system::convert_to_bytes(push_constant_data);
    //     unsafe {
    //         self._device.cmd_push_constants(command_buffer, pipeline_data._pipeline_layout, vk::ShaderStageFlags::ALL, 0, constants);
    //     }
    // }

    pub fn dispatch_compute_pipeline(
        &self,
        command_buffer: CommandBuffer,
        group_count_x: u32,
        group_count_y: u32,
        group_count_z: u32,
    ) {
        unsafe {
            self._device.cmd_dispatch(
                command_buffer,
                1u32.max(group_count_x),
                1u32.max(group_count_y),
                1u32.max(group_count_z),
            );
        }
    }

    pub fn draw_elements(&self, command_buffer: CommandBuffer, geometry_data: &GeometryData) {
        self.draw_indexed(
            command_buffer,
            &[geometry_data._vertex_buffer_data._buffer],
            &[],
            1,
            geometry_data._index_buffer_data._buffer,
            geometry_data._vertex_index_count,
        );
    }

    pub fn draw_elements_instanced(
        &self,
        command_buffer: CommandBuffer,
        geometry_data: &GeometryData,
        instance_buffers: &[vk::Buffer],
        instance_count: u32,
    ) {
        self.draw_indexed(
            command_buffer,
            &[geometry_data._vertex_buffer_data._buffer],
            instance_buffers,
            instance_count,
            geometry_data._index_buffer_data._buffer,
            geometry_data._vertex_index_count,
        );
    }

    pub fn draw_indexed(
        &self,
        command_buffer: CommandBuffer,
        vertex_buffers: &[vk::Buffer],
        instance_buffers: &[vk::Buffer],
        instance_count: u32,
        index_buffer: vk::Buffer,
        index_count: u32,
    ) {
        unsafe {
            let offsets: &[vk::DeviceSize] = &[0];
            const FIRST_INDEX: u32 = 0;
            const VERTEX_OFFSET: i32 = 0;
            const FIRST_INSTANCE: u32 = 0;
            const VERTEX_BUFFER_BINDING_INDEX: u32 = 0;
            const INSTANCE_BUFFER_BINDING_INDEX: u32 = 1;
            self._device.cmd_bind_vertex_buffers(command_buffer, VERTEX_BUFFER_BINDING_INDEX, vertex_buffers, offsets);
            if false == instance_buffers.is_empty() {
                self._device.cmd_bind_vertex_buffers(
                    command_buffer,
                    INSTANCE_BUFFER_BINDING_INDEX,
                    instance_buffers,
                    offsets,
                );
            }
            self._device.cmd_bind_index_buffer(command_buffer, index_buffer, 0, vk::IndexType::UINT32);
            self._device.cmd_draw_indexed(
                command_buffer,
                index_count,
                instance_count,
                FIRST_INDEX,
                VERTEX_OFFSET,
                FIRST_INSTANCE,
            );
        }
    }

    pub fn end_render_pass(&self, command_buffer: CommandBuffer) {
        unsafe {
            self._device.cmd_end_render_pass(command_buffer);
        }
    }

    pub fn device_wait_idle(&self) {
        unsafe {
            self._device.device_wait_idle().expect("vkDeviceWaitIdle failed!");
        }
    }

    pub fn resize_window(&mut self, window_width: u32, window_height: u32) {
        log::info!("<< resizeWindow >>");
        self.device_wait_idle();
        self._gpu_profiler.reset_pending();

        let render_context_ref = ptr_as_ref(self);

        // destroy swapchain & graphics engine_resources
        self.destroy_framebuffer_and_descriptors();
        get_engine_resources_mut().unload_graphics_data_list(render_context_ref);
        self.destroy_render_targets();

        // recreate swapchain & graphics engine_resources
        self.recreate_swapchain(window_width, window_height);
        self.create_render_targets();
        get_engine_resources_mut().load_graphics_data_list(render_context_ref);
        self.save_pipeline_cache();
        get_scene_manager_mut().update_render_object_data_resources();
        get_scene_manager_mut().on_render_targets_recreated();
        get_renderer_data_mut().mark_cave_mural_dirty();
        self.prepare_framebuffer_and_descriptors();
        self.set_is_first_rendering(true);
    }

    pub fn can_recreate_swapchain(&self) -> bool {
        let details = swapchain::query_swapchain_support(&self._surface_instance, self._physical_device, self._surface);
        let extent = details._capabilities.current_extent;
        if extent.width != u32::MAX && (extent.width == 0 || extent.height == 0) {
            return false;
        }
        true
    }

    pub fn recreate_swapchain_only(&mut self, window_width: u32, window_height: u32) {
        log::info!("<< recreate_swapchain_only >>");
        self.device_wait_idle();

        let render_context_ref = ptr_as_ref(self);

        // destroy swapchain framebuffers
        get_engine_resources_mut().unload_framebuffer_data_list(render_context_ref);

        // recreate swapchain
        self.recreate_swapchain(window_width, window_height);

        // recreate render pass data create infos & framebuffers
        get_engine_resources_mut().unload_render_pass_data_create_infos(render_context_ref);
        get_engine_resources_mut().load_render_pass_data_create_infos(render_context_ref);
        get_engine_resources_mut().load_framebuffer_data_list(render_context_ref);
        // set_is_first_rendering(true) clears LightProbeColor* via clear_render_targets();
        // reset light probe timer and any in-flight heightmap gather so aborted frames never draw stale elements.
        get_renderer_data_mut().reset_render_light_probe_time();
        get_renderer_data_mut().mark_cave_mural_dirty();
        get_scene_manager_mut().on_render_targets_recreated();
        self.set_is_first_rendering(true);
    }

    pub fn recreate_swapchain(&mut self, window_width: u32, window_height: u32) {
        log::info!("<< recreateSwapChain >>");
        command_buffer::destroy_command_buffers(&self._device, self._command_pool, &self._command_buffers);
        swapchain::destroy_swapchain_data(&self._device, &self._swapchain_device, &self._swapchain_data);

        self._swapchain_support_details =
            swapchain::query_swapchain_support(&self._surface_instance, self._physical_device, self._surface);
        self._swapchain_data = swapchain::create_swapchain_data(
            &self._device,
            self.get_debug_utils(),
            &self._swapchain_device,
            self._surface,
            &self._swapchain_support_details,
            &self._queue_family_data_list,
            window_width,
            window_height,
            constants::get_engine_config()._enable_immediate_mode,
        );
        self._command_buffers = command_buffer::create_command_buffers(
            &self._device,
            self._command_pool,
            constants::SWAPCHAIN_IMAGE_COUNT as u32,
        );
    }

    pub fn present_swapchain(
        &self,
        command_buffers: &[CommandBuffer],
        fence: vk::Fence,
        image_available_semaphore: vk::Semaphore,
        render_finished_semaphore: vk::Semaphore,
    ) -> VkResult<bool> {
        let wait_semaphores = [image_available_semaphore];
        let wait_mask = [vk::PipelineStageFlags::COLOR_ATTACHMENT_OUTPUT];
        let signal_semaphores = [render_finished_semaphore];
        let submit_info = vk::SubmitInfo {
            wait_semaphore_count: wait_semaphores.len() as u32,
            p_wait_semaphores: wait_semaphores.as_ptr(),
            p_wait_dst_stage_mask: wait_mask.as_ptr(),
            command_buffer_count: command_buffers.len() as u32,
            p_command_buffers: command_buffers.as_ptr(),
            signal_semaphore_count: signal_semaphores.len() as u32,
            p_signal_semaphores: signal_semaphores.as_ptr(),
            ..Default::default()
        };

        unsafe {
            let fences = &[fence];
            self._device.reset_fences(fences).expect("failed to reset_fences");

            // vkQueueSubmit
            {
                let _label_render_effects = ScopedDebugLabel::create_scoped_queue_label(
                    self.get_debug_utils(),
                    self._queue_family_data_list._graphics_queue,
                    "vkQueueSubmit",
                );
                self._device
                    .queue_submit(self._queue_family_data_list._graphics_queue, &[submit_info], fence)
                    .expect("vkQueueSubmit failed!");
            }

            let present_wait_semaphores = [render_finished_semaphore];
            let swapchains = [self._swapchain_data._swapchain];
            let image_indices = [self._swapchain_index];
            let present_info = vk::PresentInfoKHR {
                wait_semaphore_count: present_wait_semaphores.len() as u32,
                p_wait_semaphores: present_wait_semaphores.as_ptr(),
                swapchain_count: swapchains.len() as u32,
                p_swapchains: swapchains.as_ptr(),
                p_image_indices: image_indices.as_ptr(),
                ..Default::default()
            };

            let is_swapchain_suboptimal: VkResult<bool> =
                self._swapchain_device.queue_present(self.get_present_queue(), &present_info);
            if let Err(present_error) = is_swapchain_suboptimal {
                if vk::Result::ERROR_OUT_OF_DATE_KHR == present_error || vk::Result::SUBOPTIMAL_KHR == present_error {
                    log::info!("queue_present returned: {:?}", present_error);
                } else {
                    log::error!("present_error: {:?}", present_error);
                }
            }

            is_swapchain_suboptimal
        }
    }

    pub fn upload_shader_buffer_data<T>(
        &self,
        command_buffer: CommandBuffer,
        swapchain_index: u32,
        shader_buffer_data: &ShaderBufferData,
        upload_data: &T,
    ) {
        let buffer_data = &shader_buffer_data._buffers[swapchain_index as usize];
        if shader_buffer_data._staging_buffers.is_some() {
            let staging_buffer_data = &shader_buffer_data._staging_buffers.as_ref().unwrap()[swapchain_index as usize];
            let upload_data_size = std::mem::size_of::<T>() as u64;
            buffer::upload_buffer_data(
                &self._device,
                staging_buffer_data,
                system::convert_to_bytes(upload_data),
            );
            buffer::copy_buffer(
                &self._device,
                command_buffer,
                staging_buffer_data._buffer,
                buffer_data._buffer,
                upload_data_size,
            );
        } else {
            buffer::upload_buffer_data(&self._device, buffer_data, system::convert_to_bytes(upload_data));
        }
    }

    pub fn update_shader_buffer_i32_at_offset(
        &self,
        command_buffer: CommandBuffer,
        swapchain_index: u32,
        shader_buffer_data: &ShaderBufferData,
        byte_offset: vk::DeviceSize,
        value: i32,
    ) {
        self.update_shader_buffer_bytes_at_offset(
            command_buffer,
            swapchain_index,
            shader_buffer_data,
            byte_offset,
            &value.to_ne_bytes(),
        );
    }

    pub fn update_shader_buffer_bytes_at_offset(
        &self,
        command_buffer: CommandBuffer,
        swapchain_index: u32,
        shader_buffer_data: &ShaderBufferData,
        byte_offset: vk::DeviceSize,
        bytes: &[u8],
    ) {
        let buffer_handle = shader_buffer_data._buffers[swapchain_index as usize]._buffer;
        unsafe {
            self._device.cmd_update_buffer(command_buffer, buffer_handle, byte_offset, bytes);
        }
        let barrier = vk::BufferMemoryBarrier::default()
            .src_access_mask(vk::AccessFlags::TRANSFER_WRITE)
            .dst_access_mask(vk::AccessFlags::UNIFORM_READ)
            .src_queue_family_index(vk::QUEUE_FAMILY_IGNORED)
            .dst_queue_family_index(vk::QUEUE_FAMILY_IGNORED)
            .buffer(buffer_handle)
            .offset(byte_offset)
            .size(bytes.len() as vk::DeviceSize);
        self.pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::TRANSFER,
            vk::PipelineStageFlags::VERTEX_SHADER
                | vk::PipelineStageFlags::FRAGMENT_SHADER
                | vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::DependencyFlags::empty(),
            &[],
            &[barrier],
            &[],
        );
    }

    pub fn upload_shader_buffer_data_offset<T>(
        &self,
        command_buffer: CommandBuffer,
        swapchain_index: u32,
        shader_buffer_data: &ShaderBufferData,
        upload_data: &T,
        offset: vk::DeviceSize,
    ) {
        let buffer_data = &shader_buffer_data._buffers[swapchain_index as usize];
        if shader_buffer_data._staging_buffers.is_some() {
            let staging_buffer_data = &shader_buffer_data._staging_buffers.as_ref().unwrap()[swapchain_index as usize];
            let upload_data_size = std::mem::size_of::<T>() as u64;
            buffer::upload_buffer_data_offset(
                &self._device,
                staging_buffer_data,
                system::convert_to_bytes(upload_data),
                offset,
            );
            buffer::copy_buffer_offset(
                &self._device,
                command_buffer,
                staging_buffer_data._buffer,
                offset,
                buffer_data._buffer,
                offset,
                upload_data_size,
            );
        } else {
            buffer::upload_buffer_data_offset(
                &self._device,
                buffer_data,
                system::convert_to_bytes(upload_data),
                offset,
            );
        }
    }

    pub fn upload_shader_buffer_data_list<T: Copy>(
        &self,
        command_buffer: CommandBuffer,
        swapchain_index: u32,
        shader_buffer_data: &ShaderBufferData,
        upload_data: &[T],
    ) {
        let buffer_data = &shader_buffer_data._buffers[swapchain_index as usize];
        if shader_buffer_data._staging_buffers.is_some() {
            let staging_buffer_data = &shader_buffer_data._staging_buffers.as_ref().unwrap()[swapchain_index as usize];
            let upload_data_size = std::mem::size_of::<T>() as u64 * upload_data.len() as u64;
            buffer::upload_buffer_data(&self._device, staging_buffer_data, upload_data);
            buffer::copy_buffer(
                &self._device,
                command_buffer,
                staging_buffer_data._buffer,
                buffer_data._buffer,
                upload_data_size,
            );
        } else {
            buffer::upload_buffer_data(&self._device, buffer_data, upload_data);
        }
    }

    pub fn read_shader_buffer_data_list<T: Copy>(
        &self,
        swapchain_index: u32,
        shader_buffer_data: &ShaderBufferData,
        read_offset: u32,
        read_data: &mut [T],
    ) {
        let buffer_data = &shader_buffer_data._buffers[swapchain_index as usize];
        buffer::read_buffer_data(&self._device, buffer_data, read_offset, read_data);
    }

    pub fn upload_shader_buffer_data_list_offset<T: Copy>(
        &self,
        command_buffer: CommandBuffer,
        swapchain_index: u32,
        shader_buffer_data: &ShaderBufferData,
        upload_data: &[T],
        offset: vk::DeviceSize,
    ) {
        let buffer_data = &shader_buffer_data._buffers[swapchain_index as usize];
        if shader_buffer_data._staging_buffers.is_some() {
            let staging_buffer_data = &shader_buffer_data._staging_buffers.as_ref().unwrap()[swapchain_index as usize];
            let upload_data_size = std::mem::size_of::<T>() as u64 * upload_data.len() as u64;
            buffer::upload_buffer_data_offset(&self._device, staging_buffer_data, upload_data, offset);
            buffer::copy_buffer_offset(
                &self._device,
                command_buffer,
                staging_buffer_data._buffer,
                offset,
                buffer_data._buffer,
                offset,
                upload_data_size,
            );
        } else {
            buffer::upload_buffer_data_offset(&self._device, buffer_data, upload_data, offset);
        }
    }

    pub fn render_scene(
        &mut self,
        scene_manager: &mut SceneManager<'a>,
        debug_line_manager: &mut DebugLineManager,
        font_manager: &mut FontManager,
        ui_manager: &mut UIManager,
        delta_time: f64,
        time_data: &mut TimeData,
    ) {
        unsafe {
            let elapsed_time = time_data._elapsed_time;
            let elapsed_frame = time_data._elapsed_frame;

            // frame index
            let frame_index = self._frame_index as usize;
            let frame_fence = self._frame_fences[frame_index];
            let image_available_semaphore = self._image_available_semaphores[frame_index];
            let render_finished_semaphore = self._render_finished_semaphores[frame_index];

            // Wait for GPU to finish previous frame using this frame_fence
            {
                let _prof = crate::utilities::scope_profiler::cpu_profile_scope("VkFenceWait");
                self._device.wait_for_fences(&[frame_fence], true, u64::MAX).expect("vkWaitForFences failed!");
                self.flush_deferred_destroy_buffers(frame_index);
                self._gpu_profiler.resolve_frame_results(&self._device, frame_index);
            }

            // Begin Render
            let acquire_next_image_result: VkResult<(u32, bool)> = {
                let _prof = crate::utilities::scope_profiler::cpu_profile_scope("VkAcquireImage");
                self._swapchain_device.acquire_next_image(
                    self._swapchain_data._swapchain,
                    u64::MAX,
                    image_available_semaphore,
                    vk::Fence::null(),
                )
            };

            let (swapchain_index, is_swapchain_suboptimal) = match acquire_next_image_result {
                Ok((index, is_suboptimal)) => {
                    self._swapchain_index = index;
                    (index, is_suboptimal)
                }
                Err(vk::Result::ERROR_OUT_OF_DATE_KHR) => {
                    log::info!("acquire_next_image returned ERROR_OUT_OF_DATE_KHR, recreating swapchain.");
                    self.set_need_recreate_swapchain(true);
                    return;
                }
                Err(err) => {
                    log::error!("acquire_next_image failed with error: {:?}", err);
                    self.set_need_recreate_swapchain(true);
                    return;
                }
            };

            if is_swapchain_suboptimal {
                log::debug!("acquire_next_image returned SUBOPTIMAL_KHR");
            }

            let mut active_screenshot: Option<(PendingScreenshotRequest, buffer::BufferData, u32, u32, vk::Format)> =
                None;

            let present_result: vk::Result = if (swapchain_index as usize) < self._command_buffers.len() {
                // Begin command buffer
                let command_buffer = self._command_buffers[swapchain_index as usize];
                {
                    let _prof = crate::utilities::scope_profiler::cpu_profile_scope("Render.RecordCmd");
                    let command_buffer_begin_info = vk::CommandBufferBeginInfo {
                        flags: vk::CommandBufferUsageFlags::ONE_TIME_SUBMIT,
                        ..Default::default()
                    };
                    self._device
                        .begin_command_buffer(command_buffer, &command_buffer_begin_info)
                        .expect("vkBeginCommandBuffer failed!");

                    self._gpu_profiler.begin_frame(
                        &self._device,
                        command_buffer,
                        frame_index,
                        constants::is_show_gpu_profiler(),
                    );

                    // renderer - render_scene
                    get_renderer_data_mut().render_scene(
                        command_buffer,
                        frame_index,
                        swapchain_index,
                        &self,
                        scene_manager,
                        debug_line_manager,
                        font_manager,
                        ui_manager,
                        elapsed_time,
                        delta_time,
                        elapsed_frame,
                    );

                    if let Some(req) = self._pending_screenshot.take() {
                        let extent = self._swapchain_data._swapchain_extent;
                        if !self._swapchain_data._supports_transfer_src {
                            let _ = req._result_tx.send(Err("Swapchain does not support TRANSFER_SRC".to_string()));
                        } else if extent.width == 0 || extent.height == 0 {
                            let _ = req._result_tx.send(Err("Swapchain extent is zero".to_string()));
                        } else if (swapchain_index as usize) >= self._swapchain_data._swapchain_images.len() {
                            let _ = req._result_tx.send(Err("Swapchain index out of bounds".to_string()));
                        } else {
                            let width = extent.width;
                            let height = extent.height;
                            let byte_size = (width as u64) * (height as u64) * 4;
                            let staging_buffer = buffer::create_buffer_data(
                                &self._device,
                                &self._device_memory_properties,
                                self.get_debug_utils(),
                                "screenshot_readback_staging",
                                byte_size,
                                vk::BufferUsageFlags::TRANSFER_DST,
                                vk::MemoryPropertyFlags::HOST_VISIBLE | vk::MemoryPropertyFlags::HOST_COHERENT,
                            );
                            let swapchain_image = self._swapchain_data._swapchain_images[swapchain_index as usize];
                            let subresource_range = vk::ImageSubresourceRange {
                                aspect_mask: vk::ImageAspectFlags::COLOR,
                                base_mip_level: 0,
                                level_count: 1,
                                base_array_layer: 0,
                                layer_count: 1,
                            };
                            let to_transfer_barrier = vk::ImageMemoryBarrier {
                                src_access_mask: vk::AccessFlags::COLOR_ATTACHMENT_WRITE,
                                dst_access_mask: vk::AccessFlags::TRANSFER_READ,
                                old_layout: vk::ImageLayout::PRESENT_SRC_KHR,
                                new_layout: vk::ImageLayout::TRANSFER_SRC_OPTIMAL,
                                src_queue_family_index: vk::QUEUE_FAMILY_IGNORED,
                                dst_queue_family_index: vk::QUEUE_FAMILY_IGNORED,
                                image: swapchain_image,
                                subresource_range,
                                ..Default::default()
                            };
                            let copy_region = vk::BufferImageCopy {
                                buffer_offset: 0,
                                buffer_row_length: 0,
                                buffer_image_height: 0,
                                image_subresource: vk::ImageSubresourceLayers {
                                    aspect_mask: vk::ImageAspectFlags::COLOR,
                                    mip_level: 0,
                                    base_array_layer: 0,
                                    layer_count: 1,
                                },
                                image_offset: vk::Offset3D { x: 0, y: 0, z: 0 },
                                image_extent: vk::Extent3D {
                                    width,
                                    height,
                                    depth: 1,
                                },
                            };
                            let to_present_barrier = vk::ImageMemoryBarrier {
                                src_access_mask: vk::AccessFlags::TRANSFER_READ,
                                dst_access_mask: vk::AccessFlags::empty(),
                                old_layout: vk::ImageLayout::TRANSFER_SRC_OPTIMAL,
                                new_layout: vk::ImageLayout::PRESENT_SRC_KHR,
                                src_queue_family_index: vk::QUEUE_FAMILY_IGNORED,
                                dst_queue_family_index: vk::QUEUE_FAMILY_IGNORED,
                                image: swapchain_image,
                                subresource_range,
                                ..Default::default()
                            };
                            let buffer_barrier = vk::BufferMemoryBarrier {
                                src_access_mask: vk::AccessFlags::TRANSFER_WRITE,
                                dst_access_mask: vk::AccessFlags::HOST_READ,
                                src_queue_family_index: vk::QUEUE_FAMILY_IGNORED,
                                dst_queue_family_index: vk::QUEUE_FAMILY_IGNORED,
                                buffer: staging_buffer._buffer,
                                offset: 0,
                                size: vk::WHOLE_SIZE,
                                ..Default::default()
                            };
                            self._device.cmd_pipeline_barrier(
                                command_buffer,
                                vk::PipelineStageFlags::COLOR_ATTACHMENT_OUTPUT,
                                vk::PipelineStageFlags::TRANSFER,
                                vk::DependencyFlags::empty(),
                                &[],
                                &[],
                                &[to_transfer_barrier],
                            );
                            self._device.cmd_copy_image_to_buffer(
                                command_buffer,
                                swapchain_image,
                                vk::ImageLayout::TRANSFER_SRC_OPTIMAL,
                                staging_buffer._buffer,
                                &[copy_region],
                            );
                            self._device.cmd_pipeline_barrier(
                                command_buffer,
                                vk::PipelineStageFlags::TRANSFER,
                                vk::PipelineStageFlags::BOTTOM_OF_PIPE,
                                vk::DependencyFlags::empty(),
                                &[],
                                &[],
                                &[to_present_barrier],
                            );
                            self._device.cmd_pipeline_barrier(
                                command_buffer,
                                vk::PipelineStageFlags::TRANSFER,
                                vk::PipelineStageFlags::HOST,
                                vk::DependencyFlags::empty(),
                                &[],
                                &[buffer_barrier],
                                &[],
                            );
                            active_screenshot = Some((
                                req,
                                staging_buffer,
                                width,
                                height,
                                self._swapchain_data._swapchain_image_format,
                            ));
                        }
                    }

                    self._gpu_profiler.end_frame(&self._device, command_buffer, frame_index);

                    // End command buffer
                    self._device.end_command_buffer(command_buffer).expect("vkEndCommandBuffer failed!");
                }

                // End Render
                if self.is_first_rendering() {
                    self.set_is_first_rendering(false);
                }

                let present_time = time_data.get_current_time();
                let present_swapchain_result = {
                    let _prof = crate::utilities::scope_profiler::cpu_profile_scope("VkSubmitPresent");
                    self.present_swapchain(
                        &[command_buffer],
                        frame_fence,
                        image_available_semaphore,
                        render_finished_semaphore,
                    )
                };
                time_data._acc_present_time += time_data.get_current_time() - present_time;

                if let Some((req, staging_buffer, width, height, format)) = active_screenshot.take() {
                    let wait_res = self._device.wait_for_fences(&[frame_fence], true, u64::MAX);
                    let result = if let Err(err) = wait_res {
                        Err(format!("wait_for_fences failed during screenshot: {:?}", err))
                    } else {
                        let byte_len = (width as usize) * (height as usize) * 4;
                        let mut raw_bytes = vec![0u8; byte_len];
                        buffer::read_buffer_data(&self._device, &staging_buffer, 0, &mut raw_bytes);
                        if let Err(err) = convert_swapchain_pixels_to_rgba(&mut raw_bytes, format) {
                            Err(err)
                        } else {
                            if let Some(parent) = req._path.parent() {
                                if !parent.as_os_str().is_empty() {
                                    let _ = std::fs::create_dir_all(parent);
                                }
                            }
                            match image::RgbaImage::from_raw(width, height, raw_bytes) {
                                Some(img) => img
                                    .save(&req._path)
                                    .map(|_| (width, height))
                                    .map_err(|err| format!("Failed to save screenshot PNG: {}", err)),
                                None => Err("Failed to construct RgbaImage from swapchain pixels".to_string()),
                            }
                        }
                    };
                    buffer::destroy_buffer_data(&self._device, &staging_buffer);
                    let _ = req._result_tx.send(result);
                }

                match present_swapchain_result {
                    Ok(is_swapchain_suboptimal) => {
                        if is_swapchain_suboptimal {
                            vk::Result::SUBOPTIMAL_KHR
                        } else {
                            vk::Result::SUCCESS
                        }
                    }
                    Err(err) => err,
                }
            } else {
                log::error!(
                    "Invalid swapchain_index: {}, command_buffers len: {}",
                    swapchain_index,
                    self._command_buffers.len()
                );
                vk::Result::ERROR_OUT_OF_DATE_KHR
            };

            // log only when the present result changes to avoid per-frame log spam
            if self._last_present_result != present_result {
                match present_result {
                    vk::Result::SUCCESS | vk::Result::ERROR_OUT_OF_DATE_KHR | vk::Result::SUBOPTIMAL_KHR => {
                        log::info!(
                            "present swapchain result changed: {:?} -> {:?}",
                            self._last_present_result,
                            present_result
                        );
                    }
                    _ => {
                        log::error!("present swapchain result: {:?}", present_result);
                    }
                }
                self._last_present_result = present_result;
            }

            match present_result {
                vk::Result::SUCCESS => {
                    self._is_suboptimal_recreate_requested = false;
                }
                vk::Result::ERROR_OUT_OF_DATE_KHR => {
                    log::info!("present swapchain returned ERROR_OUT_OF_DATE_KHR, recreating swapchain.");
                    self.set_need_recreate_swapchain(true);
                }
                vk::Result::SUBOPTIMAL_KHR => {
                    // recreate only once; if it is still suboptimal after recreation (e.g. focus lost), keep rendering
                    if !self._is_suboptimal_recreate_requested {
                        log::info!("present swapchain returned SUBOPTIMAL_KHR, recreating swapchain once.");
                        self._is_suboptimal_recreate_requested = true;
                        self.set_need_recreate_swapchain(true);
                    }
                }
                _ => {}
            }

            self._frame_index = (self._frame_index + 1) % (constants::MAX_FRAME_COUNT as i32);
            self._elapsed_frame += 1;
        }
    }

    // renderer interface
    pub fn is_first_rendering(&self) -> bool {
        self._is_first_rendering
    }

    pub fn set_is_first_rendering(&mut self, is_first_rendering: bool) {
        log::info!("set_is_first_rendering: {}", is_first_rendering);
        self._is_first_rendering = is_first_rendering;
        if is_first_rendering {
            self.get_renderer_data_mut()._need_precompute_environment = true;
        }
    }

    pub fn get_render_frame(&self) -> u64 {
        self._elapsed_frame
    }

    pub fn prepare_framebuffer_and_descriptors(&self) {
        log::info!("RendererContext::prepare_framebuffer_and_descriptors");
        get_renderer_data_mut().prepare_framebuffer_and_descriptors(self.get_device(), self.get_debug_utils());
    }

    pub fn destroy_framebuffer_and_descriptors(&self) {
        log::info!("RendererContext::destroy_framebuffer_and_descriptors");
        get_renderer_data_mut().destroy_framebuffer_and_descriptors(self.get_device());
    }

    pub fn get_shader_buffer_data_from_str(&self, buffer_data_name: &str) -> &ShaderBufferData<'_> {
        get_renderer_data().get_shader_buffer_data_from_str(buffer_data_name)
    }

    pub fn get_sampler_from_str(&self, sampler_name: &str) -> &vk::Sampler {
        self._image_samplers.get_sampler_from_str(sampler_name)
    }

    pub fn get_global_samplers(&self) -> &[vk::Sampler; image_sampler::GLOBAL_SAMPLER_COUNT] {
        self._image_samplers.get_global_samplers()
    }

    pub fn get_render_target_from_str(&self, render_target_type_str: &str) -> &TextureData {
        get_renderer_data().get_render_target_from_str(render_target_type_str)
    }

    pub fn get_render_pass_data_create_infos(&self) -> Vec<RenderPassDataCreateInfo> {
        get_renderer_data().get_render_pass_data_create_infos()
    }

    pub fn destroy_image_samplers(&self) {
        log::info!("destroy_image_samplers");
        self.get_image_sampler_data_mut().destroy_image_samplers(self.get_device());
    }

    pub fn create_render_targets(&self) {
        log::info!("create_render_targets");
        get_renderer_data_mut().create_render_targets(self);
    }

    pub fn destroy_render_targets(&self) {
        log::info!("destroy_render_targets");
        get_renderer_data_mut().destroy_render_targets(self.get_device());
    }

    pub fn destroy_uniform_buffers(&self) {
        get_renderer_data_mut().destroy_uniform_buffers(self.get_device());
    }

    pub fn request_screenshot(
        &mut self,
        path: std::path::PathBuf,
        result_tx: std::sync::mpsc::Sender<Result<(u32, u32), String>>,
    ) {
        if let Some(prev) = self._pending_screenshot.replace(PendingScreenshotRequest {
            _path: path,
            _result_tx: result_tx,
        }) {
            let _ = prev._result_tx.send(Err("Replaced by newer screenshot request".to_string()));
        }
    }
}

#[cfg(test)]
mod screenshot_tests {
    use super::*;

    #[test]
    fn test_convert_swapchain_pixels_to_rgba_bgra() {
        let mut pixels = vec![10u8, 20, 30, 128, 40, 50, 60, 0];
        assert!(convert_swapchain_pixels_to_rgba(&mut pixels, vk::Format::B8G8R8A8_SRGB).is_ok());
        assert_eq!(pixels, vec![30, 20, 10, 255, 60, 50, 40, 255]);
    }

    #[test]
    fn test_convert_swapchain_pixels_to_rgba_rgba() {
        let mut pixels = vec![10u8, 20, 30, 12];
        assert!(convert_swapchain_pixels_to_rgba(&mut pixels, vk::Format::R8G8B8A8_UNORM).is_ok());
        assert_eq!(pixels, vec![10, 20, 30, 255]);
    }

    #[test]
    fn test_convert_swapchain_pixels_to_rgba_unsupported() {
        let mut pixels = vec![0u8; 4];
        assert!(convert_swapchain_pixels_to_rgba(&mut pixels, vk::Format::R16G16B16A16_SFLOAT).is_err());
    }
}
