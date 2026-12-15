mod audio_effect_font;
mod entry_gc;
mod material_render;
mod mesh_model_texture;

pub use entry_gc::*;

use std::collections::{HashMap, HashSet};
use std::fs::{self, File};
use std::io::prelude::*;
use std::path::{Path, PathBuf};
use std::time::SystemTime;

use ash::vk;
use bincode;
use byteorder::{LittleEndian, ReadBytesExt};
use image::{self, GenericImageView};
use nalgebra::Vector3;
use serde::{Deserialize, Serialize};
use serde_json::{self, Value};

use crate::audio::audio_manager::{AudioBankCreateInfo, AudioBankData, AudioData};
use crate::constants;
use crate::core::engine_service_locator::{get_engine_resources, get_renderer_context};
use crate::effect::effect_data::{EffectData, EffectDataCreateInfo, EmitterData, EmitterDataCreateInfo};
use crate::renderer::renderer_context::RendererContext;
use crate::resource::async_loader::{AsyncLoadRequest, AsyncLoadResult, AsyncResourceLoader, LoadPriority};
use crate::resource::collada_loader::Collada;
use crate::resource::gltf_loader::GLTF;
use crate::resource::obj_loader::WaveFrontOBJ;
use crate::resource::texture_cooker::{self, EXT_TEXTURE_DDS};
use crate::resource::texture_generator;
use crate::scene::animation::AnimationLayerData;
use crate::scene::dynamic_font_atlas::DYNAMIC_FONT_ATLAS_SIZE;
use crate::scene::font::FontData;
use crate::scene::material::MaterialData;
use crate::scene::material_instance::{MaterialInstanceData, PipelineBindingDataCreateInfo};
use crate::scene::mesh::{MeshData, MeshDataCreateInfo};
use crate::scene::model::{ModelData, ModelDataInfo};
use crate::scene::scene_manager::SceneDataCreateInfo;
use crate::utilities::system::{self, RcRefCell, newRcRefCell, ptr_as_ref};
use crate::vulkan_context::descriptor::{
    self, DescriptorData, DescriptorResourceInfo, DescriptorResourceType, DescriptorSetLayoutCacheKey,
};
use crate::vulkan_context::framebuffer::{self, FramebufferData};
use crate::vulkan_context::geometry_buffer::{self, GeometryData};
use crate::vulkan_context::render_pass::{
    self, PipelineDataCreateInfo, RenderPassData, RenderPassDataCreateInfo, RenderPassPipelineData,
};
use crate::vulkan_context::texture::{TextureCreateInfo, TextureData};

pub const USE_JSON_FOR_MESH: bool = false;
pub const LOAD_FROM_EXTERNAL_FOR_MESH: bool = true;

pub const APPLICATION_RESOURCE_PATH: &str = "resources";
pub const ENGINE_RESOURCE_PATH: &str = "resources/engine_resources";
pub const ENGINE_RESOURCE_SOURCE_PATH: &str = "RustEngine3D/engine_resources";

pub const ANIMATION_LAYER_DIRECTORY: &str = "animation_layers";
pub const AUDIO_DIRECTORY: &str = "externals/sounds";
pub const AUDIO_BANK_DIRECTORY: &str = "sound_banks";
pub const EFFECT_DIRECTORY: &str = "effects";
pub const FONT_SOURCE_DIRECTORY: &str = "externals/fonts";
pub const FONT_DIRECTORY: &str = "fonts";
pub const FONT_TEXTURE_DIRECTORY: &str = "externals/textures/fonts";
pub const MATERIAL_DIRECTORY: &str = "materials";
pub const MATERIAL_INSTANCE_DIRECTORY: &str = "material_instances";
pub const MESH_SOURCE_DIRECTORY: &str = "meshes"; // "externals/meshes";
pub const MESH_DIRECTORY: &str = "meshes";
pub const MODEL_DIRECTORY: &str = "models";
pub const TEXTURE_SOURCE_DIRECTORY: &str = "externals/textures";
pub const TEXTURE_DIRECTORY: &str = "textures";
pub const SHADER_CACHE_DIRECTORY: &str = "shader_caches";
pub const SHADER_DIRECTORY: &str = "shaders";
pub const SCENE_DIRECTORY: &str = "scenes";

pub const EXT_ANIMATION_LAYER: &str = "layer";
pub const EXT_AUDIO_SOURCE: [&str; 3] = ["wav", "mp3", "ogg"];
pub const EXT_AUDIO_BANK: &str = "bank";
pub const EXT_EFFECT: &str = "effect";
pub const EXT_FONT_SOURCE: [&str; 1] = ["ttf"];
pub const EXT_FONT: &str = "font";
pub const EXT_FONT_TEXTURE: &str = "png";
pub const EXT_OBJ: &str = "obj";
pub const EXT_COLLADA: &str = "dae";
pub const EXT_GLTF_BINARY: &str = "glb";
pub const EXT_GLTF: &str = "gltf";
pub const EXT_MESH_SOURCE: [&str; 3] = [EXT_OBJ, EXT_COLLADA, EXT_GLTF];
pub const EXT_META_FILE: &str = "meta";
pub const EXT_JSON: &str = "json";
pub const EXT_MATERIAL: &str = "mat";
pub const EXT_MATERIAL_INSTANCE: &str = "matinst";
pub const EXT_MESH: &str = "mesh";
pub const EXT_MODEL: &str = "model";
pub const EXT_IMAGE_SOURCE: [&str; 5] = ["jpeg", "jpg", "png", "tga", "bmp"];
pub const EXT_TEXTURE_CUBE: &str = "cube";
pub const EXT_TEXTURE_2D_ARRAY: &str = "2darray";
pub const EXT_TEXTURE_3D: &str = "3d";
pub const EXT_TEXTURE: [&str; 1] = ["texture"];
pub const EXT_SCENE: &str = "scene";

pub const DEFAULT_ANIMATION_LAYER_NAME: &str = "default";
pub const DEFAULT_AUDIO_NAME: &str = "default";
pub const DEFAULT_AUDIO_BANK_NAME: &str = "default";
pub const DEFAULT_EFFECT_NAME: &str = "default";
pub const DEFAULT_EFFECT_MATERIAL_INSTANCE_NAME: &str = "effect/render_particle";
pub const DEFAULT_FONT_NAME: &str = "UbuntuSansMono-Regular_Basic_Latin";
pub const DEFAULT_RENDER_FONT_MATERIAL_INSTANCE_NAME: &str = "ui/render_font";
pub const DEFAULT_RENDER_UI_MATERIAL_INSTANCE_NAME: &str = "ui/render_ui";
pub const TEXTURE_FONT_MATERIAL_PARAMETER_NAME: &str = "texture_font";
pub const DEFAULT_MESH_NAME: &str = "quad";
pub const DEFAULT_MODEL_NAME: &str = "quad";
pub const DEFAULT_TEXTURE_NAME: &str = "common/default";
pub const DEFAULT_MATERIAL_INSTANCE_NAME: &str = "default";
pub const DEFAULT_RENDER_PASS_NAME: &str = "render_pass_static_opaque";

pub type CallbackLoadRenderPassCreateInfo =
    fn(renderer_context: &RendererContext, render_pass_data_create_info_map: &mut RenderPassDataCreateInfoMap);

pub struct EngineResources<'a> {
    pub _relative_resource_file_path_map: HashMap<PathBuf, PathBuf>,
    pub _engine_relative_resource_paths: HashSet<PathBuf>,
    pub _animation_layer_data_map: AnimationLayerDataMap,
    pub _audio_data_map: ResourceEntryMap<AudioData>,
    pub _audio_bank_data_map: ResourceEntryMap<AudioBankData>,
    pub _audio_bank_manifest_cache: std::cell::RefCell<HashMap<String, Vec<String>>>,
    pub _effect_data_map: EffectDataMap<'a>,
    pub _font_data_map: FontDataMap,
    pub _mesh_data_map: MeshDataMap,
    pub _model_data_map: ModelDataMap<'a>,
    pub _texture_data_map: TextureDataMap,
    pub _framebuffer_data_list_map: FramebufferDataListMap<'a>,
    pub _render_pass_data_map: RenderPassDataMap<'a>,
    pub _render_pass_data_create_info_map: RenderPassDataCreateInfoMap,
    pub _scene_data_create_infos_map: SceneDataCreateInfoMap,
    pub _material_data_map: MaterialDataMap<'a>,
    pub _material_instance_data_map: MaterialInstanceDataMap<'a>,
    pub _descriptor_data_map: DescriptorDataMap<'a>,
    pub _descriptor_set_layout_cache: HashMap<DescriptorSetLayoutCacheKey, vk::DescriptorSetLayout>,
    pub _gc_check_timer: f32,
    pub _gc_timeout_sec: f32,
    pub _callback_load_render_pass_create_infos: *const CallbackLoadRenderPassCreateInfo,
    pub _async_loader: Option<AsyncResourceLoader>,
    pub _vram_budget_bytes: usize,
    pub _enable_budget_gc: bool,
    pub _async_load_time_slice_ms: f32,
    pub _async_load_max_items_per_frame: usize,
    pub _total_gc_evicted_count: u64,
    pub _last_async_processed_count: u32,
    pub _last_async_process_duration_ms: f32,
    pub _is_deferred_resources_loaded: bool,
}

fn walk_directory_recursive(
    dir: &Path,
    include_extensions: &[&str],
    ignore_extensions: &[&str],
    out_contents: &mut Vec<PathBuf>,
) {
    let contents = fs::read_dir(dir).unwrap();
    for content in contents {
        let content = content.unwrap().path();
        if content.is_dir() {
            walk_directory_recursive(&content, include_extensions, ignore_extensions, out_contents);
        } else {
            let ext = content.extension();
            if !ignore_extensions.is_empty()
                && ext.is_some()
                && ignore_extensions.contains(&ext.unwrap().to_str().unwrap())
            {
                continue;
            } else if !include_extensions.is_empty()
                && ext.is_some()
                && !include_extensions.contains(&ext.unwrap().to_str().unwrap())
            {
                continue;
            }

            let path_string = content.to_string_lossy().replace("\\", "/");
            out_contents.push(PathBuf::from(path_string));
        }
    }
}

pub fn walk_directory(dir: &Path, include_extensions: &[&str], ignore_extensions: &[&str]) -> Vec<PathBuf> {
    let mut out_contents: Vec<PathBuf> = Vec::new();
    walk_directory_recursive(dir, include_extensions, ignore_extensions, &mut out_contents);
    out_contents
}

pub fn get_resource_data_must<'a, T>(
    resource_type: &str,
    resource_data_map: &'a ResourceDataContainer<T>,
    resource_name: &str,
) -> &'a RcRefCell<T> {
    if let Some(resource) = resource_data_map.get(resource_name) {
        return resource;
    };
    panic!("not found {}: {:?}", resource_type, resource_name);
}

pub fn get_resource_data<'a, T>(
    resource_type: &str,
    resource_data_map: &'a ResourceDataContainer<T>,
    resource_name: &str,
    default_resource_name: &str,
) -> &'a RcRefCell<T> {
    let maybe_data = resource_data_map.get(resource_name);
    match maybe_data {
        None => {
            log::error!("not found {}: {}", resource_type, resource_name);
            resource_data_map.get(default_resource_name).unwrap()
        }
        _ => maybe_data.unwrap(),
    }
}

pub fn get_resource_entry_data_must<'a, T, F>(
    resource_type: &str,
    entry_map: &'a ResourceEntryMap<T>,
    resource_name: &str,
    loader: F,
) -> &'a RcRefCell<T>
where
    F: FnOnce(&str, &MetaData) -> Option<T>,
{
    if let Some(entry) = entry_map.get(resource_name) {
        if let Some(data) = entry.get_or_load_ref(loader) {
            return data;
        }
        panic!("Failed to load {}: {:?}", resource_type, resource_name);
    }
    panic!("not found {}: {:?}", resource_type, resource_name);
}

pub fn get_resource_entry_data<'a, T, F>(
    resource_type: &str,
    entry_map: &'a ResourceEntryMap<T>,
    resource_name: &str,
    default_resource_name: &str,
    loader: F,
) -> &'a RcRefCell<T>
where
    F: Fn(&str, &MetaData) -> Option<T>,
{
    if let Some(entry) = entry_map.get(resource_name) {
        if let Some(data) = entry.get_or_load_ref(&loader) {
            return data;
        }

        if LOG_RESOURCE_FALLBACK {
            log::error!(
                "Failed to load {}: {}, fallback to {}",
                resource_type,
                resource_name,
                default_resource_name
            );
        }
    } else {
        if LOG_RESOURCE_FALLBACK {
            log::error!(
                "not found {}: {}, fallback to {}",
                resource_type,
                resource_name,
                default_resource_name
            );
        }
    }

    if let Some(default_entry) = entry_map.get(default_resource_name) {
        if let Some(data) = default_entry.get_or_load_ref(&loader) {
            return data;
        }
    }
    panic!("not found default {}: {:?}", resource_type, default_resource_name);
}

pub fn get_resource_name_from_file_path(resource_directory: &PathBuf, resource_file_path: &PathBuf) -> String {
    let mut resource_name = PathBuf::from(resource_file_path.parent().unwrap());
    resource_name.push(resource_file_path.file_stem().unwrap());

    let mut resource_root_path: PathBuf;
    if resource_file_path.starts_with(ENGINE_RESOURCE_PATH) {
        resource_root_path = PathBuf::from(ENGINE_RESOURCE_PATH);
    } else {
        resource_root_path = PathBuf::from(APPLICATION_RESOURCE_PATH);
    }
    resource_root_path.push(resource_directory);

    let resource_name = String::from(system::get_relative_path(&resource_root_path, &resource_name).to_str().unwrap());
    resource_name.replace("\\", "/")
}

pub fn get_unique_resource_name<T>(
    resource_map: &HashMap<String, T>,
    resource_directory: &PathBuf,
    resource_file_path: &PathBuf,
) -> String {
    let resource_name = get_resource_name_from_file_path(resource_directory, resource_file_path);
    system::generate_unique_name(resource_map, &resource_name)
}

pub fn get_resource_file_path(
    resource_root_path: &str,
    resource_directory: &str,
    resource_name: &String,
    resource_ext: &str,
) -> PathBuf {
    let mut resource_file_path: PathBuf = PathBuf::from(resource_root_path);
    resource_file_path.push(resource_directory);
    resource_file_path.push(resource_name);
    resource_file_path.set_extension(resource_ext);
    resource_file_path
}

pub fn make_engine_resource_file_path(file_name: &str) -> PathBuf {
    PathBuf::from(ENGINE_RESOURCE_PATH).join(file_name)
}

pub fn make_application_resource_file_path(file_name: &str) -> PathBuf {
    PathBuf::from(APPLICATION_RESOURCE_PATH).join(file_name)
}

impl<'a> EngineResources<'a> {
    pub fn create_engine_resources(
        callback_load_render_pass_create_info: *const CallbackLoadRenderPassCreateInfo,
    ) -> Box<EngineResources<'a>> {
        let mut engine_resource = Box::new(EngineResources {
            _relative_resource_file_path_map: HashMap::new(),
            _engine_relative_resource_paths: HashSet::new(),
            _animation_layer_data_map: AnimationLayerDataMap::default(),
            _audio_data_map: ResourceEntryMap::new(),
            _audio_bank_data_map: ResourceEntryMap::new(),
            _audio_bank_manifest_cache: std::cell::RefCell::new(HashMap::new()),
            _effect_data_map: EffectDataMap::default(),
            _font_data_map: FontDataMap::default(),
            _mesh_data_map: MeshDataMap::default(),
            _model_data_map: ModelDataMap::default(),
            _texture_data_map: TextureDataMap::default(),
            _framebuffer_data_list_map: FramebufferDataListMap::default(),
            _render_pass_data_map: RenderPassDataMap::default(),
            _render_pass_data_create_info_map: RenderPassDataCreateInfoMap::new(),
            _scene_data_create_infos_map: SceneDataCreateInfoMap::default(),
            _material_data_map: MaterialDataMap::default(),
            _material_instance_data_map: MaterialInstanceDataMap::default(),
            _descriptor_data_map: DescriptorDataMap::default(),
            _descriptor_set_layout_cache: HashMap::new(),
            _gc_check_timer: 0.0,
            _gc_timeout_sec: DEFAULT_RESOURCE_GC_TIMEOUT_SEC,
            _callback_load_render_pass_create_infos: callback_load_render_pass_create_info,
            _async_loader: Some(AsyncResourceLoader::new(
                std::thread::available_parallelism().map(|n| n.get().clamp(2, 4)).unwrap_or(2),
            )),
            _vram_budget_bytes: DEFAULT_VRAM_BUDGET_BYTES,
            _enable_budget_gc: true,
            _async_load_time_slice_ms: DEFAULT_ASYNC_LOAD_TIME_SLICE_MS,
            _async_load_max_items_per_frame: DEFAULT_ASYNC_LOAD_MAX_ITEMS,
            _total_gc_evicted_count: 0,
            _last_async_processed_count: 0,
            _last_async_process_duration_ms: 0.0,
            _is_deferred_resources_loaded: true,
        });

        engine_resource.preinitialize_engine_resources();
        engine_resource
    }

    pub fn is_deferred_resources_loaded(&self) -> bool {
        self._is_deferred_resources_loaded
    }

    pub fn request_texture_data(&self, texture_name: &str) -> bool {
        self.request_texture_data_with_priority(texture_name, LoadPriority::Normal)
    }

    pub fn request_texture_data_with_priority(&self, texture_name: &str, priority: LoadPriority) -> bool {
        if let Some(entry) = self._texture_data_map.get(texture_name) {
            if entry.is_loaded() || entry.is_loading() {
                return false;
            }
            if let Some(ref loader) = self._async_loader {
                entry.set_state(ResourceState::Loading);
                let sent = loader.send_request_with_priority(
                    AsyncLoadRequest::Texture {
                        _texture_name: texture_name.to_string(),
                        _meta_data: entry._meta_data.clone(),
                    },
                    priority,
                );
                if !sent {
                    entry.set_state(ResourceState::Failed);
                }
                return sent;
            } else {
                entry.set_state(ResourceState::Failed);
            }
        }
        false
    }

    pub fn request_mesh_data(&self, mesh_name: &str) -> bool {
        self.request_mesh_data_with_priority(mesh_name, LoadPriority::Normal)
    }

    pub fn request_mesh_data_with_priority(&self, mesh_name: &str, priority: LoadPriority) -> bool {
        if let Some(entry) = self._mesh_data_map.get(mesh_name) {
            if entry.is_loaded() || entry.is_loading() {
                return false;
            }
            if let Some(ref loader) = self._async_loader {
                entry.set_state(ResourceState::Loading);
                let sent = loader.send_request_with_priority(
                    AsyncLoadRequest::Mesh {
                        _mesh_name: mesh_name.to_string(),
                        _meta_data: entry._meta_data.clone(),
                    },
                    priority,
                );
                if !sent {
                    entry.set_state(ResourceState::Failed);
                }
                return sent;
            } else {
                entry.set_state(ResourceState::Failed);
            }
        }
        false
    }

    pub fn shutdown_async_loader(&mut self) {
        self._async_loader = None;
    }

    pub fn request_audio_data(&self, audio_name: &str) -> bool {
        self.request_audio_data_with_priority(audio_name, LoadPriority::High)
    }

    pub fn request_audio_data_with_priority(&self, audio_name: &str, priority: LoadPriority) -> bool {
        if let Some(entry) = self._audio_data_map.get(audio_name) {
            if entry.is_loaded() {
                return false;
            }
            if entry.is_loading() {
                self.boost_resource_priority(audio_name, priority);
                return false;
            }
            if entry.get_state() == ResourceState::Failed {
                return false;
            }
            if let Some(ref loader) = self._async_loader {
                entry.set_state(ResourceState::Loading);
                let sent = loader.send_request_with_priority(
                    AsyncLoadRequest::Audio {
                        _audio_name: audio_name.to_string(),
                        _meta_data: entry._meta_data.clone(),
                    },
                    priority,
                );
                if !sent {
                    entry.set_state(ResourceState::Failed);
                }
                return sent;
            } else {
                entry.set_state(ResourceState::Failed);
            }
        }
        false
    }

    fn get_or_read_audio_bank_clip_names(&self, resource_name: &str, meta: &MetaData) -> Option<Vec<String>> {
        if let Some(cached) = self._audio_bank_manifest_cache.borrow().get(resource_name) {
            return Some(cached.clone());
        }
        if !meta._resource_file_path.is_file() {
            log::error!("Audio bank file does not exist: {:?}", meta._resource_file_path);
            return None;
        }
        let loaded_contents = system::load(&meta._resource_file_path);
        match serde_json::from_reader::<_, AudioBankCreateInfo>(loaded_contents) {
            Ok(create_info) => {
                self._audio_bank_manifest_cache
                    .borrow_mut()
                    .insert(resource_name.to_string(), create_info._audio_names.clone());
                Some(create_info._audio_names)
            }
            Err(err) => {
                log::error!(
                    "Failed to deserialize audio bank {:?}: {:?}",
                    meta._resource_file_path,
                    err
                );
                None
            }
        }
    }

    pub fn request_audio_bank_data(&self, resource_name: &str) -> bool {
        self.request_audio_bank_data_with_priority(resource_name, LoadPriority::High)
    }

    pub fn request_audio_bank_data_with_priority(&self, resource_name: &str, priority: LoadPriority) -> bool {
        let Some(bank_entry) = self._audio_bank_data_map.get(resource_name) else {
            return false;
        };
        if bank_entry.is_loaded() {
            return false;
        }
        let Some(clip_names) = self.get_or_read_audio_bank_clip_names(resource_name, &bank_entry._meta_data) else {
            bank_entry.set_state(ResourceState::Failed);
            return false;
        };
        let mut any_requested = false;
        for audio_name in clip_names.iter() {
            if self.request_audio_data_with_priority(audio_name, priority) {
                any_requested = true;
            }
        }
        any_requested
    }

    pub fn boost_resource_priority(&self, resource_name: &str, priority: LoadPriority) -> bool {
        if let Some(ref loader) = self._async_loader {
            return loader.boost_priority(resource_name, priority);
        }
        false
    }

    pub fn request_model_resources(&self, model_data: &ModelData) {
        self.request_model_resources_with_priority(model_data, LoadPriority::Normal);
    }

    pub fn request_model_resources_with_priority(&self, model_data: &ModelData, priority: LoadPriority) {
        let (mesh_name, texture_names) = {
            let mesh_name = if !model_data._mesh_name.is_empty() {
                model_data._mesh_name.clone()
            } else {
                model_data._mesh_data.borrow()._name.clone()
            };

            let mut texture_names = Vec::new();
            for mat_inst in model_data._material_instance_data_list.iter() {
                let mat_borrow = mat_inst.borrow();
                for (_key, value) in mat_borrow._material_parameters.iter() {
                    if let serde_json::Value::String(texture_name) = value {
                        texture_names.push(texture_name.clone());
                    }
                }
            }
            (mesh_name, texture_names)
        };

        if !mesh_name.is_empty() {
            self.request_mesh_data_with_priority(&mesh_name, priority);
        }

        for texture_name in texture_names.iter() {
            self.request_texture_data_with_priority(texture_name, priority);
        }
    }

    pub fn load_model_resources_sync(&self, model_name: &str) {
        let (mesh_name, texture_names) = {
            let model_rc = self.get_model_data(model_name);
            let model_borrow = model_rc.borrow();
            let mesh_name = if !model_borrow._mesh_name.is_empty() {
                model_borrow._mesh_name.clone()
            } else {
                model_borrow._mesh_data.borrow()._name.clone()
            };

            let mut texture_names = Vec::new();
            for mat_inst in model_borrow._material_instance_data_list.iter() {
                let mat_borrow = mat_inst.borrow();
                for (_key, value) in mat_borrow._material_parameters.iter() {
                    if let serde_json::Value::String(texture_name) = value {
                        texture_names.push(texture_name.clone());
                    }
                }
            }
            (mesh_name, texture_names)
        };

        if !mesh_name.is_empty() {
            self.get_mesh_data(&mesh_name);
        }

        for texture_name in texture_names.iter() {
            self.get_texture_data(texture_name);
        }
    }

    fn commit_async_audio_result(
        &self,
        audio_name: String,
        result: Result<crate::resource::async_loader::AsyncAudioData, String>,
    ) -> bool {
        match result {
            Ok(audio_data) => {
                let already_loaded =
                    self._audio_data_map.get(&audio_name).map(|entry| entry.is_loaded()).unwrap_or(false);
                if !already_loaded {
                    let created_rc = newRcRefCell(AudioData {
                        _audio_name: audio_data._audio_name,
                        _sound_chunk: audio_data._chunk,
                    });
                    if let Some(entry) = self._audio_data_map.get(&audio_name) {
                        entry.set_loaded_data(created_rc);
                        if LOG_RESOURCE_LIFECYCLE {
                            log::info!("[ASYNC LOAD COMPLETE] Audio: {}", audio_name);
                        }
                    }
                }
                true
            }
            Err(err) => {
                log::error!("[ASYNC LOAD ERROR] Audio '{}': {}", audio_name, err);
                if let Some(entry) = self._audio_data_map.get(&audio_name) {
                    if !entry.is_loaded() {
                        entry.set_state(ResourceState::Failed);
                    }
                }
                false
            }
        }
    }

    /// Commits all completed async audio decodes immediately without consuming GPU upload budget.
    pub fn drain_ready_async_audio_results(&self) -> u32 {
        let Some(ref loader) = self._async_loader else {
            return 0;
        };
        let mut count = 0u32;
        while let Some(result) = loader.try_recv_audio_result() {
            if let AsyncLoadResult::Audio { _audio_name, _result } = result {
                if self.commit_async_audio_result(_audio_name, _result) {
                    count += 1;
                }
            }
        }
        count
    }

    pub fn process_async_loading(&mut self, renderer_context: &RendererContext, max_items: usize) -> u32 {
        let time_slice_ms = self._async_load_time_slice_ms;
        self.process_async_loading_with_budget(renderer_context, max_items, time_slice_ms)
    }

    pub fn process_async_loading_with_budget(
        &mut self,
        renderer_context: &RendererContext,
        max_items: usize,
        time_slice_ms: f32,
    ) -> u32 {
        let start_time = std::time::Instant::now();
        // Drain all completed audio decodes first (CPU-only, ~1us each) so audio playback is never
        // delayed behind Texture/Mesh GPU uploads or frame time budgets.
        let mut processed_count = self.drain_ready_async_audio_results() as usize;

        let loader = match self._async_loader {
            Some(ref loader) => loader,
            None => return processed_count as u32,
        };

        let time_budget = std::time::Duration::from_secs_f32(time_slice_ms * 0.001);
        let mut gpu_processed_count = 0usize;

        while gpu_processed_count < max_items {
            if gpu_processed_count > 0 && start_time.elapsed() >= time_budget {
                break;
            }

            let result = match loader.try_recv_result() {
                Some(res) => res,
                None => break,
            };

            match result {
                AsyncLoadResult::Texture { _texture_name, _result } => match _result {
                    Ok(texture_data) => {
                        let already_loaded =
                            self._texture_data_map.get(&_texture_name).map(|entry| entry.is_loaded()).unwrap_or(false);
                        if !already_loaded {
                            let texture_create_info: TextureCreateInfo<u8> = TextureCreateInfo {
                                _texture_name: texture_data._texture_name.clone(),
                                _texture_width: texture_data._image_width,
                                _texture_height: texture_data._image_height,
                                _texture_layers: texture_data._image_layers,
                                _texture_format: texture_data._image_format,
                                _texture_min_filter: texture_data._min_filter,
                                _texture_mag_filter: texture_data._mag_filter,
                                _texture_wrap_mode: texture_data._wrap_mode,
                                _texture_view_type: texture_data._image_view_type,
                                _texture_initial_data_list: texture_data._image_data,
                                _enable_mipmap: texture_data._enable_mipmap,
                                _prebaked_mip_levels: texture_data._prebaked_mip_levels,
                                _enable_anisotropy: false,
                                ..Default::default()
                            };
                            let created = renderer_context.create_texture(&texture_create_info);
                            let created_rc = newRcRefCell(created);
                            if let Some(entry) = self._texture_data_map.get(&_texture_name) {
                                entry.set_loaded_data(created_rc.clone());
                                if LOG_RESOURCE_LIFECYCLE {
                                    log::info!("[ASYNC LOAD COMPLETE] Texture: {}", _texture_name);
                                }
                            }
                            self.notify_texture_loaded(
                                renderer_context.get_device(),
                                &_texture_name,
                                &created_rc.borrow(),
                            );
                        }
                        processed_count += 1;
                        gpu_processed_count += 1;
                    }
                    Err(err) => {
                        log::error!("[ASYNC LOAD ERROR] Texture '{}': {}", _texture_name, err);
                        if let Some(entry) = self._texture_data_map.get(&_texture_name) {
                            if !entry.is_loaded() {
                                entry.set_state(ResourceState::Failed);
                            }
                        }
                    }
                },
                AsyncLoadResult::Mesh { _mesh_name, _result } => match _result {
                    Ok(mesh_data) => {
                        let already_loaded =
                            self._mesh_data_map.get(&_mesh_name).map(|entry| entry.is_loaded()).unwrap_or(false);
                        if !already_loaded {
                            let mut geometry_data_list: Vec<RcRefCell<GeometryData>> = Vec::new();
                            for (i, geometry_create_info) in
                                mesh_data._create_info._geometry_create_infos.iter().enumerate()
                            {
                                let geometry_name = format!("{}_{}", _mesh_name, i);
                                let geometry_data =
                                    renderer_context.create_geometry_buffer(&geometry_name, geometry_create_info);
                                geometry_data_list.push(newRcRefCell(geometry_data));
                            }
                            let created =
                                MeshData::create_mesh_data(&_mesh_name, mesh_data._create_info, geometry_data_list);
                            let created_rc = newRcRefCell(created);
                            if let Some(entry) = self._mesh_data_map.get(&_mesh_name) {
                                entry.set_loaded_data(created_rc.clone());
                                if LOG_RESOURCE_LIFECYCLE {
                                    log::info!("[ASYNC LOAD COMPLETE] Mesh: {}", _mesh_name);
                                }
                            }
                            self.notify_mesh_loaded(&_mesh_name, &created_rc);
                        }
                        processed_count += 1;
                        gpu_processed_count += 1;
                    }
                    Err(err) => {
                        log::error!("[ASYNC LOAD ERROR] Mesh '{}': {}", _mesh_name, err);
                        if let Some(entry) = self._mesh_data_map.get(&_mesh_name) {
                            if !entry.is_loaded() {
                                entry.set_state(ResourceState::Failed);
                            }
                        }
                    }
                },
                AsyncLoadResult::Audio { _audio_name, _result } => {
                    if self.commit_async_audio_result(_audio_name, _result) {
                        processed_count += 1;
                    }
                }
            }
        }

        let elapsed_ms = start_time.elapsed().as_secs_f32() * 1000.0;
        self._last_async_processed_count = processed_count as u32;
        self._last_async_process_duration_ms = elapsed_ms;

        processed_count as u32
    }

    pub fn update_async_loading(&mut self) -> u32 {
        self.update_async_loading_with_mode(false)
    }

    pub fn update_async_loading_with_mode(&mut self, boost_loading: bool) -> u32 {
        let renderer_context = get_renderer_context();
        let (max_items, time_slice_ms) = if boost_loading {
            (LOADING_SCENE_ASYNC_MAX_ITEMS, LOADING_SCENE_ASYNC_TIME_SLICE_MS)
        } else {
            (self._async_load_max_items_per_frame, self._async_load_time_slice_ms)
        };
        self.process_async_loading_with_budget(renderer_context, max_items, time_slice_ms)
    }

    pub fn should_auto_pin_texture(texture_data_name: &str) -> bool {
        texture_data_name.starts_with("common/")
            || texture_data_name.starts_with("lut/")
            || texture_data_name.starts_with("sky/")
    }

    pub fn pin_texture_data(&mut self, texture_name: &str) {
        if let Some(entry) = self._texture_data_map.get_mut(texture_name) {
            entry.pin();
        }
    }

    pub fn pin_mesh_data(&mut self, mesh_name: &str) {
        if let Some(entry) = self._mesh_data_map.get_mut(mesh_name) {
            entry.pin();
        }
    }

    pub fn pin_model_data(&mut self, model_name: &str) {
        if let Some(entry) = self._model_data_map.get_mut(model_name) {
            entry.pin();
        }
    }

    pub fn register_model_data(&mut self, model_name: String, model_data: RcRefCell<ModelData<'a>>) {
        let entry = ResourceEntry::new_pinned(model_name.clone(), MetaData::default());
        entry.set_loaded_data(model_data);
        self._model_data_map.insert(model_name, entry);
    }

    pub fn should_include_in_resource_manifest(path: &Path) -> bool {
        if path.file_name().and_then(|n| n.to_str()) == Some("empty") {
            return false;
        }
        if let Some(ext) = path.extension().and_then(|e| e.to_str()) {
            if matches!(ext, "log" | "meta" | "blend" | "blend1" | "html") {
                return false;
            }
        }
        let rel = path
            .strip_prefix(ENGINE_RESOURCE_PATH)
            .or_else(|_| path.strip_prefix(APPLICATION_RESOURCE_PATH))
            .unwrap_or(path);
        if rel == Path::new("resources.txt") {
            return false;
        }
        if rel.starts_with("externals") {
            return rel.starts_with(AUDIO_DIRECTORY)
                || rel.starts_with(FONT_SOURCE_DIRECTORY)
                || rel.starts_with(TEXTURE_SOURCE_DIRECTORY);
        }
        true
    }

    pub fn update_resource_list_file(&mut self) {
        log::info!("Updating resources.txt file");
        let resource_list_file_path: PathBuf = PathBuf::from(APPLICATION_RESOURCE_PATH).join("resources.txt");
        let include_extensions: &[&str] = &[];
        let ignore_extensions: &[&str] = &["log", "meta", "blend", "blend1", "html"];
        let mut application_resource_files = walk_directory(
            &Path::new(APPLICATION_RESOURCE_PATH),
            include_extensions,
            ignore_extensions,
        );
        application_resource_files.sort();
        let mut write_file = File::create(&resource_list_file_path).expect("Failed to create file");
        for file_path in application_resource_files {
            if resource_list_file_path == file_path || !Self::should_include_in_resource_manifest(&file_path) {
                continue;
            }
            if let Some(path_str) = file_path.to_str() {
                write_file.write_all(format!("{path_str}\n").as_bytes()).expect("Failed to write");
            }
        }
        self.load_resource_list();
    }

    pub fn load_resource_list(&mut self) {
        self._relative_resource_file_path_map.clear();
        self._engine_relative_resource_paths.clear();
        let resource_list_file_path: PathBuf = PathBuf::from(APPLICATION_RESOURCE_PATH).join("resources.txt");
        let loaded_resources = system::load(&resource_list_file_path);
        let contents: String = String::from_utf8(loaded_resources.into_inner()).unwrap();
        let resources = contents.split("\n");
        for resource in resources {
            let resource_file_path = PathBuf::from(resource);
            if resource.is_empty() || resource_list_file_path == resource_file_path {
                continue;
            }

            let mut relative_resource_file_path = resource_file_path.clone();
            let is_engine_resource = relative_resource_file_path.starts_with(ENGINE_RESOURCE_PATH);
            if is_engine_resource {
                relative_resource_file_path =
                    relative_resource_file_path.strip_prefix(ENGINE_RESOURCE_PATH).unwrap().to_path_buf();
                self._engine_relative_resource_paths.insert(relative_resource_file_path.clone());
            } else {
                relative_resource_file_path =
                    relative_resource_file_path.strip_prefix(APPLICATION_RESOURCE_PATH).unwrap().to_path_buf();
            }

            if self._relative_resource_file_path_map.get(&relative_resource_file_path).is_none()
                || false == is_engine_resource
            {
                self._relative_resource_file_path_map.insert(relative_resource_file_path.clone(), resource_file_path);
            }
        }
    }

    pub fn is_engine_resource_path_in_set(file_path: &Path, engine_relative_paths: &HashSet<PathBuf>) -> bool {
        if file_path.starts_with(ENGINE_RESOURCE_PATH) {
            return true;
        }
        if let Ok(rel) = file_path.strip_prefix(APPLICATION_RESOURCE_PATH) {
            return engine_relative_paths.contains(rel);
        }
        false
    }

    pub fn is_engine_resource_file(&self, file_path: &Path) -> bool {
        Self::is_engine_resource_path_in_set(file_path, &self._engine_relative_resource_paths)
    }

    pub fn preinitialize_engine_resources(&mut self) {
        if constants::is_development() {
            // update engine resources
            self.update_engine_resources();
            self.update_resource_list_file();
        } else {
            self.load_resource_list();
        }
    }

    pub fn update_engine_resources(&mut self) {
        log::info!("EngineResources::update_engine_resources");
        let engine_resource_path = Path::new(ENGINE_RESOURCE_PATH);
        let engine_resource_source_path = Path::new(ENGINE_RESOURCE_SOURCE_PATH);

        // build engine_resource_file_map
        let mut engine_resource_file_map: HashMap<PathBuf, PathBuf> = HashMap::new();
        if engine_resource_path.is_dir() {
            let engine_font_path = PathBuf::from(ENGINE_RESOURCE_PATH).join(FONT_DIRECTORY);
            let engine_font_texture_path = PathBuf::from(ENGINE_RESOURCE_PATH).join(FONT_TEXTURE_DIRECTORY);
            let engine_font_source_path = PathBuf::from(ENGINE_RESOURCE_PATH).join(FONT_SOURCE_DIRECTORY);
            let engine_shader_cache_path = PathBuf::from(ENGINE_RESOURCE_PATH).join(SHADER_CACHE_DIRECTORY);
            let engine_texture_path = PathBuf::from(ENGINE_RESOURCE_PATH).join(TEXTURE_DIRECTORY);
            let include_extensions: &[&str] = &[];
            let ignore_extensions: &[&str] = &["log"];
            let engine_resource_files = walk_directory(&engine_resource_path, include_extensions, ignore_extensions);
            for file_path in engine_resource_files.iter() {
                let ext = file_path.extension().and_then(|e| e.to_str()).unwrap_or("");
                let is_cooked_dds = ext.eq_ignore_ascii_case(EXT_TEXTURE_DDS);
                let is_cooked_dds_meta = file_path.starts_with(&engine_texture_path)
                    && ext.eq_ignore_ascii_case(EXT_META_FILE)
                    && file_path.with_extension(EXT_TEXTURE_DDS).is_file();
                if false == is_cooked_dds
                    && false == is_cooked_dds_meta
                    && false == file_path.starts_with(&engine_font_path)
                    && false == file_path.starts_with(&engine_font_texture_path)
                    && false == file_path.starts_with(&engine_font_source_path)
                    && false == file_path.starts_with(&engine_shader_cache_path)
                {
                    engine_resource_file_map.insert(file_path.clone(), file_path.clone());
                }
            }
        }

        // build engine_resource_source_file_map
        let mut engine_resource_source_file_map: HashMap<PathBuf, PathBuf> = HashMap::new();
        if engine_resource_source_path.is_dir() {
            let engine_font_path = PathBuf::from(ENGINE_RESOURCE_SOURCE_PATH).join(FONT_DIRECTORY);
            let engine_font_texture_source_path =
                PathBuf::from(ENGINE_RESOURCE_SOURCE_PATH).join(FONT_TEXTURE_DIRECTORY);
            let engine_shader_cache_source_path =
                PathBuf::from(ENGINE_RESOURCE_SOURCE_PATH).join(SHADER_CACHE_DIRECTORY);
            let include_extensions: &[&str] = &[];
            let ignore_extensions: &[&str] = &["log"];
            let engine_resource_source_files =
                walk_directory(&engine_resource_source_path, include_extensions, ignore_extensions);
            for file_path in engine_resource_source_files.iter() {
                if false == file_path.starts_with(&engine_font_path)
                    && false == file_path.starts_with(&engine_font_texture_source_path)
                    && false == file_path.starts_with(&engine_shader_cache_source_path)
                {
                    engine_resource_source_file_map.insert(file_path.clone(), file_path.clone());
                }
            }
        }

        // remove unnecessary engine resource files
        for (_, file_path) in engine_resource_file_map.iter() {
            let relative_file_path: PathBuf = file_path.strip_prefix(ENGINE_RESOURCE_PATH).unwrap().to_path_buf();
            let engine_source_file_path: PathBuf = PathBuf::from(ENGINE_RESOURCE_SOURCE_PATH).join(relative_file_path);
            if false == engine_source_file_path.is_file() {
                fs::remove_file(&file_path).expect("failed to remove file");
            } else {
                let modified_time: SystemTime = fs::metadata(file_path).unwrap().modified().unwrap();
                let source_modified_time: SystemTime =
                    fs::metadata(engine_source_file_path).unwrap().modified().unwrap();
                if modified_time < source_modified_time {
                    fs::remove_file(&file_path).expect("failed to remove file");
                }
            }
        }

        // copy engine resource source file -> engine resource file
        for (_, source_file_path) in engine_resource_source_file_map.iter() {
            let relative_source_file_path: PathBuf =
                source_file_path.strip_prefix(ENGINE_RESOURCE_SOURCE_PATH).unwrap().to_path_buf();
            let engine_file_path: PathBuf = PathBuf::from(ENGINE_RESOURCE_PATH).join(relative_source_file_path);
            if false == engine_file_path.is_file() {
                let dir = engine_file_path.parent().unwrap();
                log::info!(
                    "dir: {:?}, source_file_path: {:?}, engine_file_path: {:?}",
                    dir,
                    source_file_path,
                    engine_file_path
                );
                if false == dir.is_dir() {
                    fs::create_dir_all(dir).expect("Failed to create directories.");
                }
                fs::copy(source_file_path, engine_file_path).expect("failed to file copy");
            }
        }
    }

    pub fn load_engine_resources(&mut self) {
        log::info!("load_engine_resources");
        let renderer_context = get_renderer_context();
        let is_reload: bool = false;

        let step_timer = std::time::Instant::now();
        self.load_texture_data_list(renderer_context);
        log::info!(
            "[StartupTimer]   load_texture_data_list (catalog & meta): {:.2}ms (loaded: {}/{})",
            step_timer.elapsed().as_secs_f64() * 1000.0,
            self._texture_data_map.values().filter(|e| e.is_loaded()).count(),
            self._texture_data_map.len()
        );

        let step_timer = std::time::Instant::now();
        self.load_font_data_list(renderer_context);
        log::info!(
            "[StartupTimer]   load_font_data_list: {:.2}ms",
            step_timer.elapsed().as_secs_f64() * 1000.0
        );

        let step_timer = std::time::Instant::now();
        self.load_render_pass_data_create_infos(renderer_context);
        log::info!(
            "[StartupTimer]   load_render_pass_data_create_infos: {:.2}ms",
            step_timer.elapsed().as_secs_f64() * 1000.0
        );

        let step_timer = std::time::Instant::now();
        self.load_render_pass_data_list(renderer_context);
        log::info!(
            "[StartupTimer]   load_render_pass_data_list (shaders & pipelines): {:.2}ms",
            step_timer.elapsed().as_secs_f64() * 1000.0
        );

        let step_timer = std::time::Instant::now();
        self.load_framebuffer_data_list(renderer_context);
        log::info!(
            "[StartupTimer]   load_framebuffer_data_list: {:.2}ms",
            step_timer.elapsed().as_secs_f64() * 1000.0
        );

        let step_timer = std::time::Instant::now();
        self.load_material_data_list();
        log::info!(
            "[StartupTimer]   load_material_data_list: {:.2}ms",
            step_timer.elapsed().as_secs_f64() * 1000.0
        );

        let step_timer = std::time::Instant::now();
        let tex_before = self._texture_data_map.values().filter(|e| e.is_loaded()).count();
        self.load_material_instance_data_list(renderer_context, is_reload);
        let tex_after = self._texture_data_map.values().filter(|e| e.is_loaded()).count();
        log::info!(
            "[StartupTimer]   load_material_instance_data_list: {:.2}ms (synchronously loaded {} textures! loaded: {} -> {}/{})",
            step_timer.elapsed().as_secs_f64() * 1000.0,
            tex_after.saturating_sub(tex_before),
            tex_before,
            tex_after,
            self._texture_data_map.len()
        );

        let step_timer = std::time::Instant::now();
        self.load_mesh_data_list(renderer_context);
        log::info!(
            "[StartupTimer]   load_mesh_data_list (catalog & meta): {:.2}ms (loaded: {}/{})",
            step_timer.elapsed().as_secs_f64() * 1000.0,
            self._mesh_data_map.values().filter(|e| e.is_loaded()).count(),
            self._mesh_data_map.len()
        );

        let step_timer = std::time::Instant::now();
        self.load_model_data_list();
        log::info!(
            "[StartupTimer]   load_model_data_list (catalog & meta): {:.2}ms (loaded: {}/{})",
            step_timer.elapsed().as_secs_f64() * 1000.0,
            self._model_data_map.values().filter(|e| e.is_loaded()).count(),
            self._model_data_map.len()
        );

        let step_timer = std::time::Instant::now();
        self.load_animation_layer_data_list();
        log::info!(
            "[StartupTimer]   load_animation_layer_data_list: {:.2}ms",
            step_timer.elapsed().as_secs_f64() * 1000.0
        );

        let step_timer = std::time::Instant::now();
        self.load_audio_data_list();
        log::info!(
            "[StartupTimer]   load_audio_data_list: {:.2}ms",
            step_timer.elapsed().as_secs_f64() * 1000.0
        );

        let step_timer = std::time::Instant::now();
        let mesh_before = self._mesh_data_map.values().filter(|e| e.is_loaded()).count();
        self.load_effect_data_list();
        let mesh_after = self._mesh_data_map.values().filter(|e| e.is_loaded()).count();
        log::info!(
            "[StartupTimer]   load_effect_data_list: {:.2}ms (synchronously loaded {} meshes! loaded: {} -> {}/{})",
            step_timer.elapsed().as_secs_f64() * 1000.0,
            mesh_after.saturating_sub(mesh_before),
            mesh_before,
            mesh_after,
            self._mesh_data_map.len()
        );

        let step_timer = std::time::Instant::now();
        self.load_scene_data_list(renderer_context);
        log::info!(
            "[StartupTimer]   load_scene_data_list: {:.2}ms",
            step_timer.elapsed().as_secs_f64() * 1000.0
        );
        self._is_deferred_resources_loaded = true;
    }

    pub fn load_minimal_engine_resources(&mut self, config: &MinimalStartupConfig) {
        log::info!("load_minimal_engine_resources");
        let renderer_context = get_renderer_context();
        let allowed_matinst: HashSet<String> = config._material_instance_names.iter().cloned().collect();
        let allowed_banks: HashSet<String> = config._audio_bank_names.iter().cloned().collect();

        let step_timer = std::time::Instant::now();
        self.load_texture_catalog_internal(renderer_context, Some(&config._preload_texture_names));
        log::info!(
            "[StartupTimer]   load_minimal_texture_data_list: {:.2}ms (loaded: {}/{})",
            step_timer.elapsed().as_secs_f64() * 1000.0,
            self._texture_data_map.values().filter(|e| e.is_loaded()).count(),
            self._texture_data_map.len()
        );

        let step_timer = std::time::Instant::now();
        self.load_font_data_list(renderer_context);
        log::info!(
            "[StartupTimer]   load_font_data_list: {:.2}ms",
            step_timer.elapsed().as_secs_f64() * 1000.0
        );

        let step_timer = std::time::Instant::now();
        self.load_render_pass_data_create_infos(renderer_context);
        log::info!(
            "[StartupTimer]   load_render_pass_data_create_infos: {:.2}ms",
            step_timer.elapsed().as_secs_f64() * 1000.0
        );

        let step_timer = std::time::Instant::now();
        self.load_render_pass_data_list(renderer_context);
        log::info!(
            "[StartupTimer]   load_render_pass_data_list (shaders & pipelines): {:.2}ms",
            step_timer.elapsed().as_secs_f64() * 1000.0
        );

        let step_timer = std::time::Instant::now();
        self.load_framebuffer_data_list(renderer_context);
        log::info!(
            "[StartupTimer]   load_framebuffer_data_list: {:.2}ms",
            step_timer.elapsed().as_secs_f64() * 1000.0
        );

        let step_timer = std::time::Instant::now();
        self.load_material_data_list();
        log::info!(
            "[StartupTimer]   load_material_data_list: {:.2}ms",
            step_timer.elapsed().as_secs_f64() * 1000.0
        );

        let step_timer = std::time::Instant::now();
        self.load_material_instance_data_list_filtered(renderer_context, false, Some(&allowed_matinst));
        log::info!(
            "[StartupTimer]   load_minimal_material_instance_data_list: {:.2}ms (instances: {})",
            step_timer.elapsed().as_secs_f64() * 1000.0,
            self._material_instance_data_map.len()
        );

        let step_timer = std::time::Instant::now();
        self.register_primitive_meshes(renderer_context);
        self.catalog_model_entries(true);
        log::info!(
            "[StartupTimer]   load_minimal_meshes_and_default_model: {:.2}ms",
            step_timer.elapsed().as_secs_f64() * 1000.0
        );

        let step_timer = std::time::Instant::now();
        self.load_audio_catalog_internal(Some(&allowed_banks));
        log::info!(
            "[StartupTimer]   load_minimal_audio_data_list: {:.2}ms (banks: {}, clips: {})",
            step_timer.elapsed().as_secs_f64() * 1000.0,
            self._audio_bank_data_map.len(),
            self._audio_data_map.len()
        );

        self._is_deferred_resources_loaded = false;
    }

    pub fn load_deferred_engine_resources_step(&mut self, step: DeferredEngineLoadStep) {
        if self._is_deferred_resources_loaded {
            return;
        }
        let renderer_context = get_renderer_context();
        let step_timer = std::time::Instant::now();
        match step {
            DeferredEngineLoadStep::TexturesCatalog => {
                self.load_texture_catalog_internal(renderer_context, None);
                log::info!(
                    "[DeferredLoad] Engine TexturesCatalog: {:.2}ms (total cataloged: {})",
                    step_timer.elapsed().as_secs_f64() * 1000.0,
                    self._texture_data_map.len()
                );
            }
            DeferredEngineLoadStep::MaterialInstances => {
                self.load_material_instance_data_list_filtered(renderer_context, false, None);
                log::info!(
                    "[DeferredLoad] Engine MaterialInstances: {:.2}ms (total instances: {})",
                    step_timer.elapsed().as_secs_f64() * 1000.0,
                    self._material_instance_data_map.len()
                );
            }
            DeferredEngineLoadStep::MeshesModelsAnimations => {
                self.catalog_mesh_entries();
                self.catalog_model_entries(false);
                if self._animation_layer_data_map.is_empty() {
                    self.load_animation_layer_data_list();
                }
                log::info!(
                    "[DeferredLoad] Engine MeshesModelsAnimations: {:.2}ms (meshes: {}, models: {}, layers: {})",
                    step_timer.elapsed().as_secs_f64() * 1000.0,
                    self._mesh_data_map.len(),
                    self._model_data_map.len(),
                    self._animation_layer_data_map.len()
                );
            }
            DeferredEngineLoadStep::AudioEffectsScenes => {
                self.load_audio_catalog_internal(None);
                if self._effect_data_map.is_empty() {
                    self.load_effect_data_list();
                }
                if self._scene_data_create_infos_map.is_empty() {
                    self.load_scene_data_list(renderer_context);
                }
                self._is_deferred_resources_loaded = true;
                log::info!(
                    "[DeferredLoad] Engine AudioEffectsScenes: {:.2}ms (banks: {}, effects: {}, scenes: {})",
                    step_timer.elapsed().as_secs_f64() * 1000.0,
                    self._audio_bank_data_map.len(),
                    self._effect_data_map.len(),
                    self._scene_data_create_infos_map.len()
                );
            }
        }
    }

    pub fn destroy_engine_resources(&mut self, renderer_context: &RendererContext) {
        log::info!("destroy_engine_resources");
        self.shutdown_async_loader();
        let is_reload: bool = false;
        self.unload_scene_data_list(renderer_context);
        self.unload_effect_data_list();
        self.unload_audio_data_list();
        self.unload_animation_layer_data_list();
        self.unload_model_data_list();
        self.unload_mesh_data_list(renderer_context);
        self.unload_material_instance_data_list(is_reload);
        self.unload_material_data_list();
        self.unload_framebuffer_data_list(renderer_context);
        self.unload_render_pass_data_list(renderer_context);
        self.unload_render_pass_data_create_infos(renderer_context);
        self.unload_font_data_list();
        self.unload_texture_data_list(renderer_context);
        self.unload_descriptor_data_list(renderer_context);
        self.unload_descriptor_set_layout_cache(renderer_context);
    }

    pub fn update_garbage_collection(&mut self, delta_time: f64) -> u32 {
        self._gc_check_timer += delta_time as f32;
        if self._gc_check_timer < RESOURCE_GC_CHECK_INTERVAL_SEC {
            return 0;
        }
        self._gc_check_timer = 0.0;

        let now = std::time::Instant::now();
        let timeout = std::time::Duration::from_secs_f32(self._gc_timeout_sec);

        let mut evicted = 0;
        evicted += update_resource_entry_map_gc(&mut self._audio_data_map, now, timeout);
        evicted += update_resource_entry_map_gc(&mut self._audio_bank_data_map, now, timeout);
        evicted += update_resource_entry_map_gc(&mut self._model_data_map, now, timeout);

        let renderer_context = get_renderer_context();

        // GPU 리소스(메시, 텍스처) 중 실제로 GC 만료 대상이 있는지 사전 검사
        let has_expired_mesh = self._mesh_data_map.values().any(|entry| {
            if entry.is_pinned() {
                return false;
            }
            let strong_count = unsafe {
                if let Some(ref data) = *entry._cached_data.get() {
                    std::rc::Rc::strong_count(data)
                } else {
                    0
                }
            };
            if strong_count == 1 {
                if let Some(start_time) = entry._unused_start_time {
                    return now.duration_since(start_time) >= timeout;
                }
            }
            false
        });

        let has_expired_texture = self._texture_data_map.values().any(|entry| {
            if entry.is_pinned() {
                return false;
            }
            let strong_count = unsafe {
                if let Some(ref data) = *entry._cached_data.get() {
                    std::rc::Rc::strong_count(data)
                } else {
                    0
                }
            };
            if strong_count == 1 {
                if let Some(start_time) = entry._unused_start_time {
                    return now.duration_since(start_time) >= timeout;
                }
            }
            false
        });

        // 만료 대상이 있을 때만 device_wait_idle()을 호출하여 In-Flight GPU 커맨드 버퍼 완료 대기
        if has_expired_mesh || has_expired_texture {
            renderer_context.device_wait_idle();
        }

        let mut gpu_evicted = 0;
        gpu_evicted += update_resource_entry_map_gc_with(&mut self._mesh_data_map, now, timeout, |mesh_data| {
            for geometry_data in (*mesh_data).borrow().get_geometry_data_list() {
                renderer_context.destroy_geometry_buffer(&geometry_data.borrow());
            }
        });
        gpu_evicted += update_resource_entry_map_gc_with(&mut self._texture_data_map, now, timeout, |texture_data| {
            renderer_context.destroy_texture(&(*texture_data).borrow());
        });

        evicted += gpu_evicted;

        // VRAM Budget 초과 시 LRU 조기 회수 실행
        let budget_evicted = self.evict_resources_to_fit_budget(renderer_context);
        evicted += budget_evicted;

        self._total_gc_evicted_count += (evicted - budget_evicted) as u64;

        if LOG_RESOURCE_LIFECYCLE && 0 < evicted {
            log::info!("[EngineResources GC] Evicted total {} unused resources", evicted);
        }
        evicted
    }

    pub fn evict_resources_to_fit_budget(&mut self, renderer_context: &RendererContext) -> u32 {
        if !self._enable_budget_gc {
            return 0;
        }

        let current_vram = self.get_total_vram_usage_bytes();
        if current_vram <= self._vram_budget_bytes {
            return 0;
        }

        let target_bytes = (self._vram_budget_bytes * 9) / 10;
        let mut bytes_to_free = current_vram.saturating_sub(target_bytes);
        let now = std::time::Instant::now();

        struct EvictCandidate {
            _name: String,
            _is_texture: bool,
            _unused_time: std::time::Instant,
            _mem_bytes: usize,
        }

        let mut candidates = Vec::new();

        for (name, entry) in self._texture_data_map.iter() {
            if entry.is_pinned() || entry.is_loading() {
                continue;
            }
            let strong_count = unsafe {
                match *entry._cached_data.get() {
                    Some(ref data) => std::rc::Rc::strong_count(data),
                    None => 0,
                }
            };
            if strong_count == 1 {
                if let Some(tex) = entry.get_loaded_data() {
                    let mem = tex.borrow().get_memory_usage_bytes();
                    let unused_time = entry._unused_start_time.unwrap_or(now);
                    candidates.push(EvictCandidate {
                        _name: name.clone(),
                        _is_texture: true,
                        _unused_time: unused_time,
                        _mem_bytes: mem,
                    });
                }
            }
        }

        for (name, entry) in self._mesh_data_map.iter() {
            if entry.is_pinned() || entry.is_loading() {
                continue;
            }
            let strong_count = unsafe {
                match *entry._cached_data.get() {
                    Some(ref data) => std::rc::Rc::strong_count(data),
                    None => 0,
                }
            };
            if strong_count == 1 {
                if let Some(mesh) = entry.get_loaded_data() {
                    let mem = mesh.borrow().get_memory_usage_bytes();
                    let unused_time = entry._unused_start_time.unwrap_or(now);
                    candidates.push(EvictCandidate {
                        _name: name.clone(),
                        _is_texture: false,
                        _unused_time: unused_time,
                        _mem_bytes: mem,
                    });
                }
            }
        }

        if candidates.is_empty() {
            return 0;
        }

        // LRU 정렬 (가장 먼저 미사용된 리소스부터 오름차순)
        candidates.sort_by_key(|c| c._unused_time);

        // GPU 리소스 안전 파괴를 위한 펜스 대기
        renderer_context.device_wait_idle();

        let mut evicted_count = 0;
        let mut freed_bytes = 0;

        for cand in candidates {
            if bytes_to_free == 0 {
                break;
            }

            if cand._is_texture {
                if let Some(entry) = self._texture_data_map.get_mut(&cand._name) {
                    entry.unload_with(|texture_data| {
                        renderer_context.destroy_texture(&(*texture_data).borrow());
                    });
                    entry._unused_start_time = None;
                    evicted_count += 1;
                    freed_bytes += cand._mem_bytes;
                    bytes_to_free = bytes_to_free.saturating_sub(cand._mem_bytes);
                }
            } else {
                if let Some(entry) = self._mesh_data_map.get_mut(&cand._name) {
                    entry.unload_with(|mesh_data| {
                        for geometry_data in (*mesh_data).borrow().get_geometry_data_list() {
                            renderer_context.destroy_geometry_buffer(&geometry_data.borrow());
                        }
                    });
                    entry._unused_start_time = None;
                    evicted_count += 1;
                    freed_bytes += cand._mem_bytes;
                    bytes_to_free = bytes_to_free.saturating_sub(cand._mem_bytes);
                }
            }
        }

        if evicted_count > 0 {
            self._total_gc_evicted_count += evicted_count as u64;
            log::warn!(
                "[RESOURCE BUDGET GC] VRAM exceeded budget ({:.1}MB / {:.1}MB). Evicted {} resources, freed {:.1}MB",
                current_vram as f32 / (1024.0 * 1024.0),
                self._vram_budget_bytes as f32 / (1024.0 * 1024.0),
                evicted_count,
                freed_bytes as f32 / (1024.0 * 1024.0)
            );
        }

        evicted_count
    }

    pub fn get_texture_memory_usage(&self) -> (usize, usize, usize) {
        let total_count = self._texture_data_map.len();
        let mut loaded_count = 0;
        let mut total_bytes = 0;
        for entry in self._texture_data_map.values() {
            if let Some(tex) = entry.get_loaded_data() {
                loaded_count += 1;
                total_bytes += tex.borrow().get_memory_usage_bytes();
            }
        }
        (loaded_count, total_count, total_bytes)
    }

    pub fn get_mesh_memory_usage(&self) -> (usize, usize, usize) {
        let total_count = self._mesh_data_map.len();
        let mut loaded_count = 0;
        let mut total_bytes = 0;
        for entry in self._mesh_data_map.values() {
            if let Some(mesh) = entry.get_loaded_data() {
                loaded_count += 1;
                total_bytes += mesh.borrow().get_memory_usage_bytes();
            }
        }
        (loaded_count, total_count, total_bytes)
    }

    pub fn get_model_status(&self) -> (usize, usize) {
        let total_count = self._model_data_map.len();
        let loaded_count = self._model_data_map.values().filter(|e| e.is_loaded()).count();
        (loaded_count, total_count)
    }

    pub fn get_total_vram_usage_bytes(&self) -> usize {
        let (_, _, tex_bytes) = self.get_texture_memory_usage();
        let (_, _, mesh_bytes) = self.get_mesh_memory_usage();
        tex_bytes + mesh_bytes
    }

    pub fn get_pending_async_count(&self) -> usize {
        match self._async_loader {
            Some(ref loader) => loader.get_pending_count(),
            None => 0,
        }
    }

    pub fn get_resource_metrics(&self) -> ResourceStreamingMetrics {
        let (loaded_tex, total_tex, tex_bytes) = self.get_texture_memory_usage();
        let (loaded_mesh, total_mesh, mesh_bytes) = self.get_mesh_memory_usage();
        let (loaded_models, total_models) = self.get_model_status();
        let total_vram = tex_bytes + mesh_bytes;
        let pending = self.get_pending_async_count();

        ResourceStreamingMetrics {
            _loaded_textures: loaded_tex,
            _total_textures: total_tex,
            _texture_memory_bytes: tex_bytes,
            _loaded_meshes: loaded_mesh,
            _total_meshes: total_mesh,
            _mesh_memory_bytes: mesh_bytes,
            _loaded_models: loaded_models,
            _total_models: total_models,
            _total_vram_bytes: total_vram,
            _vram_budget_bytes: self._vram_budget_bytes,
            _pending_async_requests: pending,
            _last_async_processed_count: self._last_async_processed_count,
            _last_async_process_duration_ms: self._last_async_process_duration_ms,
            _total_gc_evicted_count: self._total_gc_evicted_count,
        }
    }

    pub fn get_vram_budget_bytes(&self) -> usize {
        self._vram_budget_bytes
    }

    pub fn set_vram_budget_bytes(&mut self, budget_bytes: usize) {
        self._vram_budget_bytes = budget_bytes;
    }

    pub fn is_budget_gc_enabled(&self) -> bool {
        self._enable_budget_gc
    }

    pub fn set_budget_gc_enabled(&mut self, enable: bool) {
        self._enable_budget_gc = enable;
    }

    pub fn get_async_load_time_slice_ms(&self) -> f32 {
        self._async_load_time_slice_ms
    }

    pub fn set_async_load_time_slice_ms(&mut self, time_slice_ms: f32) {
        self._async_load_time_slice_ms = time_slice_ms;
    }

    pub fn get_async_load_max_items_per_frame(&self) -> usize {
        self._async_load_max_items_per_frame
    }

    pub fn set_async_load_max_items_per_frame(&mut self, max_items: usize) {
        self._async_load_max_items_per_frame = max_items;
    }

    pub fn get_total_gc_evicted_count(&self) -> u64 {
        self._total_gc_evicted_count
    }

    pub fn get_gc_timeout_sec(&self) -> f32 {
        self._gc_timeout_sec
    }

    pub fn set_gc_timeout_sec(&mut self, timeout_sec: f32) {
        self._gc_timeout_sec = timeout_sec;
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use image::{DynamicImage, GrayAlphaImage, GrayImage, ImageBuffer, Luma, LumaA, Rgb, Rgba};

    #[test]
    fn test_convert_dynamic_image_to_rgba_raw_preserves_alpha_and_formats() {
        // 8-bit RGBA
        let rgba8 = DynamicImage::ImageRgba8(ImageBuffer::from_pixel(1, 1, Rgba([10, 20, 30, 40])));
        let (raw, fmt) = EngineResources::convert_dynamic_image_to_rgba_raw(&rgba8);
        assert_eq!(fmt, vk::Format::R8G8B8A8_UNORM);
        assert_eq!(raw, vec![10, 20, 30, 40]);

        // 8-bit Grayscale + Alpha (previously unsupported -> UNDEFINED)
        let luma_a8 = DynamicImage::ImageLumaA8(GrayAlphaImage::from_pixel(1, 1, LumaA([128, 64])));
        let (raw, fmt) = EngineResources::convert_dynamic_image_to_rgba_raw(&luma_a8);
        assert_eq!(fmt, vk::Format::R8G8B8A8_UNORM);
        assert_eq!(raw, vec![128, 128, 128, 64]);

        // 16-bit RGB (previously mismatched 4B raw data with R16G16B16A16_UNORM)
        let rgb16 = DynamicImage::ImageRgb16(ImageBuffer::from_pixel(1, 1, Rgb([65535, 32768, 0])));
        let (raw, fmt) = EngineResources::convert_dynamic_image_to_rgba_raw(&rgb16);
        assert_eq!(fmt, vk::Format::R8G8B8A8_UNORM);
        assert_eq!(raw.len(), 4);
        assert_eq!(raw[0], 255);
        assert_eq!(raw[2], 0);
        assert_eq!(raw[3], 255);

        // 16-bit RGBA (previously unsupported -> UNDEFINED)
        let rgba16 = DynamicImage::ImageRgba16(ImageBuffer::from_pixel(1, 1, Rgba([65535, 0, 32768, 16384])));
        let (raw, fmt) = EngineResources::convert_dynamic_image_to_rgba_raw(&rgba16);
        assert_eq!(fmt, vk::Format::R8G8B8A8_UNORM);
        assert_eq!(raw.len(), 4);
        assert_eq!(raw[0], 255);
        assert_eq!(raw[1], 0);
        assert!((raw[3] as i32 - 64).abs() <= 1);

        // 8-bit Luma
        let luma8 = DynamicImage::ImageLuma8(GrayImage::from_pixel(1, 1, Luma([200])));
        let (raw, fmt) = EngineResources::convert_dynamic_image_to_rgba_raw(&luma8);
        assert_eq!(fmt, vk::Format::R8G8B8A8_UNORM);
        assert_eq!(raw, vec![200, 200, 200, 255]);

        // 32-bit float RGBA
        let rgba32f = DynamicImage::ImageRgba32F(ImageBuffer::from_pixel(1, 1, Rgba([1.0, 0.5, 0.25, 0.75])));
        let (raw, fmt) = EngineResources::convert_dynamic_image_to_rgba_raw(&rgba32f);
        assert_eq!(fmt, vk::Format::R32G32B32A32_SFLOAT);
        assert_eq!(raw.len(), 16);
    }

    #[test]
    fn test_maybe_quantize_3d_noise_to_r8_unorm() {
        let mut f32_bytes = Vec::new();
        for &v in &[-0.1f32, 0.0, 0.5, 1.0, 1.2] {
            f32_bytes.extend_from_slice(&v.to_le_bytes());
        }

        let (fmt, quantized) = EngineResources::maybe_quantize_3d_noise_to_r8_unorm(
            "precomputed_atmosphere/cloud_3d",
            vk::ImageViewType::TYPE_3D,
            vk::Format::R32_SFLOAT,
            f32_bytes.clone(),
        );
        assert_eq!(fmt, vk::Format::R8_UNORM);
        assert_eq!(quantized, vec![0, 0, 128, 255, 255]);

        // Unrelated textures must remain untouched
        let (fmt_other, raw_other) = EngineResources::maybe_quantize_3d_noise_to_r8_unorm(
            "precomputed_atmosphere/scattering",
            vk::ImageViewType::TYPE_3D,
            vk::Format::R32_SFLOAT,
            f32_bytes.clone(),
        );
        assert_eq!(fmt_other, vk::Format::R32_SFLOAT);
        assert_eq!(raw_other, f32_bytes);
    }

    #[test]
    fn test_cloud_and_noise_3d_textures_are_tileable_across_all_axes() {
        for filename in ["cloud_3d.texture", "noise_3d.texture"] {
            let path = Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("engine_resources/textures/precomputed_atmosphere")
                .join(filename);
            let bytes = std::fs::read(&path).expect("3D cloud/noise texture must exist");
            assert!(bytes.len() > 40);
            let w = i32::from_le_bytes(bytes[4..8].try_into().unwrap()) as usize;
            let h = i32::from_le_bytes(bytes[8..12].try_into().unwrap()) as usize;
            let d = i32::from_le_bytes(bytes[12..16].try_into().unwrap()) as usize;
            let payload = &bytes[40..];
            assert_eq!(payload.len(), w * h * d * 4);

            let voxel = |z: usize, y: usize, x: usize| -> f32 {
                let idx = ((z * h + y) * w + x) * 4;
                f32::from_le_bytes(payload[idx..idx + 4].try_into().unwrap())
            };

            let mut x_seam = 0.0f64;
            let mut x_int = 0.0f64;
            for z in 0..d {
                for y in 0..h {
                    x_seam += (voxel(z, y, 0) - voxel(z, y, w - 1)).abs() as f64;
                    x_int += (voxel(z, y, 1) - voxel(z, y, 0)).abs() as f64;
                }
            }
            assert!(
                x_seam <= x_int * 1.25,
                "{filename} X seam discontinuity: seam={x_seam} vs interior={x_int}"
            );

            let mut y_seam = 0.0f64;
            let mut y_int = 0.0f64;
            for z in 0..d {
                for x in 0..w {
                    y_seam += (voxel(z, 0, x) - voxel(z, h - 1, x)).abs() as f64;
                    y_int += (voxel(z, 1, x) - voxel(z, 0, x)).abs() as f64;
                }
            }
            assert!(
                y_seam <= y_int * 1.25,
                "{filename} Y seam discontinuity: seam={y_seam} vs interior={y_int}"
            );

            let mut z_seam = 0.0f64;
            let mut z_int = 0.0f64;
            for y in 0..h {
                for x in 0..w {
                    z_seam += (voxel(0, y, x) - voxel(d - 1, y, x)).abs() as f64;
                    z_int += (voxel(1, y, x) - voxel(0, y, x)).abs() as f64;
                }
            }
            assert!(
                z_seam <= z_int * 1.25,
                "{filename} Z seam discontinuity: seam={z_seam} vs interior={z_int}"
            );
        }
    }

    #[test]
    fn test_overridden_engine_resource_still_detected_as_engine_resource() {
        let mut engine_rel_paths: HashSet<PathBuf> = HashSet::new();
        engine_rel_paths.insert(PathBuf::from("textures/common/default.dds"));

        assert!(EngineResources::is_engine_resource_path_in_set(
            Path::new("resources/engine_resources/textures/common/default.dds"),
            &engine_rel_paths
        ));
        // Application override under resources/ must still count as an engine resource during minimal startup
        assert!(EngineResources::is_engine_resource_path_in_set(
            Path::new("resources/textures/common/default.dds"),
            &engine_rel_paths
        ));
        assert!(!EngineResources::is_engine_resource_path_in_set(
            Path::new("resources/textures/characters/aru.dds"),
            &engine_rel_paths
        ));
    }

    #[test]
    fn test_should_include_in_resource_manifest_filters_authoring_and_meta() {
        assert!(EngineResources::should_include_in_resource_manifest(Path::new(
            "resources/models/characters/aru.model"
        )));
        assert!(EngineResources::should_include_in_resource_manifest(Path::new(
            "resources/externals/sounds/footstep.wav"
        )));
        assert!(EngineResources::should_include_in_resource_manifest(Path::new(
            "resources/externals/fonts/D2Coding-Regular.ttf"
        )));
        assert!(EngineResources::should_include_in_resource_manifest(Path::new(
            "resources/externals/textures/ui/emoji/heart.png"
        )));
        assert!(EngineResources::should_include_in_resource_manifest(Path::new(
            "resources/engine_resources/externals/fonts/Pretendard-Regular.ttf"
        )));

        assert!(!EngineResources::should_include_in_resource_manifest(Path::new(
            "resources/models/characters/aru.model.meta"
        )));
        assert!(!EngineResources::should_include_in_resource_manifest(Path::new(
            "resources/externals/meshes/characters/aru.blend"
        )));
        assert!(!EngineResources::should_include_in_resource_manifest(Path::new(
            "resources/externals/asset_tags.json"
        )));
        assert!(!EngineResources::should_include_in_resource_manifest(Path::new(
            "resources/externals/asset_catalog.html"
        )));
        assert!(!EngineResources::should_include_in_resource_manifest(Path::new(
            "resources/externals/source_assets/ref.png"
        )));
        assert!(!EngineResources::should_include_in_resource_manifest(Path::new(
            "resources/resources.txt"
        )));
        assert!(!EngineResources::should_include_in_resource_manifest(Path::new(
            "resources/textures/empty"
        )));
    }

    #[test]
    fn test_should_auto_pin_texture_protects_common_lut_and_sky() {
        assert!(EngineResources::should_auto_pin_texture("common/flat_black"));
        assert!(EngineResources::should_auto_pin_texture("common/default"));
        assert!(EngineResources::should_auto_pin_texture("lut/lut_neutral"));
        assert!(EngineResources::should_auto_pin_texture("sky/moon"));

        assert!(!EngineResources::should_auto_pin_texture("characters/aru"));
        assert!(!EngineResources::should_auto_pin_texture("ui/intro_image"));
    }

    #[test]
    fn test_apply_active_font_texture_parameter_overrides_inherited_ui_font() {
        let mut inherited_ui_params = serde_json::Map::new();
        inherited_ui_params.insert(
            String::from("texture_color"),
            Value::String(String::from("ui/items/item_rock")),
        );
        inherited_ui_params.insert(
            String::from(TEXTURE_FONT_MATERIAL_PARAMETER_NAME),
            Value::String(format!("fonts/{}", DEFAULT_FONT_NAME)),
        );
        EngineResources::apply_active_font_texture_parameter(
            "ui/items/item_rock",
            &mut inherited_ui_params,
            false,
            "fonts/D2Coding-Regular_Korean",
        );
        assert_eq!(
            inherited_ui_params.get(TEXTURE_FONT_MATERIAL_PARAMETER_NAME),
            Some(&Value::String(String::from("fonts/D2Coding-Regular_Korean")))
        );

        let mut explicit_font_params = serde_json::Map::new();
        explicit_font_params.insert(
            String::from(TEXTURE_FONT_MATERIAL_PARAMETER_NAME),
            Value::String(String::from("fonts/Pretendard-Regular_Korean")),
        );
        EngineResources::apply_active_font_texture_parameter(
            "ui/items/item_rock",
            &mut explicit_font_params,
            true,
            "fonts/D2Coding-Regular_Korean",
        );
        assert_eq!(
            explicit_font_params.get(TEXTURE_FONT_MATERIAL_PARAMETER_NAME),
            Some(&Value::String(String::from("fonts/Pretendard-Regular_Korean")))
        );

        let mut non_ui_params = serde_json::Map::new();
        non_ui_params.insert(String::from("texture_base"), Value::String(String::from("props/rock")));
        EngineResources::apply_active_font_texture_parameter(
            "props/rock",
            &mut non_ui_params,
            false,
            "fonts/D2Coding-Regular_Korean",
        );
        assert!(!non_ui_params.contains_key(TEXTURE_FONT_MATERIAL_PARAMETER_NAME));
    }
}
