use super::*;

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
#[serde(default)]
pub struct MetaData {
    pub _is_engine_resource: bool,
    pub _meta_file_path: PathBuf,
    pub _resource_version: i32,
    pub _resource_file_path: PathBuf,
    pub _resource_modify_time: SystemTime,
    pub _source_file_path: PathBuf,
    pub _source_modify_time: SystemTime,
    pub _source_changed: bool,
}

impl Default for MetaData {
    fn default() -> MetaData {
        MetaData {
            _is_engine_resource: true,
            _meta_file_path: PathBuf::new(),
            _resource_version: 0,
            _resource_file_path: PathBuf::new(),
            _resource_modify_time: SystemTime::now(),
            _source_file_path: PathBuf::new(),
            _source_modify_time: SystemTime::now(),
            _source_changed: false,
        }
    }
}

pub const DEFAULT_RESOURCE_GC_TIMEOUT_SEC: f32 = 30.0;
pub const RESOURCE_GC_CHECK_INTERVAL_SEC: f32 = 1.0;
pub const LOG_RESOURCE_LIFECYCLE: bool = false;
pub const LOG_RESOURCE_FALLBACK: bool = false;
pub const DEFAULT_VRAM_BUDGET_BYTES: usize = 1536 * 1024 * 1024; // 1.5 GB
pub const DEFAULT_ASYNC_LOAD_TIME_SLICE_MS: f32 = 2.0; // 2.0 ms per frame
pub const DEFAULT_ASYNC_LOAD_MAX_ITEMS: usize = 8;
pub const LOADING_SCENE_ASYNC_TIME_SLICE_MS: f32 = 16.0;
pub const LOADING_SCENE_ASYNC_MAX_ITEMS: usize = 64;

#[derive(Clone, Debug, Default)]
pub struct ResourceStreamingMetrics {
    pub _loaded_textures: usize,
    pub _total_textures: usize,
    pub _texture_memory_bytes: usize,
    pub _loaded_meshes: usize,
    pub _total_meshes: usize,
    pub _mesh_memory_bytes: usize,
    pub _loaded_models: usize,
    pub _total_models: usize,
    pub _total_vram_bytes: usize,
    pub _vram_budget_bytes: usize,
    pub _pending_async_requests: usize,
    pub _last_async_processed_count: u32,
    pub _last_async_process_duration_ms: f32,
    pub _total_gc_evicted_count: u64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ResourceState {
    Unloaded,
    Loading,
    Loaded,
    Failed,
}

pub struct ResourceEntry<T> {
    pub _resource_name: String,
    pub _meta_data: MetaData,
    pub _state: RcRefCell<ResourceState>,
    pub _is_pinned: bool,
    pub _unused_start_time: Option<std::time::Instant>,
    pub _cached_data: std::cell::UnsafeCell<Option<RcRefCell<T>>>,
}

impl<T> Clone for ResourceEntry<T> {
    fn clone(&self) -> Self {
        let cached = unsafe { (*self._cached_data.get()).clone() };
        ResourceEntry {
            _resource_name: self._resource_name.clone(),
            _meta_data: self._meta_data.clone(),
            _state: self._state.clone(),
            _is_pinned: self._is_pinned,
            _unused_start_time: self._unused_start_time,
            _cached_data: std::cell::UnsafeCell::new(cached),
        }
    }
}

impl<T: std::fmt::Debug> std::fmt::Debug for ResourceEntry<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("ResourceEntry")
            .field("_resource_name", &self._resource_name)
            .field("_meta_data", &self._meta_data)
            .field("_state", &self._state)
            .field("_is_pinned", &self._is_pinned)
            .field("_unused_start_time", &self._unused_start_time)
            .finish()
    }
}

impl<T> ResourceEntry<T> {
    pub fn new(resource_name: String, meta_data: MetaData) -> Self {
        ResourceEntry {
            _resource_name: resource_name,
            _meta_data: meta_data,
            _state: newRcRefCell(ResourceState::Unloaded),
            _is_pinned: false,
            _unused_start_time: None,
            _cached_data: std::cell::UnsafeCell::new(None),
        }
    }

    pub fn new_pinned(resource_name: String, meta_data: MetaData) -> Self {
        ResourceEntry {
            _resource_name: resource_name,
            _meta_data: meta_data,
            _state: newRcRefCell(ResourceState::Unloaded),
            _is_pinned: true,
            _unused_start_time: None,
            _cached_data: std::cell::UnsafeCell::new(None),
        }
    }

    pub fn is_loaded(&self) -> bool {
        *self._state.borrow() == ResourceState::Loaded
    }

    pub fn is_loading(&self) -> bool {
        *self._state.borrow() == ResourceState::Loading
    }

    pub fn get_state(&self) -> ResourceState {
        *self._state.borrow()
    }

    pub fn set_state(&self, state: ResourceState) {
        *self._state.borrow_mut() = state;
    }

    pub fn get_loaded_data(&self) -> Option<RcRefCell<T>> {
        unsafe { (*self._cached_data.get()).clone() }
    }

    pub fn set_loaded_data(&self, data: RcRefCell<T>) {
        if LOG_RESOURCE_LIFECYCLE {
            log::info!("[RESOURCE LOAD (Explicit)] {}", self._resource_name);
        }
        *self._state.borrow_mut() = ResourceState::Loaded;
        unsafe {
            *self._cached_data.get() = Some(data);
        }
    }

    pub fn pin(&mut self) {
        self._is_pinned = true;
        self._unused_start_time = None;
    }

    pub fn is_pinned(&self) -> bool {
        self._is_pinned
    }

    pub fn unload(&self) {
        self.unload_with(|_| {});
    }

    pub fn unload_with<F>(&self, destructor: F)
    where
        F: FnOnce(&RcRefCell<T>),
    {
        if LOG_RESOURCE_LIFECYCLE && self.is_loaded() {
            log::info!("[RESOURCE UNLOAD] {}", self._resource_name);
        }
        *self._state.borrow_mut() = ResourceState::Unloaded;
        unsafe {
            if let Some(data) = (*self._cached_data.get()).take() {
                destructor(&data);
            }
        }
    }

    pub fn get_or_load<F>(&self, loader: F) -> Option<RcRefCell<T>>
    where
        F: FnOnce(&str, &MetaData) -> Option<T>,
    {
        unsafe {
            if let Some(ref data) = *self._cached_data.get() {
                return Some(data.clone());
            }

            let maybe_loaded = loader(&self._resource_name, &self._meta_data);
            if let Some(data) = maybe_loaded {
                let rc_data = newRcRefCell(data);
                if LOG_RESOURCE_LIFECYCLE {
                    log::info!("[RESOURCE LOAD (On-Demand)] {}", self._resource_name);
                }
                *self._state.borrow_mut() = ResourceState::Loaded;
                *self._cached_data.get() = Some(rc_data.clone());
                Some(rc_data)
            } else {
                *self._state.borrow_mut() = ResourceState::Failed;
                None
            }
        }
    }

    pub fn get_or_load_ref<F>(&self, loader: F) -> Option<&RcRefCell<T>>
    where
        F: FnOnce(&str, &MetaData) -> Option<T>,
    {
        unsafe {
            let cached = &mut *self._cached_data.get();
            if let Some(data) = cached {
                return Some(data);
            }

            let maybe_loaded = loader(&self._resource_name, &self._meta_data);
            if let Some(data) = maybe_loaded {
                let rc_data = newRcRefCell(data);
                if LOG_RESOURCE_LIFECYCLE {
                    log::info!("[RESOURCE LOAD (On-Demand)] {}", self._resource_name);
                }
                *self._state.borrow_mut() = ResourceState::Loaded;
                *cached = Some(rc_data);
                return cached.as_ref();
            } else {
                *self._state.borrow_mut() = ResourceState::Failed;
                None
            }
        }
    }

    pub fn check_and_update_gc(&mut self, now: std::time::Instant, timeout: std::time::Duration) -> bool {
        self.check_and_update_gc_with(now, timeout, |_| {})
    }

    pub fn check_and_update_gc_with<F>(
        &mut self,
        now: std::time::Instant,
        timeout: std::time::Duration,
        destructor: F,
    ) -> bool
    where
        F: FnOnce(&RcRefCell<T>),
    {
        if self._is_pinned || self.is_loading() {
            self._unused_start_time = None;
            return false;
        }

        let strong_count = unsafe {
            if let Some(ref data) = *self._cached_data.get() {
                std::rc::Rc::strong_count(data)
            } else {
                0
            }
        };

        if strong_count == 0 {
            self._unused_start_time = None;
            return false;
        }

        // strong_count <= 1: 캐시 엔트리 자신만 보유 중인 상태 (외부 미사용)
        if strong_count <= 1 {
            match self._unused_start_time {
                None => {
                    self._unused_start_time = Some(now);
                    false
                }
                Some(start_time) => {
                    let elapsed = now.duration_since(start_time);
                    if elapsed >= timeout {
                        if LOG_RESOURCE_LIFECYCLE {
                            log::info!(
                                "[RESOURCE GC EVICT] {} (unused for {:.1}s)",
                                self._resource_name,
                                elapsed.as_secs_f32()
                            );
                        }
                        self.unload_with(destructor);
                        self._unused_start_time = None;
                        true
                    } else {
                        false
                    }
                }
            }
        } else {
            self._unused_start_time = None;
            false
        }
    }
}

pub fn update_resource_entry_map_gc<T>(
    entry_map: &mut ResourceEntryMap<T>,
    now: std::time::Instant,
    timeout: std::time::Duration,
) -> u32 {
    update_resource_entry_map_gc_with(entry_map, now, timeout, |_| {})
}

pub fn update_resource_entry_map_gc_with<T, F>(
    entry_map: &mut ResourceEntryMap<T>,
    now: std::time::Instant,
    timeout: std::time::Duration,
    destructor: F,
) -> u32
where
    F: Fn(&RcRefCell<T>),
{
    let mut evicted_count = 0;
    for entry in entry_map.values_mut() {
        if entry.check_and_update_gc_with(now, timeout, &destructor) {
            evicted_count += 1;
        }
    }
    if LOG_RESOURCE_LIFECYCLE && 0 < evicted_count {
        log::info!("[RESOURCE GC SUMMARY] Evicted {} unused resources", evicted_count);
    }
    evicted_count
}

pub type ResourceEntryMap<T> = HashMap<String, ResourceEntry<T>>;

#[derive(Clone)]
pub enum ResourceData {
    None,
    Audio(RcRefCell<AudioData>),
    AudioBank(RcRefCell<AudioBankData>),
}

#[derive(Clone)]
pub struct ResourceInfo {
    pub _resource_name: String,
    pub _resource_data: ResourceData,
    pub _meta_data: MetaData,
}

pub type ResourceDataContainer<T> = HashMap<String, RcRefCell<T>>;
pub type ResourceInfoMap = HashMap<String, ResourceInfo>;

pub type AnimationLayerDataMap = ResourceDataContainer<AnimationLayerData>;
pub type AudioBankDataMap = ResourceDataContainer<AudioBankData>;
pub type EffectDataMap<'a> = ResourceDataContainer<EffectData<'a>>;
pub type FramebufferDataListMap<'a> = ResourceDataContainer<FramebufferData<'a>>;
pub type MaterialDataMap<'a> = ResourceDataContainer<MaterialData<'a>>;
pub type MaterialInstanceDataMap<'a> = ResourceDataContainer<MaterialInstanceData<'a>>;
pub type FontDataMap = ResourceDataContainer<FontData>;
pub type MeshDataMap = ResourceEntryMap<MeshData>;
pub type ModelDataMap<'a> = ResourceEntryMap<ModelData<'a>>;
pub type TextureDataMap = ResourceEntryMap<TextureData>;
pub type RenderPassDataMap<'a> = ResourceDataContainer<RenderPassData<'a>>;
pub type RenderPassDataCreateInfoMap = HashMap<String, RenderPassDataCreateInfo>;
pub type SceneDataCreateInfoMap = ResourceDataContainer<SceneDataCreateInfo>;
pub type DescriptorDataMap<'a> = ResourceDataContainer<DescriptorData<'a>>;
pub type MetaDataMap = ResourceDataContainer<MetaData>;
pub type LoadImageInfoType = (u32, u32, u32, Vec<u8>, vk::Format);

#[derive(Clone, Debug, Default)]
pub struct MinimalStartupConfig {
    pub _material_instance_names: Vec<String>,
    pub _preload_texture_names: Vec<String>,
    pub _audio_bank_names: Vec<String>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum DeferredEngineLoadStep {
    TexturesCatalog,
    MaterialInstances,
    MeshesModelsAnimations,
    AudioEffectsScenes,
}

impl MetaData {
    pub fn new(resource_file_path: &PathBuf, source_file_path: &PathBuf) -> MetaData {
        let mut meta_file_path: PathBuf = resource_file_path.clone();
        meta_file_path.set_extension(EXT_META_FILE);

        MetaData {
            _is_engine_resource: resource_file_path.starts_with(ENGINE_RESOURCE_PATH),
            _meta_file_path: meta_file_path,
            _resource_version: 0,
            _resource_file_path: resource_file_path.clone(),
            _resource_modify_time: SystemTime::UNIX_EPOCH,
            _source_file_path: source_file_path.clone(),
            _source_modify_time: SystemTime::UNIX_EPOCH,
            _source_changed: false,
        }
    }
}
