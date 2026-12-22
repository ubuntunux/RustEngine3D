use super::*;

impl<'a> EngineResources<'a> {
    // GraphicsDataList
    pub fn load_graphics_data_list(&mut self, renderer_context: &'a RendererContext<'a>) {
        log::info!("load_graphics_data_list");
        let is_reload: bool = true;
        self.load_render_pass_data_create_infos(renderer_context);
        self.load_render_pass_data_list(renderer_context);
        self.load_framebuffer_data_list(renderer_context);
        self.load_material_data_list();
        self.load_material_instance_data_list(renderer_context, is_reload);
    }

    pub fn unload_graphics_data_list(&mut self, renderer_context: &'a RendererContext<'a>) {
        log::info!("unload_graphics_data_list");
        let is_reload: bool = true;
        self.unload_material_instance_data_list(is_reload);
        self.unload_material_data_list();
        self.unload_framebuffer_data_list(renderer_context);
        self.unload_render_pass_data_list(renderer_context);
        self.unload_render_pass_data_create_infos(renderer_context);
        self.unload_descriptor_data_list(renderer_context);
    }

    pub fn create_resource(&mut self) {
        // nothing..
    }

    pub fn register_resource(&mut self) {
        // nothing..
    }

    pub fn unregister_resource(&mut self) {
        // nothing..
    }

    pub fn collect_resources(&self, directory: &Path, extensions: &[&str]) -> Vec<PathBuf> {
        let mut out_engine_resources: Vec<PathBuf> = Vec::new();
        for (relative_filepath, resource_filename) in self._relative_resource_file_path_map.iter() {
            if relative_filepath.starts_with(directory) {
                let ext = resource_filename.extension();
                if extensions.is_empty()
                    || (ext.is_some() && extensions.contains(&ext.unwrap().to_str().unwrap().to_lowercase().as_str()))
                {
                    out_engine_resources.push(PathBuf::from(resource_filename));
                }
            }
        }
        out_engine_resources
    }

    // AnimationLayerData
    pub fn load_animation_layer_data_list(&mut self) {
        log::info!("    load_animation_layer_data_list");
        let animation_layer_directory = PathBuf::from(ANIMATION_LAYER_DIRECTORY);
        let animation_layer_files: Vec<PathBuf> =
            self.collect_resources(&animation_layer_directory, &[EXT_ANIMATION_LAYER]);
        for animation_layer_file in animation_layer_files {
            let animation_layer_name = get_unique_resource_name(
                &self._animation_layer_data_map,
                &animation_layer_directory,
                &animation_layer_file,
            );
            let loaded_contents = system::load(&animation_layer_file);
            let contents: AnimationLayerData =
                serde_json::from_reader(loaded_contents).expect("Failed to deserialize.");
            self._animation_layer_data_map.insert(animation_layer_name.clone(), newRcRefCell(contents));
        }
    }

    pub fn unload_animation_layer_data_list(&mut self) {
        self._animation_layer_data_map.clear();
    }

    pub fn has_animation_layer_data(&self, resource_name: &str) -> bool {
        self._animation_layer_data_map.contains_key(resource_name)
    }

    pub fn get_animation_layer_data(&self, resource_name: &str) -> &RcRefCell<AnimationLayerData> {
        get_resource_data(
            "animation_layer_data",
            &self._animation_layer_data_map,
            resource_name,
            DEFAULT_ANIMATION_LAYER_NAME,
        )
    }

    // Audio Data
    pub fn load_audio_data_list(&mut self) {
        log::info!("    load_audio_data_list");
        self.load_audio_catalog_internal(None);
    }

    pub(super) fn load_audio_catalog_internal(&mut self, allowed_banks: Option<&HashSet<String>>) {
        let audio_directory = PathBuf::from(AUDIO_DIRECTORY);
        let audio_bank_directory = PathBuf::from(AUDIO_BANK_DIRECTORY);

        // create default audio bank data
        {
            let mut default_audio_bank_file_path = PathBuf::from(ENGINE_RESOURCE_SOURCE_PATH);
            default_audio_bank_file_path.push(&audio_bank_directory);
            default_audio_bank_file_path.push(&DEFAULT_AUDIO_BANK_NAME);
            default_audio_bank_file_path.set_extension(EXT_AUDIO_BANK);
            if constants::is_development() && !default_audio_bank_file_path.is_file() {
                let mut default_audio_bank_data_create_info = AudioBankCreateInfo::default();
                default_audio_bank_data_create_info._audio_names.push(DEFAULT_AUDIO_NAME.to_string());
                log::info!("default_audio_bank_file_path: {:?}", default_audio_bank_file_path);
                let mut write_file = File::create(&default_audio_bank_file_path).expect("Failed to create file");
                let mut write_contents: String =
                    serde_json::to_string(&default_audio_bank_data_create_info).expect("Failed to serialize.");
                write_contents = write_contents.replace(",\"", ",\n\"");
                write_file.write_all(write_contents.as_bytes()).expect("Failed to write");
            }
        }

        let mut required_audio_clips: Option<HashSet<String>> = allowed_banks.map(|_| {
            let mut set = HashSet::new();
            set.insert(DEFAULT_AUDIO_NAME.to_string());
            set
        });

        let audio_bank_data_files: Vec<PathBuf> = self.collect_resources(&audio_bank_directory, &[EXT_AUDIO_BANK]);
        let mut banks_to_preload: Vec<String> = Vec::new();
        for audio_bank_data_file in audio_bank_data_files {
            let base_bank_name = get_resource_name_from_file_path(&audio_bank_directory, &audio_bank_data_file);
            if let Some(allowed) = allowed_banks {
                if base_bank_name != DEFAULT_AUDIO_BANK_NAME && !allowed.contains(&base_bank_name) {
                    continue;
                }
            }
            if self._audio_bank_data_map.contains_key(&base_bank_name) {
                continue;
            }
            if let Some(ref mut clip_set) = required_audio_clips {
                if audio_bank_data_file.is_file() {
                    let loaded_contents = system::load(&audio_bank_data_file);
                    if let Ok(create_info) = serde_json::from_reader::<_, AudioBankCreateInfo>(loaded_contents) {
                        for audio_name in create_info._audio_names {
                            clip_set.insert(audio_name);
                        }
                    }
                }
                if allowed_banks.is_some_and(|set| set.contains(&base_bank_name)) {
                    banks_to_preload.push(base_bank_name.clone());
                }
            }
            let meta_data = MetaData::new(&audio_bank_data_file, &audio_bank_data_file);
            let audio_bank_resource_entry = ResourceEntry::new(base_bank_name.clone(), meta_data);
            self._audio_bank_data_map.insert(base_bank_name, audio_bank_resource_entry);
        }

        let audio_data_files: Vec<PathBuf> = self.collect_resources(&audio_directory, &EXT_AUDIO_SOURCE);
        for audio_data_file in audio_data_files.iter() {
            let base_audio_name = get_resource_name_from_file_path(&audio_directory, audio_data_file);
            if let Some(ref clip_set) = required_audio_clips {
                if !clip_set.contains(&base_audio_name) {
                    continue;
                }
            }
            if self._audio_data_map.contains_key(&base_audio_name) {
                continue;
            }
            let meta_data = MetaData::new(audio_data_file, audio_data_file);
            let audio_resource_entry = ResourceEntry::new(base_audio_name.clone(), meta_data);
            self._audio_data_map.insert(base_audio_name, audio_resource_entry);
        }

        for bank_name in banks_to_preload {
            if let Some(bank_entry) = self._audio_bank_data_map.get_mut(&bank_name) {
                bank_entry.pin();
            }
            let clip_names: Vec<String> =
                if let ResourceData::AudioBank(audio_bank) = self.get_audio_bank_data(&bank_name) {
                    audio_bank
                        .borrow()
                        ._audio_data_list
                        .iter()
                        .map(|audio_rc| audio_rc.borrow()._audio_name.clone())
                        .collect()
                } else {
                    Vec::new()
                };
            for clip_name in clip_names {
                if let Some(clip_entry) = self._audio_data_map.get_mut(&clip_name) {
                    clip_entry.pin();
                }
            }
        }
    }

    pub fn unload_audio_data_list(&mut self) {
        self._audio_bank_data_map.clear();
        self._audio_data_map.clear();
        self._audio_bank_manifest_cache.borrow_mut().clear();
    }

    pub fn has_audio_data(&self, resource_name: &str) -> bool {
        self._audio_data_map.contains_key(resource_name)
    }

    pub fn is_audio_data_failed(&self, resource_name: &str) -> bool {
        self._audio_data_map.get(resource_name).is_none_or(|entry| entry.get_state() == ResourceState::Failed)
    }

    /// Non-blocking audio lookup: returns `ResourceData::Audio` if already resident, otherwise
    /// dispatches an asynchronous decode request to the worker pool and returns `ResourceData::None`.
    pub fn get_audio_data_async(&self, resource_name: &str) -> ResourceData {
        self.get_audio_data_async_with_priority(resource_name, LoadPriority::High)
    }

    pub fn get_audio_data_async_with_priority(&self, resource_name: &str, priority: LoadPriority) -> ResourceData {
        if let Some(entry) = self._audio_data_map.get(resource_name) {
            if let Some(audio_data) = entry.get_loaded_data() {
                return ResourceData::Audio(audio_data);
            }
            self.request_audio_data_with_priority(resource_name, priority);
        }
        ResourceData::None
    }

    pub fn get_audio_data(&self, resource_name: &str) -> ResourceData {
        if let Some(entry) = self._audio_data_map.get(resource_name) {
            if let Some(audio_data) = entry.get_or_load(|audio_name, meta| {
                if meta._resource_file_path.is_file() {
                    let _decode_guard =
                        crate::resource::async_loader::AUDIO_DECODE_MUTEX.lock().unwrap_or_else(|e| e.into_inner());
                    match sdl2::mixer::Chunk::from_file(&meta._resource_file_path) {
                        Ok(chunk) => Some(AudioData {
                            _audio_name: audio_name.to_string(),
                            _sound_chunk: chunk,
                        }),
                        Err(err) => {
                            log::error!("Failed to load audio {:?}: {:?}", meta._resource_file_path, err);
                            None
                        }
                    }
                } else {
                    log::error!("Audio file does not exist: {:?}", meta._resource_file_path);
                    None
                }
            }) {
                return ResourceData::Audio(audio_data);
            }
        }
        ResourceData::None
    }

    pub fn has_audio_bank_data(&self, resource_name: &str) -> bool {
        self._audio_bank_data_map.contains_key(resource_name)
    }

    pub fn is_audio_bank_data_failed(&self, resource_name: &str) -> bool {
        self._audio_bank_data_map.get(resource_name).is_none_or(|entry| entry.get_state() == ResourceState::Failed)
    }

    /// Non-blocking audio bank lookup: returns `ResourceData::AudioBank` once all constituent clips
    /// are loaded, or schedules any missing clips on the async worker pool and returns `ResourceData::None`.
    pub fn get_audio_bank_data_async(&self, resource_name: &str) -> ResourceData {
        self.get_audio_bank_data_async_with_priority(resource_name, LoadPriority::High, false)
    }

    /// Non-blocking audio bank lookup with explicit `LoadPriority`.
    /// When `allow_partial` is `true` and at least one clip in the bank is already loaded while
    /// remaining clips are still decoding in the background, returns a transient `AudioBankData`
    /// containing the ready clips (without committing it to the cache until all clips finish)
    /// so playback starts immediately instead of stalling on multi-clip banks.
    pub fn get_audio_bank_data_async_with_priority(
        &self,
        resource_name: &str,
        priority: LoadPriority,
        allow_partial: bool,
    ) -> ResourceData {
        let Some(entry) = self._audio_bank_data_map.get(resource_name) else {
            return ResourceData::None;
        };
        if let Some(audio_bank_data) = entry.get_loaded_data() {
            return ResourceData::AudioBank(audio_bank_data);
        }
        if entry.get_state() == ResourceState::Failed {
            return ResourceData::None;
        }
        let Some(clip_names) = self.get_or_read_audio_bank_clip_names(resource_name, &entry._meta_data) else {
            entry.set_state(ResourceState::Failed);
            return ResourceData::None;
        };

        let mut audio_data_list: Vec<RcRefCell<AudioData>> = Vec::with_capacity(clip_names.len());
        let mut any_pending = false;
        for audio_name in clip_names.iter() {
            if let Some(clip_entry) = self._audio_data_map.get(audio_name) {
                if let Some(audio_data) = clip_entry.get_loaded_data() {
                    audio_data_list.push(audio_data);
                } else if clip_entry.get_state() != ResourceState::Failed {
                    self.request_audio_data_with_priority(audio_name, priority);
                    any_pending = true;
                }
            }
        }

        if any_pending {
            if allow_partial && !audio_data_list.is_empty() {
                return ResourceData::AudioBank(newRcRefCell(AudioBankData {
                    _audio_bank_name: resource_name.to_string(),
                    _audio_data_list: audio_data_list,
                }));
            }
            return ResourceData::None;
        }

        if audio_data_list.is_empty() {
            entry.set_state(ResourceState::Failed);
            return ResourceData::None;
        }

        let created = newRcRefCell(AudioBankData {
            _audio_bank_name: resource_name.to_string(),
            _audio_data_list: audio_data_list,
        });
        entry.set_loaded_data(created.clone());
        ResourceData::AudioBank(created)
    }

    pub fn get_audio_bank_data(&self, resource_name: &str) -> ResourceData {
        if let Some(entry) = self._audio_bank_data_map.get(resource_name) {
            if let Some(audio_bank_data) = entry.get_or_load(|audio_bank_name, meta| {
                if meta._resource_file_path.is_file() {
                    let loaded_contents = system::load(&meta._resource_file_path);
                    match serde_json::from_reader(loaded_contents) {
                        Ok(audio_bank_create_info) => {
                            let audio_bank_create_info: AudioBankCreateInfo = audio_bank_create_info;
                            let mut audio_data_list: Vec<RcRefCell<AudioData>> = Vec::new();
                            for audio_name in audio_bank_create_info._audio_names.iter() {
                                if let ResourceData::Audio(audio_data) = self.get_audio_data(audio_name) {
                                    audio_data_list.push(audio_data);
                                }
                            }
                            Some(AudioBankData {
                                _audio_bank_name: audio_bank_name.to_string(),
                                _audio_data_list: audio_data_list,
                            })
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
                } else {
                    log::error!("Audio bank file does not exist: {:?}", meta._resource_file_path);
                    None
                }
            }) {
                return ResourceData::AudioBank(audio_bank_data);
            }
        }
        ResourceData::None
    }

    // EffectData
    pub fn load_effect_data_list(&mut self) {
        log::info!("    load_effect_data_list");
        // create default effect
        let mut default_effect_file_path = PathBuf::from(ENGINE_RESOURCE_SOURCE_PATH);
        default_effect_file_path.push(EFFECT_DIRECTORY);
        default_effect_file_path.push(DEFAULT_EFFECT_NAME);
        default_effect_file_path.set_extension(EXT_EFFECT);
        if constants::is_development() {
            if false == default_effect_file_path.is_file() {
                let default_effect_data_create_info = EffectDataCreateInfo {
                    _emitter_data_create_infos: vec![EmitterDataCreateInfo {
                        _enable: true,
                        _emitter_data_name: String::from("emitter"),
                        _emitter_lifetime: -1.0,
                        _scale_min: Vector3::new(0.5, 0.5, 0.5),
                        _scale_max: Vector3::new(1.0, 1.0, 1.0),
                        _max_particle_count: 1000,
                        _spawn_count: 10,
                        _spawn_term: 0.0,
                        _particle_lifetime_min: 1.0,
                        _particle_lifetime_max: 3.0,
                        _velocity_min: Vector3::new(-1.0, 15.0, -1.0),
                        _velocity_max: Vector3::new(1.0, 15.0, 1.0),
                        _force_min: Vector3::new(0.0, -7.0, 0.0),
                        _force_max: Vector3::new(0.0, -8.0, 0.0),
                        _material_instance_name: String::from(DEFAULT_EFFECT_MATERIAL_INSTANCE_NAME),
                        _mesh_name: String::from(DEFAULT_MESH_NAME),
                        ..Default::default()
                    }],
                    ..Default::default()
                };
                let mut write_file = File::create(&default_effect_file_path).expect("Failed to create file");
                let mut write_contents: String =
                    serde_json::to_string(&default_effect_data_create_info).expect("Failed to serialize.");
                write_contents = write_contents.replace(",\"", ",\n\"");
                write_file.write_all(write_contents.as_bytes()).expect("Failed to write");
            }
        }

        let effect_files: Vec<PathBuf> = self.collect_resources(&Path::new(EFFECT_DIRECTORY), &[EXT_EFFECT]);
        for effect_file in effect_files {
            let effect_data_name =
                get_unique_resource_name(&self._effect_data_map, &PathBuf::from(EFFECT_DIRECTORY), &effect_file);
            let loaded_contents = system::load(&effect_file);
            let effect_data_create_info: EffectDataCreateInfo =
                serde_json::from_reader(loaded_contents).expect("Failed to deserialize.");
            let emitter_data_list = effect_data_create_info
                ._emitter_data_create_infos
                .iter()
                .map(|emitter_data_create_info| {
                    let material_instance_data =
                        self.get_material_instance_data(&emitter_data_create_info._material_instance_name);
                    let mesh_data = self.get_mesh_data(&emitter_data_create_info._mesh_name);
                    EmitterData::create_emitter_data(
                        emitter_data_create_info,
                        material_instance_data.clone(),
                        mesh_data.clone(),
                    )
                })
                .collect();
            let effect_data =
                EffectData::create_effect_data(&effect_data_name, &effect_data_create_info, emitter_data_list);
            self._effect_data_map.insert(effect_data_name.clone(), newRcRefCell(effect_data));
        }
    }

    pub fn unload_effect_data_list(&mut self) {
        for effect_data in self._effect_data_map.values() {
            effect_data.borrow_mut().destroy_effect_data();
        }
        self._effect_data_map.clear();
    }

    pub fn has_effect_data(&self, resource_name: &str) -> bool {
        self._effect_data_map.contains_key(resource_name)
    }

    pub fn get_effect_data(&self, resource_name: &str) -> &RcRefCell<EffectData<'a>> {
        get_resource_data(
            "effect_data",
            &self._effect_data_map,
            resource_name,
            DEFAULT_EFFECT_NAME,
        )
    }

    // FontData
    pub fn load_font_data_list(&mut self, renderer_context: &RendererContext) {
        log::info!("    load_font_data_list");
        let font_source_directory = PathBuf::from(FONT_SOURCE_DIRECTORY);
        let font_source_files: Vec<PathBuf> = self.collect_resources(&font_source_directory, &EXT_FONT_SOURCE);
        for font_source_file in font_source_files {
            if font_source_file.to_string_lossy().contains("Bold") {
                continue;
            }
            if !font_source_file.exists() {
                continue;
            }
            let font_bytes =
                std::fs::read(&font_source_file).unwrap_or_else(|_| system::load(&font_source_file).into_inner());

            let has_hangul_glyph = swash::FontRef::from_index(&font_bytes, 0)
                .map(|font_ref| font_ref.charmap().map('\u{AC00}') != 0)
                .unwrap_or(false);
            let is_korean_source = has_hangul_glyph
                || font_source_file.to_string_lossy().contains("Coding")
                || font_source_file.to_string_lossy().contains("Nanum")
                || font_source_file.to_string_lossy().contains("D2")
                || font_source_file.to_string_lossy().contains("Pretendard");

            let block_key = if is_korean_source { "Korean" } else { "Basic_Latin" };
            let font_name = get_unique_resource_name(&self._font_data_map, &font_source_directory, &font_source_file);
            let font_data_name = format!("{}_{}", font_name, block_key);
            let font_texture_name = format!("fonts/{}_{}", font_name, block_key);

            if !self.has_texture_data(&font_texture_name) {
                let texture_create_info: TextureCreateInfo<u8> = TextureCreateInfo {
                    _texture_name: font_texture_name.clone(),
                    _texture_width: DYNAMIC_FONT_ATLAS_SIZE,
                    _texture_height: DYNAMIC_FONT_ATLAS_SIZE,
                    _texture_layers: 1,
                    _texture_format: vk::Format::R8_UNORM,
                    _texture_view_type: vk::ImageViewType::TYPE_2D,
                    _texture_initial_data_list: Vec::new(),
                    _enable_mipmap: false,
                    _enable_anisotropy: false,
                    ..Default::default()
                };
                let texture_data = newRcRefCell(renderer_context.create_texture(&texture_create_info));
                self.register_texture_data(font_texture_name.clone(), texture_data);
            }

            let texture_data = self.get_texture_data(&font_texture_name);
            let font_data = newRcRefCell(FontData::create_dynamic_font_data(
                &font_data_name,
                font_bytes,
                texture_data.clone(),
            ));
            font_data.borrow().sync_dynamic_font_atlas(renderer_context);
            self._font_data_map.insert(font_data_name, font_data);
        }
    }

    pub fn unload_font_data_list(&mut self) {
        self._font_data_map.clear();
    }

    pub fn has_font_data(&self, resource_name: &str) -> bool {
        self._font_data_map.contains_key(resource_name)
    }

    pub fn get_default_font_data(&self) -> &RcRefCell<FontData> {
        if self._font_data_map.contains_key("Pretendard-Regular_Korean") {
            get_resource_data_must("font_data", &self._font_data_map, "Pretendard-Regular_Korean")
        } else if self._font_data_map.contains_key("D2Coding-Regular_Korean") {
            get_resource_data_must("font_data", &self._font_data_map, "D2Coding-Regular_Korean")
        } else if self._font_data_map.contains_key("NanumGothicCoding-Regular_Korean") {
            get_resource_data_must("font_data", &self._font_data_map, "NanumGothicCoding-Regular_Korean")
        } else if self._font_data_map.contains_key(DEFAULT_FONT_NAME) {
            get_resource_data_must("font_data", &self._font_data_map, DEFAULT_FONT_NAME)
        } else if self._font_data_map.contains_key("UbuntuSansMono-Regular_Basic_Latin") {
            get_resource_data_must("font_data", &self._font_data_map, "UbuntuSansMono-Regular_Basic_Latin")
        } else if let Some((_, first_font)) = self._font_data_map.iter().next() {
            first_font
        } else {
            panic!("No font data available in EngineResources!");
        }
    }

    pub fn get_font_data(&self, resource_name: &str) -> &RcRefCell<FontData> {
        get_resource_data_must("font_data", &self._font_data_map, resource_name)
    }

    pub fn sync_dynamic_font_atlases(&self, renderer_context: &RendererContext) {
        for font_data in self._font_data_map.values() {
            font_data.borrow().sync_dynamic_font_atlas(renderer_context);
        }
    }
}
