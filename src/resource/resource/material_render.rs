use super::*;

impl<'a> EngineResources<'a> {
    // Framebuffer
    pub fn load_framebuffer_data_list(&mut self, renderer_context: &RendererContext) {
        log::info!("    load_framebuffer_data_list");
        for render_pass_data in self._render_pass_data_map.values() {
            let render_pass_data = render_pass_data.borrow();
            for (_key, render_pass_data_create_info) in self._render_pass_data_create_info_map.iter() {
                if render_pass_data_create_info._render_pass_create_info_name == render_pass_data._render_pass_data_name
                {
                    if render_pass_data_create_info._render_pass_framebuffer_create_info.is_valid() {
                        let framebuffer_data = framebuffer::create_framebuffer_data(
                            renderer_context.get_device(),
                            renderer_context.get_debug_utils(),
                            render_pass_data._render_pass,
                            render_pass_data._render_pass_data_name.as_str(),
                            render_pass_data_create_info._render_pass_framebuffer_create_info.clone(),
                        );
                        self._framebuffer_data_list_map.insert(
                            render_pass_data._render_pass_data_name.clone(),
                            newRcRefCell(framebuffer_data),
                        );
                        break;
                    }
                }
            }
        }
    }

    pub fn unload_framebuffer_data_list(&mut self, renderer_context: &RendererContext) {
        for framebuffer_data in self._framebuffer_data_list_map.values() {
            framebuffer::destroy_framebuffer_data(renderer_context.get_device(), &framebuffer_data.borrow());
        }
        self._framebuffer_data_list_map.clear();
    }

    pub fn has_framebuffer_data(&self, resource_name: &str) -> bool {
        self._framebuffer_data_list_map.contains_key(resource_name)
    }

    pub fn get_framebuffer_data(&self, resource_name: &str) -> &RcRefCell<FramebufferData<'a>> {
        get_resource_data_must("framebuffer_data", &self._framebuffer_data_list_map, resource_name)
    }

    // render pass data create info
    pub fn load_render_pass_data_create_infos(&mut self, renderer_context: &RendererContext) {
        let render_pass_data_create_infos = renderer_context.get_render_pass_data_create_infos();
        for render_pass_data_create_info in render_pass_data_create_infos.iter() {
            self._render_pass_data_create_info_map.insert(
                render_pass_data_create_info._render_pass_create_info_name.clone(),
                render_pass_data_create_info.clone(),
            );
        }

        {
            unsafe {
                (*self._callback_load_render_pass_create_infos)(
                    renderer_context,
                    &mut self._render_pass_data_create_info_map,
                );
            }
        }
    }

    pub fn unload_render_pass_data_create_infos(&mut self, _renderer_context: &RendererContext) {
        self._render_pass_data_create_info_map.clear();
    }

    pub fn get_render_pass_data_create_info(&self, resource_name: &str) -> &RenderPassDataCreateInfo {
        if let Some(resource) = self._render_pass_data_create_info_map.get(resource_name) {
            return resource;
        };
        panic!("not found resource: {:?}", resource_name);
    }

    // render pass data
    pub fn load_render_pass_data_list(&mut self, renderer_context: &RendererContext<'a>) {
        log::info!("    load_render_pass_data_list");

        let render_pass_data_create_info_map = ptr_as_ref(&self._render_pass_data_create_info_map);
        for (_key, render_pass_data_create_info) in render_pass_data_create_info_map.iter() {
            let mut descriptor_data_list: Vec<RcRefCell<DescriptorData>> = Vec::new();
            for pipeline_data_create_info in render_pass_data_create_info._pipeline_data_create_infos.iter() {
                descriptor_data_list.push(self.get_descriptor_data(
                    renderer_context,
                    &render_pass_data_create_info._render_pass_create_info_name,
                    pipeline_data_create_info,
                ));
            }
            let default_render_pass_data = render_pass::create_render_pass_data(
                renderer_context,
                render_pass_data_create_info,
                &descriptor_data_list,
            );
            self._render_pass_data_map.insert(
                default_render_pass_data.get_render_pass_data_name().clone(),
                newRcRefCell(default_render_pass_data),
            );
        }
    }

    pub fn unload_render_pass_data_list(&mut self, renderer_context: &RendererContext) {
        for render_pass_data in self._render_pass_data_map.values() {
            render_pass::destroy_render_pass_data(renderer_context.get_device(), &(*render_pass_data).borrow());
        }
        self._render_pass_data_map.clear()
    }

    pub fn has_render_pass_data(&self, resource_name: &str) -> bool {
        self._render_pass_data_map.contains_key(resource_name)
    }

    pub fn get_render_pass_data(&self, resource_name: &str) -> &RcRefCell<RenderPassData<'a>> {
        get_resource_data_must("render_pass_data", &self._render_pass_data_map, resource_name)
    }

    pub fn get_default_render_pass_data(&self) -> &RcRefCell<RenderPassData<'a>> {
        self.get_render_pass_data(DEFAULT_RENDER_PASS_NAME)
    }

    pub fn get_render_pass_pipeline_data(
        &self,
        render_pass_data_name: &str,
        pipeline_data_name: &str,
    ) -> RenderPassPipelineData<'a> {
        let render_pass_data_refcell = self.get_render_pass_data(render_pass_data_name);
        let render_pass_data = render_pass_data_refcell.borrow();
        let pipeline_data = render_pass_data.get_pipeline_data(pipeline_data_name);
        RenderPassPipelineData {
            _render_pass_data: render_pass_data_refcell.clone(),
            _pipeline_data: pipeline_data.clone(),
        }
    }

    // Material_data_list
    pub fn load_material_data_list(&mut self) {
        log::info!("    load_material_data_list");
        let material_directory = PathBuf::from(MATERIAL_DIRECTORY);
        let material_files = self.collect_resources(&material_directory.as_path(), &[EXT_MATERIAL]);
        for material_file in material_files {
            let material_name = get_unique_resource_name(&self._material_data_map, &material_directory, &material_file);
            let loaded_contents = system::load(material_file);
            let contents: Value = serde_json::from_reader(loaded_contents).expect("Failed to deserialize.");
            let material_create_info = match contents {
                Value::Object(material_create_info) => material_create_info,
                _ => panic!("material parsing error"),
            };
            let pipeline_create_infos = material_create_info.get("pipelines").unwrap().as_array().unwrap();
            let render_pass_pipeline_data_list: Vec<Option<RenderPassPipelineData<'a>>> =
                pipeline_create_infos
                    .iter()
                    .map(|pipeline_create_info| {
                        let render_pass_data_name = match pipeline_create_info.get("render_pass").unwrap() {
                            Value::String(render_pass_data_name) => render_pass_data_name,
                            _ => panic!("failed to parsing render_pass"),
                        };
                        let pipeline_data_name = match pipeline_create_info.get("pipeline").unwrap() {
                            Value::String(pipeline_data_name) => pipeline_data_name,
                            _ => panic!("failed to parsing pipeline"),
                        };

                        if self.has_render_pass_data(render_pass_data_name.as_str()) {
                            Some(self.get_render_pass_pipeline_data(
                                render_pass_data_name.as_str(),
                                pipeline_data_name.as_str(),
                            ))
                        } else {
                            None
                        }
                    })
                    .collect();

            let empty_object: serde_json::Map<String, Value> = serde_json::Map::new();
            let material_parameters = match material_create_info.get("material_parameters") {
                Some(Value::Object(material_parameters)) => material_parameters,
                _ => &empty_object,
            };

            let is_translucent = material_create_info.get("is_translucent").and_then(|v| v.as_bool()).unwrap_or(false);

            let material_data = MaterialData::create_material_with_flags(
                &material_name,
                &render_pass_pipeline_data_list,
                material_parameters,
                is_translucent,
            );
            self._material_data_map.insert(material_name.clone(), newRcRefCell(material_data));
        }
    }

    pub fn unload_material_data_list(&mut self) {
        for material_data in self._material_data_map.values() {
            material_data.borrow().destroy_material();
        }
        self._material_data_map.clear();
    }

    pub fn has_material_data(&self, resource_name: &str) -> bool {
        self._material_data_map.contains_key(resource_name)
    }

    pub fn get_material_data(&self, resource_name: &str) -> &RcRefCell<MaterialData<'a>> {
        get_resource_data_must("material_data", &self._material_data_map, resource_name)
    }

    // MaterialInstance_data_list
    pub(super) fn resolve_active_font_texture_name(&self) -> String {
        if crate::core::engine_service_locator::is_engine_core_valid() {
            let ui_manager = crate::core::engine_service_locator::get_ui_manager();
            if let Ok(active_font) = ui_manager._font_data.try_borrow() {
                if !active_font._font_data_name.is_empty() {
                    let candidate = format!("fonts/{}", active_font._font_data_name);
                    if self.has_texture_data(&candidate) {
                        return candidate;
                    }
                }
            }
        }
        let default_font_name = if !self._font_data_map.is_empty() {
            self.get_default_font_data().borrow()._font_data_name.clone()
        } else {
            String::from(DEFAULT_FONT_NAME)
        };
        if !default_font_name.is_empty() {
            format!("fonts/{}", default_font_name)
        } else {
            format!("fonts/{}", DEFAULT_FONT_NAME)
        }
    }

    pub(super) fn apply_active_font_texture_parameter(
        material_instance_name: &str,
        material_parameters: &mut serde_json::Map<String, Value>,
        has_explicit_font_param: bool,
        active_font_texture_name: &str,
    ) {
        if !has_explicit_font_param
            && (material_parameters.contains_key(TEXTURE_FONT_MATERIAL_PARAMETER_NAME)
                || material_instance_name == DEFAULT_RENDER_FONT_MATERIAL_INSTANCE_NAME
                || material_instance_name == DEFAULT_RENDER_UI_MATERIAL_INSTANCE_NAME)
        {
            material_parameters.insert(
                String::from(TEXTURE_FONT_MATERIAL_PARAMETER_NAME),
                Value::String(active_font_texture_name.to_string()),
            );
        }
    }

    pub fn load_material_instance_data_list(&mut self, renderer_context: &'a RendererContext<'a>, is_reload: bool) {
        log::info!("    load_material_instance_data_list");
        self.load_material_instance_data_list_filtered(renderer_context, is_reload, None);
    }

    pub(super) fn load_material_instance_data_list_filtered(
        &mut self,
        renderer_context: &'a RendererContext<'a>,
        is_reload: bool,
        allowed_game_names: Option<&HashSet<String>>,
    ) {
        let material_instance_entries: Vec<(String, String, serde_json::Map<String, Value>, bool)> = if is_reload
            && !self._material_instance_data_map.is_empty()
        {
            self._material_instance_data_map
                .iter()
                .map(|(name, mat_inst_cell)| {
                    let mat_inst = mat_inst_cell.borrow();
                    let mat_data_name = mat_inst._material_data.borrow()._material_data_name.clone();
                    let is_engine_resource = self
                        ._relative_resource_file_path_map
                        .get(&PathBuf::from(format!("material_instances/{}.matinst", name)))
                        .map(|path| self.is_engine_resource_file(path))
                        .unwrap_or(false);
                    (
                        name.clone(),
                        mat_data_name,
                        mat_inst._material_parameters.clone(),
                        is_engine_resource,
                    )
                })
                .collect()
        } else {
            let material_instance_directory = PathBuf::from(MATERIAL_INSTANCE_DIRECTORY);
            let material_instance_files =
                self.collect_resources(&material_instance_directory, &[EXT_MATERIAL_INSTANCE]);
            let mut entries = Vec::with_capacity(material_instance_files.len());
            let mut seen_names = std::collections::HashSet::new();
            for material_instance_file in material_instance_files.iter() {
                let is_engine_resource = self.is_engine_resource_file(material_instance_file);
                let base_name = get_resource_name_from_file_path(&material_instance_directory, &material_instance_file);
                if !is_reload {
                    if let Some(allowed) = allowed_game_names {
                        if !is_engine_resource && !allowed.contains(&base_name) {
                            continue;
                        }
                    }
                    if self._material_instance_data_map.contains_key(&base_name) {
                        continue;
                    }
                }
                let mut material_instance_name = base_name.clone();
                if !is_reload {
                    let mut index = 0;
                    while self._material_instance_data_map.contains_key(&material_instance_name)
                        || seen_names.contains(&material_instance_name)
                    {
                        material_instance_name = format!("{}_{}", base_name, index);
                        index += 1;
                    }
                    seen_names.insert(material_instance_name.clone());
                }

                let loaded_contents = system::load(material_instance_file);
                let contents: Value = serde_json::from_reader(loaded_contents).expect("Failed to deserialize.");
                let material_instance_create_info = match contents {
                    Value::Object(material_instance_create_info) => material_instance_create_info,
                    _ => panic!("material instance parsing error"),
                };
                let material_data_name = match material_instance_create_info.get("material_name").unwrap() {
                    Value::String(material_data_name) => material_data_name.clone(),
                    _ => panic!("material name parsing error"),
                };

                let material_parameters: serde_json::Map<String, Value> =
                    match material_instance_create_info.get("material_parameters") {
                        Some(Value::Object(material_parameters)) => material_parameters.clone(),
                        _ => serde_json::Map::new(),
                    };
                entries.push((
                    material_instance_name,
                    material_data_name,
                    material_parameters,
                    is_engine_resource,
                ));
            }
            entries
        };

        let active_font_texture_name = self.resolve_active_font_texture_name();

        for (material_instance_name, material_data_name, mut material_parameters, is_engine_resource) in
            material_instance_entries
        {
            let has_explicit_font_param = material_parameters.contains_key(TEXTURE_FONT_MATERIAL_PARAMETER_NAME);
            let material_data = self.get_material_data(material_data_name.as_str()).clone();
            let default_material_parameters = &material_data.borrow()._material_parameters;
            for (key, value) in default_material_parameters.iter() {
                if false == material_parameters.contains_key(key) {
                    material_parameters.insert(key.to_string(), value.clone());
                }
            }

            // Ensure deferred UI/font material instances (e.g. `ui/items/*.matinst`) bind the active font atlas
            // rather than keeping `render_ui.mat`'s static fallback after `UIManager::set_font_data` already ran.
            Self::apply_active_font_texture_parameter(
                &material_instance_name,
                &mut material_parameters,
                has_explicit_font_param,
                &active_font_texture_name,
            );

            let force_sync_load = is_engine_resource || (!is_reload && allowed_game_names.is_some());

            // Pin all textures referenced by material instances so they are never evicted by GC while bound
            for (_key, value) in material_parameters.iter() {
                if let Value::String(texture_name) = value {
                    self.pin_texture_data(texture_name);
                }
            }

            let pipeline_bind_create_infos = material_data
                .borrow()
                ._render_pass_pipeline_data_map
                .iter()
                .map(|(_key, render_pass_pipeline_data)| {
                    let descriptor_data_create_infos = &render_pass_pipeline_data
                        ._pipeline_data
                        .borrow()
                        ._descriptor_data
                        ._descriptor_data_create_infos;
                    let descriptor_resource_infos_list = constants::SWAPCHAIN_IMAGE_INDICES
                        .iter()
                        .map(|swapchain_index| {
                            let descriptor_resource_infos = descriptor_data_create_infos
                                .iter()
                                .map(|descriptor_data_create_info| {
                                    let material_parameter_name = &descriptor_data_create_info._descriptor_name;
                                    let material_parameter_resource_type =
                                        &descriptor_data_create_info._descriptor_resource_type;
                                    let maybe_material_parameter = material_parameters.get(material_parameter_name);
                                    let descriptor_resource_info = match material_parameter_resource_type {
                                        DescriptorResourceType::UniformBuffer
                                        | DescriptorResourceType::StorageBuffer => {
                                            let uniform_buffer_data = renderer_context
                                                .get_shader_buffer_data_from_str(material_parameter_name.as_str());
                                            uniform_buffer_data._descriptor_buffer_infos[*swapchain_index].clone()
                                        }
                                        DescriptorResourceType::Sampler => {
                                            let sampler =
                                                renderer_context.get_sampler_from_str(material_parameter_name.as_str());
                                            DescriptorResourceInfo::DescriptorSamplerInfo(vk::DescriptorImageInfo {
                                                sampler: *sampler,
                                                image_view: vk::ImageView::null(),
                                                image_layout: vk::ImageLayout::UNDEFINED,
                                            })
                                        }
                                        DescriptorResourceType::ImmutableSamplerArray => {
                                            DescriptorResourceInfo::ImmutableSampler
                                        }
                                        DescriptorResourceType::Image
                                        | DescriptorResourceType::Texture
                                        | DescriptorResourceType::StorageTexture => {
                                            let texture_data = match maybe_material_parameter {
                                                Some(Value::String(value)) => {
                                                    self.get_loaded_or_fallback_texture_data(value, force_sync_load)
                                                }
                                                _ => self.get_texture_data(DEFAULT_TEXTURE_NAME),
                                            };
                                            let mut image_info = if descriptor_data_create_info.use_sub_image() {
                                                texture_data.borrow().get_sub_image_info(
                                                    descriptor_data_create_info._descriptor_image_layer,
                                                    descriptor_data_create_info._descriptor_image_mip_level,
                                                )
                                            } else {
                                                texture_data.borrow().get_default_image_info()
                                            };
                                            if *material_parameter_resource_type == DescriptorResourceType::Image {
                                                image_info.sampler = vk::Sampler::null();
                                            }
                                            DescriptorResourceInfo::DescriptorImageInfo(image_info)
                                        }
                                        DescriptorResourceType::RenderTarget
                                        | DescriptorResourceType::StorageRenderTarget => {
                                            let texture_data = renderer_context
                                                .get_render_target_from_str(material_parameter_name.as_str());
                                            if descriptor_data_create_info.use_sub_image() {
                                                DescriptorResourceInfo::DescriptorImageInfo(
                                                    texture_data.get_sub_image_info(
                                                        descriptor_data_create_info._descriptor_image_layer,
                                                        descriptor_data_create_info._descriptor_image_mip_level,
                                                    ),
                                                )
                                            } else {
                                                DescriptorResourceInfo::DescriptorImageInfo(
                                                    texture_data.get_default_image_info(),
                                                )
                                            }
                                        }
                                        DescriptorResourceType::AccelerationStructure => {
                                            log::info!(
                                                ">>> TEST CODE: load_material_instance_data_list: {:?}",
                                                material_instance_name
                                            );
                                            log::info!("    WriteDescriptorSetAccelerationStructure");
                                            let ray_tracing_data = renderer_context.get_ray_tracing_test_data();
                                            ray_tracing_data.get_top_level_descriptor_resource_info()
                                        }
                                    };
                                    return descriptor_resource_info;
                                })
                                .collect();
                            return descriptor_resource_infos;
                        })
                        .collect();

                    // update push constant
                    let mut push_constant_data_list =
                        render_pass_pipeline_data._pipeline_data.borrow()._push_constant_data_list.clone();
                    for push_constant_data in push_constant_data_list.iter_mut() {
                        push_constant_data._push_constant.update_material_parameters(&material_parameters);
                    }

                    // create PipelineBindingDataCreateInfo
                    PipelineBindingDataCreateInfo {
                        _render_pass_pipeline_data: render_pass_pipeline_data.clone(),
                        _descriptor_resource_infos_list: descriptor_resource_infos_list,
                        _push_constant_data_list: push_constant_data_list,
                    }
                })
                .collect();

            let material_instance_data = MaterialInstanceData::create_material_instance(
                renderer_context.get_device(),
                renderer_context.get_debug_utils(),
                &material_instance_name,
                &material_data,
                &material_parameters,
                pipeline_bind_create_infos,
            );

            if is_reload && self.has_material_instance_data(&material_instance_name) {
                // replace material_instance_data
                let exists_material_instance_data: &mut MaterialInstanceData =
                    &mut self.get_material_instance_data(&material_instance_name).borrow_mut();
                *exists_material_instance_data = material_instance_data;
            } else {
                self._material_instance_data_map
                    .insert(material_instance_name.clone(), newRcRefCell(material_instance_data));
            }
        }
    }

    pub fn unload_material_instance_data_list(&mut self, is_reload: bool) {
        for material_instance_data in self._material_instance_data_map.values() {
            (*material_instance_data).borrow().destroy_material_instance();
        }

        if false == is_reload {
            self._material_instance_data_map.clear();
        }
    }

    pub fn has_material_instance_data(&self, resource_name: &str) -> bool {
        self._material_instance_data_map.contains_key(resource_name)
    }

    pub fn get_material_instance_data(&self, resource_name: &str) -> &RcRefCell<MaterialInstanceData<'a>> {
        get_resource_data_must(
            "material_instance_data",
            &self._material_instance_data_map,
            resource_name,
        )
    }

    // Descriptor_data_list
    pub(super) fn get_or_create_descriptor_set_layout(
        &mut self,
        renderer_context: &RendererContext<'a>,
        descriptor_name: &str,
        descriptor_data_create_infos: &[crate::vulkan_context::descriptor::DescriptorDataCreateInfo],
    ) -> vk::DescriptorSetLayout {
        let global_samplers = renderer_context.get_global_samplers();
        let cache_key =
            descriptor::build_descriptor_set_layout_cache_key(descriptor_data_create_infos, global_samplers);
        if let Some(&cached_layout) = self._descriptor_set_layout_cache.get(&cache_key) {
            return cached_layout;
        }
        let layout = descriptor::create_descriptor_set_layout_for_infos(
            renderer_context.get_device(),
            renderer_context.get_debug_utils(),
            descriptor_name,
            descriptor_data_create_infos,
            global_samplers,
        );
        self._descriptor_set_layout_cache.insert(cache_key, layout);
        layout
    }

    pub fn get_descriptor_data(
        &mut self,
        renderer_context: &RendererContext<'a>,
        render_pass_name: &String,
        pipeline_data_create_info: &PipelineDataCreateInfo,
    ) -> RcRefCell<DescriptorData<'a>> {
        let descriptor_name: String = format!(
            "{}{}",
            render_pass_name, pipeline_data_create_info._pipeline_data_create_info_name
        );
        let descriptor_data_create_infos = &pipeline_data_create_info._descriptor_data_create_infos;
        // TODO: Let's set an appropriate max_descriptor_pool_count according to the render pass
        let max_descriptor_pool_count: u32 =
            (constants::get_engine_config()._max_descriptor_pool_alloc_count * constants::SWAPCHAIN_IMAGE_COUNT) as u32;
        if let Some(descriptor_data) = self._descriptor_data_map.get(&descriptor_name) {
            return descriptor_data.clone();
        }
        let descriptor_set_layout = self.get_or_create_descriptor_set_layout(
            renderer_context,
            descriptor_name.as_str(),
            descriptor_data_create_infos,
        );
        let sampler_array_count = renderer_context.get_global_samplers().len().max(1) as u32;
        let descriptor_data = newRcRefCell(descriptor::create_descriptor_data_with_layout(
            renderer_context.get_device(),
            renderer_context.get_debug_utils(),
            descriptor_name.as_str(),
            descriptor_data_create_infos,
            sampler_array_count,
            descriptor_set_layout,
            false,
            max_descriptor_pool_count,
        ));
        self._descriptor_data_map.insert(descriptor_name, descriptor_data.clone());
        descriptor_data
    }

    pub fn unload_descriptor_data_list(&mut self, renderer_context: &RendererContext) {
        for descriptor_data in self._descriptor_data_map.values() {
            descriptor::destroy_descriptor_data(renderer_context.get_device(), &(*descriptor_data).borrow());
        }
        self._descriptor_data_map.clear();
    }

    pub fn unload_descriptor_set_layout_cache(&mut self, renderer_context: &RendererContext) {
        for &layout in self._descriptor_set_layout_cache.values() {
            if layout != vk::DescriptorSetLayout::null() {
                descriptor::destroy_descriptor_set_layout(renderer_context.get_device(), layout);
            }
        }
        self._descriptor_set_layout_cache.clear();
    }

    // SceneData
    pub fn load_scene_data_list(&mut self, _renderer_context: &RendererContext) {
        log::info!("    load_scene_data_list");
        let scene_directory = PathBuf::from(SCENE_DIRECTORY);
        let scene_data_files: Vec<PathBuf> = self.collect_resources(&scene_directory, &[EXT_SCENE]);
        for scene_data_file in scene_data_files {
            let scene_data_name =
                get_unique_resource_name(&self._scene_data_create_infos_map, &scene_directory, &scene_data_file);
            let loaded_contents = system::load(&scene_data_file);
            let scene_data_create_info: SceneDataCreateInfo =
                serde_json::from_reader(loaded_contents).expect("Failed to deserialize.");
            self._scene_data_create_infos_map.insert(scene_data_name.clone(), newRcRefCell(scene_data_create_info));
        }
    }

    pub fn unload_scene_data_list(&mut self, _renderer_context: &RendererContext) {
        self._scene_data_create_infos_map.clear();
    }

    pub fn save_scene_data(&mut self, scene_data_name: &str, scene_data_create_info: &SceneDataCreateInfo) {
        let mut scene_data_filepath = PathBuf::from(APPLICATION_RESOURCE_PATH);
        scene_data_filepath.push(SCENE_DIRECTORY);
        scene_data_filepath.push(scene_data_name);
        scene_data_filepath.set_extension(EXT_SCENE);
        let mut write_file = File::create(&scene_data_filepath).expect("Failed to create file");
        let mut write_contents: String = serde_json::to_string(&scene_data_create_info).expect("Failed to serialize.");
        write_contents = write_contents.replace(",\"", ",\n\"");
        write_file.write_all(write_contents.as_bytes()).expect("Failed to write");

        self._scene_data_create_infos_map.insert(
            String::from(scene_data_name),
            newRcRefCell(scene_data_create_info.clone()),
        );
    }

    pub fn has_scene_data(&self, resource_name: &str) -> bool {
        self._scene_data_create_infos_map.get(resource_name).is_some()
    }

    pub fn get_scene_data(&self, resource_name: &str) -> &RcRefCell<SceneDataCreateInfo> {
        get_resource_data_must("scene_data", &self._scene_data_create_infos_map, resource_name)
    }
}
