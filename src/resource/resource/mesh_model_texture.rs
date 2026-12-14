use super::*;

impl<'a> EngineResources<'a> {
    // ModelData
    pub fn load_model_data(model_name: &str, meta_data: &MetaData) -> Option<ModelData<'a>> {
        let file_path = if meta_data._resource_file_path.is_file() {
            &meta_data._resource_file_path
        } else if meta_data._source_file_path.is_file() {
            &meta_data._source_file_path
        } else {
            log::error!("Model file not found: {:?}", meta_data);
            return None;
        };

        let loaded_contents = system::load(file_path);
        let model_data_info: ModelDataInfo = match serde_json::from_reader(loaded_contents) {
            Ok(info) => info,
            Err(e) => {
                log::error!("Failed to deserialize model {}: {:?}", model_name, e);
                return None;
            }
        };

        let engine_resources = get_engine_resources();
        let mesh_name = &model_data_info._mesh;
        let mesh_data = if !mesh_name.is_empty() {
            if let Some(entry) = engine_resources._mesh_data_map.get(mesh_name) {
                if let Some(loaded) = entry.get_loaded_data() {
                    loaded
                } else {
                    engine_resources.request_mesh_data(mesh_name);
                    engine_resources.get_mesh_data(DEFAULT_MESH_NAME).clone()
                }
            } else {
                engine_resources.get_mesh_data(DEFAULT_MESH_NAME).clone()
            }
        } else {
            engine_resources.get_mesh_data(DEFAULT_MESH_NAME).clone()
        };
        let material_instance_count = model_data_info._material_instances.len();
        let geometry_data_count = mesh_data.borrow().get_geometry_data_count();
        let num_materials = geometry_data_count.max(material_instance_count).max(1);

        let material_instance_data_list: Vec<RcRefCell<MaterialInstanceData<'a>>> = (0..num_materials)
            .map(|index| {
                if 0 < material_instance_count {
                    let material_index = 0.max(index.min(material_instance_count - 1));
                    engine_resources
                        .get_material_instance_data(&model_data_info._material_instances[material_index])
                        .clone()
                } else {
                    engine_resources.get_material_instance_data(DEFAULT_MATERIAL_INSTANCE_NAME).clone()
                }
            })
            .collect();

        Some(ModelData::create_model_data(
            &model_name.to_string(),
            &mesh_data,
            material_instance_data_list,
            &model_data_info,
        ))
    }

    pub fn load_model_data_list(&mut self) {
        log::info!("    load_model_data_list");
        self.catalog_model_entries(false);
    }

    pub(super) fn catalog_model_entries(&mut self, filter_only_default: bool) {
        let model_directory = PathBuf::from(MODEL_DIRECTORY);
        let model_files: Vec<PathBuf> = self.collect_resources(&model_directory, &[EXT_MODEL]);
        for model_file in model_files {
            let base_model_name = get_resource_name_from_file_path(&model_directory, &model_file);
            if filter_only_default && base_model_name != DEFAULT_MODEL_NAME {
                continue;
            }
            if self._model_data_map.contains_key(&base_model_name) {
                continue;
            }
            let meta_data = MetaData::new(&model_file, &model_file);
            let entry = if base_model_name == DEFAULT_MODEL_NAME {
                ResourceEntry::new_pinned(base_model_name.clone(), meta_data)
            } else {
                ResourceEntry::new(base_model_name.clone(), meta_data)
            };
            self._model_data_map.insert(base_model_name, entry);
        }

        // Preload & Pin default model
        if self._model_data_map.contains_key(DEFAULT_MODEL_NAME) {
            let _ = self.get_model_data(DEFAULT_MODEL_NAME);
            self.pin_model_data(DEFAULT_MODEL_NAME);
        }
    }

    pub fn unload_model_data_list(&mut self) {
        for entry in self._model_data_map.values() {
            entry.unload_with(|model_data| {
                model_data.borrow().destroy_model_data();
            });
        }
        self._model_data_map.clear();
    }

    pub fn has_model_data(&self, resource_name: &str) -> bool {
        self._model_data_map.contains_key(resource_name)
    }

    pub fn get_model_data(&self, resource_name: &str) -> &RcRefCell<ModelData<'a>> {
        get_resource_entry_data(
            "model_data",
            &self._model_data_map,
            resource_name,
            DEFAULT_MODEL_NAME,
            |model_name, meta_data| Self::load_model_data(model_name, meta_data),
        )
    }

    // Mesh Loader
    pub fn register_mesh_data(
        &mut self,
        renderer_context: &RendererContext<'a>,
        mesh_name: &String,
        mesh_data_create_info: MeshDataCreateInfo,
    ) {
        let mut geometry_data_list: Vec<RcRefCell<GeometryData>> = Vec::new();
        for (i, geometry_create_info) in mesh_data_create_info._geometry_create_infos.iter().enumerate() {
            let geomtery_name: String = format!("{}_{}", mesh_name, i);
            let geometry_data = renderer_context.create_geometry_buffer(&geomtery_name, geometry_create_info);
            geometry_data_list.push(newRcRefCell(geometry_data));
        }

        let mesh_data = newRcRefCell(MeshData::create_mesh_data(
            mesh_name,
            mesh_data_create_info,
            geometry_data_list,
        ));
        let entry = ResourceEntry::new_pinned(mesh_name.clone(), MetaData::default());
        entry.set_loaded_data(mesh_data);
        self._mesh_data_map.insert(mesh_name.clone(), entry);
    }

    pub fn load_mesh_data_list(&mut self, renderer_context: &RendererContext<'a>) {
        log::info!("    load_mesh_data_list");
        self.register_primitive_meshes(renderer_context);
        self.catalog_mesh_entries();
    }

    pub(super) fn register_primitive_meshes(&mut self, renderer_context: &RendererContext<'a>) {
        if !self._mesh_data_map.contains_key("quad") {
            self.register_mesh_data(
                renderer_context,
                &String::from("quad"),
                geometry_buffer::quad_mesh_create_info(),
            );
        }
        if !self._mesh_data_map.contains_key("cube") {
            self.register_mesh_data(
                renderer_context,
                &String::from("cube"),
                geometry_buffer::cube_mesh_create_info(),
            );
        }
        if !self._mesh_data_map.contains_key("sphere") {
            self.register_mesh_data(
                renderer_context,
                &String::from("sphere"),
                geometry_buffer::sphere_mesh_create_info(6, 10),
            );
        }
        if !self._mesh_data_map.contains_key("shard") {
            self.register_mesh_data(
                renderer_context,
                &String::from("shard"),
                geometry_buffer::shard_mesh_create_info(),
            );
        }
    }

    pub(super) fn catalog_mesh_entries(&mut self) {
        let mesh_directory = PathBuf::from(MESH_DIRECTORY);
        let mesh_source_directory = PathBuf::from(MESH_SOURCE_DIRECTORY);
        let resource_ext = if USE_JSON_FOR_MESH { EXT_JSON } else { EXT_MESH };
        let mesh_files = self.collect_resources(mesh_directory.as_path(), &[resource_ext]);
        let mut mesh_file_map: HashMap<String, PathBuf> = HashMap::new();
        for mesh_file in mesh_files.iter() {
            let mesh_name = get_resource_name_from_file_path(&mesh_directory, &mesh_file);
            mesh_file_map.insert(mesh_name, mesh_file.clone());
        }
        let mesh_source_files = self.collect_resources(mesh_source_directory.as_path(), &EXT_MESH_SOURCE);
        for mesh_source_file in mesh_source_files {
            let base_mesh_name = get_resource_name_from_file_path(&mesh_source_directory, &mesh_source_file);
            if self._mesh_data_map.contains_key(&base_mesh_name) {
                continue;
            }
            let mesh_file_path = match mesh_file_map.get(&base_mesh_name) {
                Some(p) => p.clone(),
                None => {
                    let mut path = if mesh_source_file.starts_with(ENGINE_RESOURCE_PATH) {
                        PathBuf::from(ENGINE_RESOURCE_PATH)
                    } else {
                        PathBuf::from(APPLICATION_RESOURCE_PATH)
                    };
                    path.push(&mesh_directory);
                    path.push(&base_mesh_name);
                    path.set_extension(resource_ext);
                    path
                }
            };
            let meta_data = MetaData::new(&mesh_file_path, &mesh_source_file);
            let entry = ResourceEntry::new(base_mesh_name.clone(), meta_data);
            self._mesh_data_map.insert(base_mesh_name, entry);
        }

        for (mesh_name, mesh_file_path) in mesh_file_map {
            if !self._mesh_data_map.contains_key(&mesh_name) {
                let meta_data = MetaData::new(&mesh_file_path, &mesh_file_path);
                let entry = ResourceEntry::new(mesh_name.clone(), meta_data);
                self._mesh_data_map.insert(mesh_name, entry);
            }
        }
    }

    pub fn load_mesh_data(mesh_name: &str, meta_data: &MetaData) -> Option<MeshData> {
        let renderer_context = get_renderer_context();
        let mesh_data_create_info = if !LOAD_FROM_EXTERNAL_FOR_MESH && meta_data._resource_file_path.is_file() {
            let loaded_contents = system::load(&meta_data._resource_file_path);
            if USE_JSON_FOR_MESH {
                serde_json::from_reader(loaded_contents).ok()?
            } else {
                bincode::deserialize_from(loaded_contents).ok()?
            }
        } else if meta_data._source_file_path.is_file() {
            let src_file_ext = meta_data._source_file_path.extension().and_then(|ext| ext.to_str()).unwrap_or("");
            let create_info = match src_file_ext {
                EXT_OBJ => WaveFrontOBJ::get_mesh_data_create_infos(&meta_data._source_file_path),
                EXT_COLLADA => Collada::get_mesh_data_create_infos(&meta_data._source_file_path),
                EXT_GLTF_BINARY | EXT_GLTF => GLTF::get_mesh_data_create_infos(&meta_data._source_file_path),
                _ => {
                    if meta_data._resource_file_path.is_file() {
                        let loaded = system::load(&meta_data._resource_file_path);
                        if USE_JSON_FOR_MESH {
                            serde_json::from_reader(loaded).ok()?
                        } else {
                            bincode::deserialize_from(loaded).ok()?
                        }
                    } else {
                        log::error!("Unknown mesh source format: {:?}", meta_data);
                        return None;
                    }
                }
            };

            if !LOAD_FROM_EXTERNAL_FOR_MESH && !meta_data._resource_file_path.as_os_str().is_empty() {
                if let Some(parent) = meta_data._resource_file_path.parent() {
                    let _ = fs::create_dir_all(parent);
                }
                if let Ok(mut write_file) = File::create(&meta_data._resource_file_path) {
                    if USE_JSON_FOR_MESH {
                        if let Ok(contents) = serde_json::to_string(&create_info) {
                            let _ = write_file.write_all(contents.as_bytes());
                        }
                    } else {
                        if let Ok(contents) = bincode::serialize(&create_info) {
                            let _ = write_file.write_all(&contents);
                        }
                    }
                }
            }
            create_info
        } else if meta_data._resource_file_path.is_file() {
            let loaded_contents = system::load(&meta_data._resource_file_path);
            if USE_JSON_FOR_MESH {
                serde_json::from_reader(loaded_contents).ok()?
            } else {
                bincode::deserialize_from(loaded_contents).ok()?
            }
        } else {
            log::error!("Mesh file not found: {:?}", meta_data);
            return None;
        };

        let mut geometry_data_list: Vec<RcRefCell<GeometryData>> = Vec::new();
        for (i, geometry_create_info) in mesh_data_create_info._geometry_create_infos.iter().enumerate() {
            let geometry_name = format!("{}_{}", mesh_name, i);
            let geometry_data = renderer_context.create_geometry_buffer(&geometry_name, geometry_create_info);
            geometry_data_list.push(newRcRefCell(geometry_data));
        }

        Some(MeshData::create_mesh_data(
            &mesh_name.to_string(),
            mesh_data_create_info,
            geometry_data_list,
        ))
    }

    pub fn unload_mesh_data_list(&mut self, renderer_context: &RendererContext) {
        for entry in self._mesh_data_map.values() {
            entry.unload_with(|mesh_data| {
                for geometry_data in (*mesh_data).borrow().get_geometry_data_list() {
                    renderer_context.destroy_geometry_buffer(&geometry_data.borrow());
                }
            });
        }
        self._mesh_data_map.clear();
    }

    pub fn has_mesh_data(&self, resource_name: &str) -> bool {
        self._mesh_data_map.contains_key(resource_name)
    }

    pub fn get_loaded_mesh_data(&self, resource_name: &str) -> Option<RcRefCell<MeshData>> {
        self._mesh_data_map.get(resource_name).and_then(|entry| {
            if entry.is_loaded() {
                entry.get_loaded_data()
            } else {
                None
            }
        })
    }

    pub fn is_mesh_loaded(&self, resource_name: &str) -> bool {
        self._mesh_data_map.get(resource_name).map(|entry| entry.is_loaded()).unwrap_or(false)
    }

    pub fn notify_mesh_loaded(&self, mesh_name: &str, loaded_mesh: &RcRefCell<MeshData>) {
        for (model_name, model_entry) in self._model_data_map.iter() {
            if let Some(model_rc) = model_entry.get_loaded_data() {
                if let Ok(mut model) = model_rc.try_borrow_mut() {
                    if model._mesh_name == mesh_name {
                        model.update_model_data_resources();
                    }
                } else {
                    log::warn!("notify_mesh_loaded: Failed to borrow_mut ModelData '{}'", model_name);
                }
            }
        }

        if crate::core::engine_service_locator::is_engine_core_valid() {
            crate::core::engine_service_locator::get_scene_manager_mut().notify_mesh_loaded(mesh_name, loaded_mesh);
        }
    }

    pub fn get_mesh_data(&self, resource_name: &str) -> &RcRefCell<MeshData> {
        let was_loaded = self._mesh_data_map.get(resource_name).map(|entry| entry.is_loaded()).unwrap_or(true);
        let result = get_resource_entry_data(
            "mesh_data",
            &self._mesh_data_map,
            resource_name,
            DEFAULT_MESH_NAME,
            |mesh_name, meta_data| Self::load_mesh_data(mesh_name, meta_data),
        );
        if !was_loaded && crate::core::engine_service_locator::is_engine_core_valid() {
            self.notify_mesh_loaded(resource_name, result);
        }
        result
    }

    // TextureLoader
    pub fn convert_dynamic_image_to_rgba_raw(dynamic_image: &image::DynamicImage) -> (Vec<u8>, vk::Format) {
        match dynamic_image {
            image::DynamicImage::ImageRgb32F(_) | image::DynamicImage::ImageRgba32F(_) => {
                let raw_f32 = dynamic_image.to_rgba32f().into_raw();
                let mut raw_bytes = Vec::with_capacity(raw_f32.len() * std::mem::size_of::<f32>());
                for value in raw_f32 {
                    raw_bytes.extend_from_slice(&value.to_le_bytes());
                }
                (raw_bytes, vk::Format::R32G32B32A32_SFLOAT)
            }
            _ => (dynamic_image.to_rgba8().into_raw(), vk::Format::R8G8B8A8_UNORM),
        }
    }

    pub fn load_image_data(texture_file: &PathBuf) -> LoadImageInfoType {
        let loaded_contents = system::load(texture_file);
        let image_format = match image::ImageFormat::from_path(texture_file) {
            Ok(format) => format,
            Err(err) => {
                log::error!("load_image_data format error for {:?}: {:?}", texture_file, err);
                return (0, 0, 0, Vec::new(), vk::Format::UNDEFINED);
            }
        };
        let dynamic_image: image::DynamicImage = match image::load(loaded_contents, image_format) {
            Ok(img) => img,
            Err(err) => {
                log::error!("load_image_data error for {:?}: {:?}", texture_file, err);
                return (0, 0, 0, Vec::new(), vk::Format::UNDEFINED);
            }
        };
        let (image_width, image_height) = dynamic_image.dimensions();
        let image_layer = 1;
        let (image_data_raw, vk_format) = Self::convert_dynamic_image_to_rgba_raw(&dynamic_image);
        (image_width, image_height, image_layer, image_data_raw, vk_format)
    }

    pub fn load_image_data_list(texture_files: &Vec<PathBuf>) -> LoadImageInfoType {
        let mut image_width: u32 = 0;
        let mut image_height: u32 = 0;
        let mut image_format: vk::Format = vk::Format::UNDEFINED;
        let mut image_data_list: Vec<Vec<u8>> = Vec::new();
        for texture_file in texture_files.iter() {
            let (width, height, _layer, image_data, format): LoadImageInfoType =
                EngineResources::load_image_data(texture_file);
            image_width = width;
            image_height = height;
            image_format = format;
            image_data_list.push(image_data.clone());
        }
        let image_data_list = image_data_list.concat();
        (
            image_width,
            image_height,
            texture_files.len() as u32,
            image_data_list,
            image_format,
        )
    }

    pub fn register_texture_data(&mut self, texture_data_name: String, texture_data: RcRefCell<TextureData>) {
        let entry = ResourceEntry::new_pinned(texture_data_name.clone(), MetaData::default());
        entry.set_loaded_data(texture_data);
        self._texture_data_map.insert(texture_data_name, entry);
    }

    /// Quantizes normalized 3D R32_SFLOAT cloud/noise volumes to R8_UNORM at load time
    /// to cut 3D VRAM/L2 footprint by 4x and unlock full-rate hardware trilinear filtering on low-end GPUs.
    pub fn maybe_quantize_3d_noise_to_r8_unorm(
        texture_name: &str,
        image_view_type: vk::ImageViewType,
        image_format: vk::Format,
        image_data: Vec<u8>,
    ) -> (vk::Format, Vec<u8>) {
        let is_cloud_noise_volume = matches!(
            texture_name,
            "precomputed_atmosphere/cloud_3d" | "precomputed_atmosphere/noise_3d"
        );
        if is_cloud_noise_volume
            && image_view_type == vk::ImageViewType::TYPE_3D
            && image_format == vk::Format::R32_SFLOAT
            && image_data.len() % 4 == 0
        {
            let mut quantized = Vec::with_capacity(image_data.len() / 4);
            for chunk in image_data.chunks_exact(4) {
                let value = f32::from_le_bytes([chunk[0], chunk[1], chunk[2], chunk[3]]);
                let byte = (value.clamp(0.0, 1.0) * 255.0 + 0.5) as u8;
                quantized.push(byte);
            }
            return (vk::Format::R8_UNORM, quantized);
        }
        (image_format, image_data)
    }

    pub(super) fn load_binary_texture(
        renderer_context: &RendererContext,
        texture_name: &str,
        file_path: &Path,
    ) -> Option<TextureData> {
        let mut loaded_contents = system::load(file_path);
        let image_view_type = vk::ImageViewType::from_raw(loaded_contents.read_i32::<LittleEndian>().ok()?);
        let image_width = loaded_contents.read_i32::<LittleEndian>().ok()?;
        let image_height = loaded_contents.read_i32::<LittleEndian>().ok()?;
        let image_depth = loaded_contents.read_i32::<LittleEndian>().ok()?;
        let image_format = vk::Format::from_raw(loaded_contents.read_i32::<LittleEndian>().ok()?);
        let enable_mipmap = 0 != loaded_contents.read_i32::<LittleEndian>().ok()?;
        let min_filter = vk::Filter::from_raw(loaded_contents.read_i32::<LittleEndian>().ok()?);
        let mag_filter = vk::Filter::from_raw(loaded_contents.read_i32::<LittleEndian>().ok()?);
        let wrap = vk::SamplerAddressMode::from_raw(loaded_contents.read_i32::<LittleEndian>().ok()?);
        let data_bytes = loaded_contents.read_i32::<LittleEndian>().ok()?;
        let mut image_data = Vec::new();
        loaded_contents.read_to_end(&mut image_data).ok()?;
        if data_bytes as usize != image_data.len() {
            log::error!("Binary texture data length mismatch in {:?}", file_path);
            return None;
        }

        let (image_format, image_data) =
            Self::maybe_quantize_3d_noise_to_r8_unorm(texture_name, image_view_type, image_format, image_data);

        let texture_create_info = TextureCreateInfo {
            _texture_name: texture_name.to_string(),
            _texture_width: image_width as u32,
            _texture_height: image_height as u32,
            _texture_layers: image_depth as u32,
            _texture_format: image_format,
            _texture_min_filter: min_filter,
            _texture_mag_filter: mag_filter,
            _texture_wrap_mode: wrap,
            _texture_view_type: image_view_type,
            _texture_initial_data_list: image_data,
            _enable_mipmap: enable_mipmap,
            _enable_anisotropy: false,
            ..Default::default()
        };
        Some(renderer_context.create_texture(&texture_create_info))
    }

    pub(super) fn load_combined_texture(
        renderer_context: &RendererContext,
        texture_name: &str,
        file_path: &Path,
    ) -> Option<TextureData> {
        let loaded_contents = system::load(file_path);
        let contents: Value = serde_json::from_reader(loaded_contents).ok()?;
        let ext = file_path.extension().and_then(|e| e.to_str()).unwrap_or("");
        let mut texture_file_names: Vec<String> = Vec::new();
        let image_view_type = if EXT_TEXTURE_CUBE == ext {
            if let Value::Object(texture_cube_faces) = contents {
                for face in constants::CUBE_TEXTURE_FACES.iter() {
                    if let Some(Value::String(face_texture_name)) = texture_cube_faces.get(*face) {
                        texture_file_names.push(face_texture_name.clone());
                    }
                }
            }
            vk::ImageViewType::CUBE
        } else if EXT_TEXTURE_2D_ARRAY == ext || EXT_TEXTURE_3D == ext {
            if let Value::Array(texture_file_list) = contents {
                for texture_file in texture_file_list {
                    if let Value::String(texture_file) = texture_file {
                        texture_file_names.push(texture_file);
                    }
                }
            }

            if EXT_TEXTURE_2D_ARRAY == ext {
                vk::ImageViewType::TYPE_2D_ARRAY
            } else if EXT_TEXTURE_3D == ext {
                vk::ImageViewType::TYPE_3D
            } else {
                return None;
            }
        } else {
            return None;
        };

        let directory = file_path.parent()?;
        let mut texture_files: Vec<PathBuf> = Vec::new();
        for texture_file_name in texture_file_names {
            let mut texture_file = PathBuf::from(directory);
            texture_file.push(PathBuf::from(texture_file_name).file_name()?);
            texture_files.push(texture_file);
        }

        let (image_width, image_height, image_layers, image_data, image_format) =
            EngineResources::load_image_data_list(&texture_files);
        if vk::Format::UNDEFINED == image_format {
            return None;
        }

        let texture_create_info = TextureCreateInfo {
            _texture_name: texture_name.to_string(),
            _texture_width: image_width,
            _texture_height: image_height,
            _texture_layers: image_layers,
            _texture_format: image_format,
            _texture_view_type: image_view_type,
            _texture_initial_data_list: image_data,
            _enable_mipmap: true,
            _enable_anisotropy: false,
            ..Default::default()
        };
        Some(renderer_context.create_texture(&texture_create_info))
    }

    pub(super) fn load_simple_image_texture(
        renderer_context: &RendererContext,
        texture_name: &str,
        file_path: &Path,
    ) -> Option<TextureData> {
        let (image_width, image_height, image_layers, image_data, image_format) =
            EngineResources::load_image_data(&PathBuf::from(file_path));
        if vk::Format::UNDEFINED == image_format {
            return None;
        }

        let texture_create_info = TextureCreateInfo {
            _texture_name: texture_name.to_string(),
            _texture_width: image_width,
            _texture_height: image_height,
            _texture_layers: image_layers,
            _texture_format: image_format,
            _texture_view_type: vk::ImageViewType::TYPE_2D,
            _texture_initial_data_list: image_data,
            _enable_mipmap: true,
            _enable_anisotropy: false,
            ..Default::default()
        };
        Some(renderer_context.create_texture(&texture_create_info))
    }

    pub(super) fn load_dds_texture(
        renderer_context: &RendererContext,
        texture_name: &str,
        file_path: &Path,
    ) -> Option<TextureData> {
        let dds = match texture_cooker::load_dds_texture(file_path) {
            Ok(dds) => dds,
            Err(err) => {
                log::error!("load_dds_texture error ({:?}): {}", file_path, err);
                return None;
            }
        };

        let texture_create_info = TextureCreateInfo {
            _texture_name: texture_name.to_string(),
            _texture_width: dds._width,
            _texture_height: dds._height,
            _texture_layers: dds._layers,
            _texture_format: dds._format,
            _texture_view_type: dds._view_type,
            _texture_initial_data_list: dds._data,
            _enable_mipmap: dds._mip_levels > 1,
            _prebaked_mip_levels: dds._mip_levels,
            _enable_anisotropy: false,
            ..Default::default()
        };
        Some(renderer_context.create_texture(&texture_create_info))
    }

    pub fn load_texture_data(texture_name: &str, meta_data: &MetaData) -> Option<TextureData> {
        let renderer_context = get_renderer_context();

        let file_path = if meta_data._source_file_path.is_file() {
            &meta_data._source_file_path
        } else if meta_data._resource_file_path.is_file() {
            &meta_data._resource_file_path
        } else {
            log::error!("Texture file not found: {:?}", meta_data);
            return None;
        };

        let ext = file_path.extension().and_then(|e| e.to_str()).unwrap_or("");
        if ext == EXT_TEXTURE_CUBE || ext == EXT_TEXTURE_2D_ARRAY || ext == EXT_TEXTURE_3D {
            Self::load_combined_texture(renderer_context, texture_name, file_path)
        } else if ext.eq_ignore_ascii_case(EXT_TEXTURE_DDS) {
            Self::load_dds_texture(renderer_context, texture_name, file_path)
        } else if EXT_TEXTURE.contains(&ext) {
            Self::load_binary_texture(renderer_context, texture_name, file_path)
        } else {
            Self::load_simple_image_texture(renderer_context, texture_name, file_path)
        }
    }

    pub fn load_texture_data_list(&mut self, renderer_context: &RendererContext) {
        log::info!("    load_texture_data_list");
        self.load_texture_catalog_internal(renderer_context, None);
    }

    pub(super) fn load_texture_catalog_internal(
        &mut self,
        renderer_context: &RendererContext,
        minimal_preload_textures: Option<&[String]>,
    ) {
        if !self._texture_data_map.contains_key(DEFAULT_TEXTURE_NAME) {
            let default_texture_data_list: Vec<TextureData> = texture_generator::generate_textures(renderer_context);
            for texture_data in default_texture_data_list {
                if !self._texture_data_map.contains_key(&texture_data._texture_data_name) {
                    self.register_texture_data(texture_data._texture_data_name.clone(), newRcRefCell(texture_data));
                }
            }
        }

        let allowed_game_textures: Option<HashSet<&str>> =
            minimal_preload_textures.map(|names| names.iter().map(|s| s.as_str()).collect());

        let texture_directory = PathBuf::from(TEXTURE_DIRECTORY);
        let texture_source_directory = PathBuf::from(TEXTURE_SOURCE_DIRECTORY);
        let mut combined_textures_name_map: HashMap<PathBuf, String> = HashMap::new();

        // generate necessary texture data_list
        if constants::is_development() && minimal_preload_textures.is_some() {
            let mut engine_texture_source_path = PathBuf::from(ENGINE_RESOURCE_SOURCE_PATH);
            engine_texture_source_path.push(TEXTURE_SOURCE_DIRECTORY);
            texture_generator::generate_images(&engine_texture_source_path);
        } else if constants::is_development() && self._is_deferred_resources_loaded {
            let mut engine_texture_source_path = PathBuf::from(ENGINE_RESOURCE_SOURCE_PATH);
            engine_texture_source_path.push(TEXTURE_SOURCE_DIRECTORY);
            texture_generator::generate_images(&engine_texture_source_path);
        }

        // combined texture list (.cube, .2darray, .3d)
        let combined_texture_files = self.collect_resources(
            texture_source_directory.as_path(),
            &[EXT_TEXTURE_2D_ARRAY, EXT_TEXTURE_3D, EXT_TEXTURE_CUBE],
        );
        for texture_src_file in combined_texture_files.iter() {
            let is_engine_tex = self.is_engine_resource_file(texture_src_file);
            let texture_data_name = get_resource_name_from_file_path(&texture_source_directory, texture_src_file);
            if let Some(ref allowed) = allowed_game_textures {
                if !is_engine_tex
                    && texture_data_name != DEFAULT_TEXTURE_NAME
                    && !allowed.contains(texture_data_name.as_str())
                {
                    continue;
                }
            }
            let directory = match texture_src_file.parent() {
                Some(parent) => parent,
                None => continue,
            };
            let loaded_contents = system::load(texture_src_file);
            if let Ok(contents) = serde_json::from_reader::<_, Value>(loaded_contents) {
                let ext = texture_src_file.extension().and_then(|e| e.to_str()).unwrap_or("");
                let mut texture_file_names: Vec<String> = Vec::new();
                if EXT_TEXTURE_CUBE == ext {
                    if let Value::Object(texture_cube_faces) = &contents {
                        for face in constants::CUBE_TEXTURE_FACES.iter() {
                            if let Some(Value::String(face_texture_name)) = texture_cube_faces.get(*face) {
                                texture_file_names.push(face_texture_name.clone());
                            }
                        }
                    }
                } else if EXT_TEXTURE_2D_ARRAY == ext || EXT_TEXTURE_3D == ext {
                    if let Value::Array(texture_file_list) = &contents {
                        for texture_file in texture_file_list {
                            if let Value::String(texture_file) = texture_file {
                                texture_file_names.push(texture_file.clone());
                            }
                        }
                    }
                }

                for texture_file_name in texture_file_names {
                    let mut texture_file: PathBuf = PathBuf::from(directory);
                    if let Some(file_name) = PathBuf::from(texture_file_name).file_name() {
                        texture_file.push(file_name);
                        combined_textures_name_map.insert(texture_file, texture_data_name.clone());
                    }
                }
            }

            if !self._texture_data_map.contains_key(&texture_data_name) {
                let meta_data = MetaData::new(texture_src_file, texture_src_file);
                let entry = ResourceEntry::new_pinned(texture_data_name.clone(), meta_data);
                self._texture_data_map.insert(texture_data_name, entry);
            }
        }

        // Cook changed source images (.png/.jpg/...) -> .dds with mipmaps in DEVELOPMENT / DEPLOY mode
        if constants::is_development() {
            let excluded_sources: HashSet<PathBuf> = combined_textures_name_map.keys().cloned().collect();
            let engine_src_dir = PathBuf::from(ENGINE_RESOURCE_PATH).join(TEXTURE_SOURCE_DIRECTORY);
            let engine_out_dir = PathBuf::from(ENGINE_RESOURCE_PATH).join(TEXTURE_DIRECTORY);
            let game_src_dir = PathBuf::from(APPLICATION_RESOURCE_PATH).join(TEXTURE_SOURCE_DIRECTORY);
            let game_out_dir = PathBuf::from(APPLICATION_RESOURCE_PATH).join(TEXTURE_DIRECTORY);

            let mut changed = false;
            if minimal_preload_textures.is_some() || self._is_deferred_resources_loaded {
                let engine_summary = texture_cooker::cook_textures_in_directory(
                    &engine_src_dir,
                    &engine_out_dir,
                    &EXT_IMAGE_SOURCE,
                    &excluded_sources,
                );
                changed |= engine_summary.has_changes();
            }
            if minimal_preload_textures.is_none() {
                let game_summary = texture_cooker::cook_textures_in_directory(
                    &game_src_dir,
                    &game_out_dir,
                    &EXT_IMAGE_SOURCE,
                    &excluded_sources,
                );
                changed |= game_summary.has_changes();
            }
            if changed {
                self.update_resource_list_file();
            }
        }

        // read binary texture data (.texture)
        let texture_files = self.collect_resources(texture_directory.as_path(), &EXT_TEXTURE);
        for texture_file in texture_files.iter() {
            let is_engine_tex = self.is_engine_resource_file(texture_file);
            let texture_data_name = get_resource_name_from_file_path(&texture_directory, texture_file);
            if let Some(ref allowed) = allowed_game_textures {
                if !is_engine_tex
                    && texture_data_name != DEFAULT_TEXTURE_NAME
                    && !allowed.contains(texture_data_name.as_str())
                {
                    continue;
                }
            }
            if self._texture_data_map.contains_key(&texture_data_name) {
                continue;
            }
            let meta_data = MetaData::new(texture_file, texture_file);
            let entry = ResourceEntry::new_pinned(texture_data_name.clone(), meta_data);
            self._texture_data_map.insert(texture_data_name, entry);
        }

        // read pre-cooked DDS texture data (.dds)
        let dds_texture_files = self.collect_resources(texture_directory.as_path(), &[EXT_TEXTURE_DDS]);
        for dds_file in dds_texture_files.iter() {
            let is_engine_tex = self.is_engine_resource_file(dds_file);
            let texture_data_name = get_resource_name_from_file_path(&texture_directory, dds_file);
            if let Some(ref allowed) = allowed_game_textures {
                if !is_engine_tex
                    && texture_data_name != DEFAULT_TEXTURE_NAME
                    && !allowed.contains(texture_data_name.as_str())
                {
                    continue;
                }
            }
            if self._texture_data_map.contains_key(&texture_data_name) {
                continue;
            }
            let meta_data = MetaData::new(dds_file, dds_file);
            let entry = if Self::should_auto_pin_texture(&texture_data_name) {
                ResourceEntry::new_pinned(texture_data_name.clone(), meta_data)
            } else {
                ResourceEntry::new(texture_data_name.clone(), meta_data)
            };
            self._texture_data_map.insert(texture_data_name, entry);
        }

        // load texture from external files (.png, .jpg, etc.)
        let texture_src_files = self.collect_resources(texture_source_directory.as_path(), &EXT_IMAGE_SOURCE);
        for texture_src_file in texture_src_files.iter() {
            if combined_textures_name_map.contains_key(texture_src_file) {
                continue;
            }
            let is_engine_tex = self.is_engine_resource_file(texture_src_file);
            let texture_data_name = get_resource_name_from_file_path(&texture_source_directory, texture_src_file);
            if let Some(ref allowed) = allowed_game_textures {
                if !is_engine_tex
                    && texture_data_name != DEFAULT_TEXTURE_NAME
                    && !allowed.contains(texture_data_name.as_str())
                {
                    continue;
                }
            }
            if self._texture_data_map.contains_key(&texture_data_name) {
                continue;
            }
            let meta_data = MetaData::new(texture_src_file, texture_src_file);
            let entry = if Self::should_auto_pin_texture(&texture_data_name) {
                ResourceEntry::new_pinned(texture_data_name.clone(), meta_data)
            } else {
                ResourceEntry::new(texture_data_name.clone(), meta_data)
            };
            self._texture_data_map.insert(texture_data_name, entry);
        }

        // Preload & Pin default texture
        let _ = self.get_texture_data(DEFAULT_TEXTURE_NAME);
        self.pin_texture_data(DEFAULT_TEXTURE_NAME);

        // Preload & Pin requested minimal startup textures synchronously so intro/start-menu UI renders without pop-in
        if let Some(preload_names) = minimal_preload_textures {
            for tex_name in preload_names {
                if self._texture_data_map.contains_key(tex_name) {
                    let _ = self.get_texture_data(tex_name);
                    self.pin_texture_data(tex_name);
                }
            }
        }
    }

    pub fn unload_texture_data_list(&mut self, renderer_context: &RendererContext) {
        for entry in self._texture_data_map.values() {
            entry.unload_with(|texture_data| {
                renderer_context.destroy_texture(&(*texture_data).borrow());
            });
        }
        self._texture_data_map.clear();
    }

    pub fn has_texture_data(&self, resource_name: &str) -> bool {
        self._texture_data_map.contains_key(resource_name)
    }

    pub fn get_loaded_texture_data(&self, resource_name: &str) -> Option<RcRefCell<TextureData>> {
        self._texture_data_map.get(resource_name).and_then(|entry| entry.get_loaded_data())
    }

    pub fn get_texture_data(&self, resource_name: &str) -> &RcRefCell<TextureData> {
        let was_loaded = self._texture_data_map.get(resource_name).map(|entry| entry.is_loaded()).unwrap_or(true);
        let result = get_resource_entry_data(
            "texture_data",
            &self._texture_data_map,
            resource_name,
            DEFAULT_TEXTURE_NAME,
            |texture_name, meta_data| Self::load_texture_data(texture_name, meta_data),
        );
        if !was_loaded && crate::core::engine_service_locator::is_engine_core_valid() {
            self.notify_texture_loaded(get_renderer_context().get_device(), resource_name, &result.borrow());
        }
        result
    }

    pub fn notify_texture_loaded(&self, device: &ash::Device, texture_name: &str, texture_data: &TextureData) {
        for (name, mat_inst_cell) in self._material_instance_data_map.iter() {
            if let Ok(mut mat_inst) = mat_inst_cell.try_borrow_mut() {
                mat_inst.update_texture_descriptor_sets(device, texture_name, texture_data);
            } else {
                log::warn!(
                    "notify_texture_loaded: Failed to borrow_mut MaterialInstance '{}' for texture '{}'",
                    name,
                    texture_name
                );
            }
        }
    }

    pub(super) fn get_fallback_texture_name_for(&self, texture_name: &str) -> &'static str {
        if let Some(entry) = self._texture_data_map.get(texture_name) {
            let ext = entry._meta_data._source_file_path.extension().and_then(|e| e.to_str()).unwrap_or("");
            if ext == EXT_TEXTURE_2D_ARRAY {
                return texture_generator::DEFAULT_2D_ARRAY_TEXTURE;
            } else if ext == EXT_TEXTURE_3D {
                return texture_generator::DEFAULT_3D_TEXTURE;
            } else if ext == EXT_TEXTURE_CUBE {
                return texture_generator::DEFAULT_CUBE_TEXTURE;
            }
        }
        DEFAULT_TEXTURE_NAME
    }

    pub(super) fn get_loaded_or_fallback_texture_data(
        &self,
        texture_name: &str,
        force_sync_load: bool,
    ) -> &RcRefCell<TextureData> {
        if force_sync_load {
            return self.get_texture_data(texture_name);
        }
        if let Some(entry) = self._texture_data_map.get(texture_name) {
            if entry.is_loaded() {
                return self.get_texture_data(texture_name);
            }
        }
        let fallback_name = self.get_fallback_texture_name_for(texture_name);
        self.get_texture_data(fallback_name)
    }
}
