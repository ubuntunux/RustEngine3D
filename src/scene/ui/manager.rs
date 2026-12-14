use super::*;

impl<'a> UIManager<'a> {
    pub fn create_ui_manager() -> Box<UIManager<'a>> {
        log::info!("create_ui_manager");
        let mut ui_manager = UIManager {
            _root: UIManager::create_widget("root", UIWidgetTypes::Default),
            _window_size: Vector2::zeros(),
            _reference_window_size: Vector2::new(1920.0, 1080.0),
            _dpi_scale: 1.0,
            _ui_scale: get_global_ui_scale(),
            _font_scale: get_global_font_scale(),
            _quad_mesh: GeometryData::default(),
            _font_data: system::newRcRefCell(FontData::default()),
            _ui_render_data_list: Vec::new(),
            _render_ui_count: 0,
            _render_ui_group: Vec::new(),
            _default_render_ui_material: None,
            _ui_world_axis: None,
        };
        ui_manager._ui_render_data_list.resize(constants::MAX_UI_INSTANCE_COUNT, UIRenderData::default());
        let ui_component = ptr_as_mut(ui_manager._root.as_ref()).get_ui_component_mut();
        ui_component.set_layout_type(UILayoutType::FloatLayout);
        ui_component.set_size_hint_x(Some(1.0));
        ui_component.set_size_hint_y(Some(1.0));
        ui_component.set_renderable(false);
        Box::new(ui_manager)
    }

    pub fn initialize_ui_manager(&mut self) {
        let engine_resources = get_engine_resources();
        let renderer_context = get_renderer_context();
        self._font_data = engine_resources.get_default_font_data().clone();
        self._quad_mesh = self.create_ui_vertex_data(
            renderer_context.get_device(),
            renderer_context.get_debug_utils(),
            renderer_context.get_command_pool(),
            renderer_context.get_graphics_queue(),
            renderer_context.get_device_memory_properties(),
        );
        self.create_ui_graphics_data();

        // create widgets
        let root_widget_mut = ptr_as_mut(self.get_root_ptr());
        self._ui_world_axis = Some(UIWorldAxis::create_ui_world_axis(root_widget_mut));
    }

    pub fn get_root_ptr(&self) -> *const WidgetDefault<'a> {
        self._root.as_ref()
    }

    pub fn get_dpi_scale(&self) -> f32 {
        self._dpi_scale
    }

    pub fn get_dpi_scale_static() -> f32 {
        get_global_dpi_scale()
    }

    pub fn get_ui_scale(&self) -> f32 {
        self._ui_scale
    }

    pub fn get_ui_scale_static() -> f32 {
        get_global_ui_scale()
    }

    pub fn update_window_size(&mut self, window_size: &Vector2<i32>) {
        if window_size.x <= 0 || window_size.y <= 0 {
            return;
        }
        if *window_size != self._window_size {
            log::info!("changed window size: {:?} -> {:?}", self._window_size, window_size);
            self._window_size = *window_size;
            if 0.0 < self._reference_window_size.x && 0.0 < self._reference_window_size.y {
                let scale_x = self._window_size.x as f32 / self._reference_window_size.x;
                let scale_y = self._window_size.y as f32 / self._reference_window_size.y;
                self._dpi_scale = (scale_x.min(scale_y) * self._ui_scale).max(MIN_UI_DPI_SCALE);
                set_global_dpi_scale(self._dpi_scale);
            }
            let root_ui_component = ptr_as_mut(self._root.as_ref()).get_ui_component_mut();
            root_ui_component.recursive_mark_text_changed();
            root_ui_component.set_changed_layout(true);
        }
    }

    pub fn set_reference_window_size(&mut self, width: f32, height: f32) {
        self._reference_window_size.x = width;
        self._reference_window_size.y = height;
        if 0.0 < self._window_size.x as f32 && 0.0 < self._window_size.y as f32 && 0.0 < width && 0.0 < height {
            let scale_x = self._window_size.x as f32 / width;
            let scale_y = self._window_size.y as f32 / height;
            self._dpi_scale = (scale_x.min(scale_y) * self._ui_scale).max(MIN_UI_DPI_SCALE);
            set_global_dpi_scale(self._dpi_scale);
            let root_ui_component = ptr_as_mut(self._root.as_ref()).get_ui_component_mut();
            root_ui_component.recursive_mark_text_changed();
            root_ui_component.set_changed_layout(true);
        }
    }

    pub fn set_visible_world_axis(&mut self, visible: bool) {
        self._ui_world_axis.as_mut().unwrap().set_visible(visible);
    }

    pub fn create_ui_graphics_data(&mut self) {
        let engine_resources = get_engine_resources();
        self._default_render_ui_material = Some(engine_resources.get_material_instance_data("ui/render_ui").clone());
        let current_font_name = self._font_data.borrow()._font_data_name.clone();
        if !current_font_name.is_empty() && engine_resources.has_font_data(&current_font_name) {
            self.set_font_data(&current_font_name);
        }
    }

    pub fn destroy_ui_graphics_data(&mut self) {
        self._default_render_ui_material = None;
    }

    pub fn set_font_data(&mut self, font_data_name: &str) {
        let engine_resources = get_engine_resources_mut();
        if !engine_resources.has_font_data(font_data_name) {
            log::warn!("Font data not found: {}", font_data_name);
            return;
        }

        let renderer_context = get_renderer_context();
        renderer_context.device_wait_idle();

        let font_data = engine_resources.get_font_data(font_data_name).clone();
        self._font_data = font_data;

        let font_texture_name = format!("fonts/{}", font_data_name);
        engine_resources.pin_texture_data(&font_texture_name);

        if engine_resources.has_texture_data(&font_texture_name) {
            let texture_data = engine_resources.get_texture_data(&font_texture_name).borrow();
            let device = renderer_context.get_device();
            for material_instance in engine_resources._material_instance_data_map.values() {
                let mut mat_mut = material_instance.borrow_mut();
                if mat_mut
                    ._material_parameters
                    .contains_key(crate::resource::resource::TEXTURE_FONT_MATERIAL_PARAMETER_NAME)
                {
                    mat_mut.set_material_parameter(
                        crate::resource::resource::TEXTURE_FONT_MATERIAL_PARAMETER_NAME,
                        serde_json::Value::String(font_texture_name.clone()),
                    );
                    mat_mut.update_texture_descriptor_sets(device, &font_texture_name, &texture_data);
                }
            }

            if let Some(material_instance) = self._default_render_ui_material.as_ref() {
                let mut mat_mut = material_instance.borrow_mut();
                mat_mut.set_material_parameter(
                    crate::resource::resource::TEXTURE_FONT_MATERIAL_PARAMETER_NAME,
                    serde_json::Value::String(font_texture_name.clone()),
                );
                mat_mut.update_texture_descriptor_sets(device, &font_texture_name, &texture_data);
            }
        }

        if let Some(atlas) = &self._font_data.borrow()._dynamic_atlas {
            atlas.borrow_mut().mark_all_dirty();
        }
        self._font_data.borrow().sync_dynamic_font_atlas(renderer_context);

        let root_ui_component = ptr_as_mut(self._root.as_ref()).get_ui_component_mut();
        root_ui_component.recursive_mark_text_changed();
        root_ui_component.set_changed_layout(true);
        root_ui_component.set_changed_deep_child_layout(true);
    }

    #[allow(dropping_references)]
    pub fn destroy_ui_manager(&mut self, device: &Device) {
        log::info!("destroy_ui_manager");
        ptr_as_mut(self._root.as_ref()).clear_widgets();
        geometry_buffer::destroy_geometry_data(device, &self._quad_mesh);
    }

    pub fn create_ui_vertex_data(
        &mut self,
        device: &Device,
        debug_utils_device: &ext::debug_utils::Device,
        command_pool: vk::CommandPool,
        command_queue: vk::Queue,
        device_memory_properties: &vk::PhysicalDeviceMemoryProperties,
    ) -> GeometryData {
        log::debug!("create_ui_vertex_data");

        let positions: Vec<Vector3<f32>> = vec![
            Vector3::new(0.0, 0.0, 0.0),
            Vector3::new(1.0, 0.0, 0.0),
            Vector3::new(1.0, 1.0, 0.0),
            Vector3::new(0.0, 1.0, 0.0),
        ];

        let vertex_data_list = positions
            .iter()
            .map(|position| UIVertexData {
                _position: (*position).clone() as Vector3<f32>,
            })
            .collect();

        let indices: Vec<u32> = vec![0, 3, 2, 2, 1, 0];

        let quad_mesh_vertex_buffer = buffer::create_buffer_data_with_uploads(
            device,
            command_pool,
            command_queue,
            device_memory_properties,
            debug_utils_device,
            "ui_vertex_buffer",
            vk::BufferUsageFlags::VERTEX_BUFFER,
            &vertex_data_list,
        );

        let quad_mesh_index_buffer = buffer::create_buffer_data_with_uploads(
            device,
            command_pool,
            command_queue,
            device_memory_properties,
            debug_utils_device,
            "ui_index_buffer",
            vk::BufferUsageFlags::INDEX_BUFFER,
            &indices,
        );

        GeometryData {
            _geometry_name: String::from("quad_mesh"),
            _vertex_buffer_data: quad_mesh_vertex_buffer,
            _index_buffer_data: quad_mesh_index_buffer,
            _vertex_index_count: indices.len() as u32,
            _geometry_bounding_box: BoundingBox::calc_bounding_box(&positions),
        }
    }

    pub fn create_widget(widget_name: &str, widget_type: UIWidgetTypes) -> Rc<WidgetDefault<'a>> {
        match widget_type {
            UIWidgetTypes::Default => WidgetDefault::create_widget(widget_name),
        }
    }

    pub fn render_ui(
        &mut self,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        renderer_context: &RendererContext,
    ) {
        self._font_data.borrow().sync_dynamic_font_atlas_cmd(command_buffer, renderer_context);
        let engine_resources = get_engine_resources();
        if 0 < self._render_ui_count {
            let framebuffer_data = engine_resources.get_framebuffer_data("render_ui").borrow();
            let mut push_constant_data = PushConstant_RenderUI {
                _inv_canvas_size: Vector2::new(
                    1.0 / framebuffer_data._framebuffer_info._framebuffer_width as f32,
                    1.0 / framebuffer_data._framebuffer_info._framebuffer_height as f32,
                ),
                _uv_size: Vector2::new(1.0, 1.0),
                _uv_offset: Vector2::new(0.0, 0.0),
                _instance_id_offset: 0,
                _color: get_color32(255, 255, 255, 255),
            };

            // upload storage buffer
            let upload_data = &self._ui_render_data_list[0..self._render_ui_count as usize];
            let shader_buffer_data = renderer_context.get_shader_buffer_data_from_str("UIRenderDataBuffer");
            renderer_context.upload_shader_buffer_data_list(
                command_buffer,
                swapchain_index,
                shader_buffer_data,
                upload_data,
            );

            // render ui
            let mut prev_material_instance_data: *const MaterialInstanceData = std::ptr::null();
            let mut prev_pipeline_data: *const PipelineData = std::ptr::null();
            let mut prev_pipeline_binding_data: *const PipelineBindingData = std::ptr::null();
            for render_group_data in self._render_ui_group.iter() {
                unsafe {
                    let render_count =
                        render_group_data._accumulated_render_count - push_constant_data._instance_id_offset;
                    let material_instance_data = if render_group_data._material_instance.is_null() {
                        self._default_render_ui_material.as_ref().unwrap().as_ptr()
                    } else {
                        render_group_data._material_instance
                    };

                    if prev_material_instance_data != material_instance_data {
                        let pipeline_binding_data: &PipelineBindingData =
                            (*material_instance_data).get_default_pipeline_binding_data();
                        let render_pass_data = pipeline_binding_data.get_render_pass_data().borrow();
                        let pipeline_data = pipeline_binding_data.get_pipeline_data();
                        let pipeline_data_ptr: *const PipelineData = pipeline_data.as_ptr();
                        let pipeline_data: &PipelineData = &pipeline_data.borrow();

                        if prev_pipeline_data != pipeline_data_ptr {
                            if false == prev_pipeline_data.is_null() {
                                renderer_context.end_render_pass(command_buffer);
                            }
                            renderer_context.begin_render_pass_pipeline(
                                command_buffer,
                                swapchain_index,
                                &render_pass_data,
                                pipeline_data,
                                None,
                            );
                            prev_pipeline_data = pipeline_data_ptr;
                        }

                        if prev_pipeline_binding_data != pipeline_binding_data {
                            prev_pipeline_binding_data = pipeline_binding_data;
                            let render_ui_descriptor_sets = Some(&pipeline_binding_data._descriptor_sets);
                            renderer_context.bind_descriptor_sets(
                                command_buffer,
                                swapchain_index,
                                &(*pipeline_binding_data),
                                render_ui_descriptor_sets,
                            );
                        }

                        let push_constant =
                            &pipeline_binding_data._push_constant_data_list.first().unwrap()._push_constant;
                        if let PushConstantParameter::Float2(uv_size) =
                            push_constant.get_push_constant_parameter("_uv_size")
                        {
                            push_constant_data._uv_size = uv_size;
                        }
                        if let PushConstantParameter::Float2(uv_offset) =
                            push_constant.get_push_constant_parameter("_uv_offset")
                        {
                            push_constant_data._uv_offset = uv_offset;
                        }
                        prev_material_instance_data = material_instance_data;
                    }

                    renderer_context.upload_push_constant_data(
                        command_buffer,
                        &(*prev_pipeline_data),
                        &push_constant_data,
                    );
                    renderer_context.draw_elements_instanced(command_buffer, &self._quad_mesh, &[], render_count);
                    push_constant_data._instance_id_offset = render_group_data._accumulated_render_count;
                }
            }
            renderer_context.end_render_pass(command_buffer);
        }
    }

    pub fn update_ui_manager(
        &mut self,
        delta_time: f64,
        engine_core: &EngineCore<'a>,
        window_size: &Vector2<i32>,
        _time_data: &TimeData,
        _keyboard_input_data: &KeyboardInputData,
        mouse_move_data: &MouseMoveData,
        mouse_input_data: &MouseInputData,
    ) {
        // update world axis
        let main_camera = engine_core._scene_manager.get_main_camera();
        self._ui_world_axis.as_mut().unwrap().update_world_axis(main_camera);

        // update ui components
        self.update_window_size(window_size);
        let root_ui_component = ptr_as_mut(self._root.as_ref()).get_ui_component_mut();
        let current_font_scale = get_global_font_scale();
        let current_ui_scale = get_global_ui_scale();
        let font_scale_changed = (current_font_scale - self._font_scale).abs() > f32::EPSILON;
        let ui_scale_changed = (current_ui_scale - self._ui_scale).abs() > f32::EPSILON;

        if font_scale_changed || ui_scale_changed {
            if font_scale_changed {
                self._font_scale = current_font_scale;
            }
            if ui_scale_changed {
                self._ui_scale = current_ui_scale;
                if 0.0 < self._reference_window_size.x
                    && 0.0 < self._reference_window_size.y
                    && 0 < self._window_size.x
                    && 0 < self._window_size.y
                {
                    let scale_x = self._window_size.x as f32 / self._reference_window_size.x;
                    let scale_y = self._window_size.y as f32 / self._reference_window_size.y;
                    self._dpi_scale = (scale_x.min(scale_y) * self._ui_scale).max(MIN_UI_DPI_SCALE);
                    set_global_dpi_scale(self._dpi_scale);
                }
            }
            root_ui_component.recursive_mark_text_changed();
            root_ui_component.set_changed_layout(true);
        }

        let mouse_pos: Vector2<f32> =
            Vector2::new(mouse_move_data._mouse_pos.x as f32, mouse_move_data._mouse_pos.y as f32);
        let mouse_pos_delta: Vector2<f32> = Vector2::new(
            mouse_move_data._mouse_pos_delta.x as f32,
            mouse_move_data._mouse_pos_delta.y as f32,
        );
        let mouse_moved: bool = 0 != mouse_move_data._mouse_pos_delta.x || 0 != mouse_move_data._mouse_pos_delta.y;
        let mut layout_counts = UILayoutUpdateCounts::default();

        // gather changed layout flags
        root_ui_component.recursive_update_ui_component(&mut layout_counts);

        // update ui layout
        let contents_area = Vector4::new(0.0, 0.0, window_size.x as f32, window_size.y as f32);
        let contents_area_size = Vector2::new(window_size.x as f32, window_size.y as f32);
        let required_contents_size = Vector2::<f32>::zeros();
        let mut child_ui_pos = Vector2::<f32>::zeros();
        let inherit_changed_layout: bool = false;
        let update_depth: u32 = 0;
        let border: f32 = 0.0;
        let round: f32 = 0.0;

        if root_ui_component.get_enable()
            && (root_ui_component.get_changed_layout() || root_ui_component.get_changed_deep_child_layout())
        {
            root_ui_component.recursive_update_layout_size(
                inherit_changed_layout,
                &contents_area_size,
                &self._font_data.borrow(),
                self._dpi_scale,
                &mut layout_counts,
            );

            root_ui_component.update_layout_area(
                UILayoutType::FloatLayout,
                Orientation::HORIZONTAL,
                DEFAULT_HORIZONTAL_ALIGN,
                DEFAULT_VERTICAL_ALIGN,
                &contents_area,
                &contents_area_size,
                &required_contents_size,
                &Vector2::<f32>::zeros(),
                &Vector2::<f32>::zeros(),
                &contents_area,
                border,
                round,
                &mut child_ui_pos,
                update_depth,
                self._dpi_scale,
                &mut layout_counts,
            );

            root_ui_component.recursive_update_layout(
                inherit_changed_layout,
                update_depth,
                &self._font_data.borrow(),
                self._dpi_scale,
                &mut layout_counts,
            );
        }

        // log::info!(
        //     "Total prepare_layout_state: {}, Total compute_required_sizes: {}, Total component_bounds: {}, Total arrange_layout_tree: {}",
        //     layout_counts.total_prepare_layout_state,
        //     layout_counts.total_compute_required_sizes,
        //     layout_counts.total_component_bounds,
        //     layout_counts.total_arrange_layout_tree
        // );

        let mut touch_event: bool = false;
        let mut wheel_scroll_consumed: bool = false;
        let mut gamepad_scroll_consumed: bool = false;
        root_ui_component.recursive_touch_event(
            delta_time as f32,
            self._dpi_scale,
            &mouse_pos,
            &mouse_pos_delta,
            mouse_moved,
            mouse_move_data,
            mouse_input_data,
            &engine_core._joystick_input_data,
            &mut touch_event,
            &mut wheel_scroll_consumed,
            &mut gamepad_scroll_consumed,
        );

        // collect_ui_render_data
        let font_data = self._font_data.borrow();
        let atlas_gen_before = font_data.get_atlas_generation();
        let need_to_collect_render_data: bool = false;
        let opacity: f32 = 1.0;
        let mut render_ui_count: u32 = 0;
        let mut render_ui_group: Vec<UIRenderGroupData> = Vec::new();
        let mut prev_render_group_data = UIRenderGroupData {
            _accumulated_render_count: 0,
            _material_instance: std::ptr::null(),
        };

        let restrict_renderable_area: bool = false;
        root_ui_component.collect_ui_render_data(
            &font_data,
            &mut render_ui_count,
            &mut render_ui_group,
            &mut prev_render_group_data,
            &mut self._ui_render_data_list,
            need_to_collect_render_data,
            opacity,
            self._dpi_scale,
            restrict_renderable_area,
        );

        // If the dynamic font atlas overflowed and reset mid-collection, re-collect once so all UVs are fresh
        if font_data.get_atlas_generation() != atlas_gen_before {
            render_ui_count = 0;
            render_ui_group.clear();
            prev_render_group_data = UIRenderGroupData {
                _accumulated_render_count: 0,
                _material_instance: std::ptr::null(),
            };
            root_ui_component.collect_ui_render_data(
                &font_data,
                &mut render_ui_count,
                &mut render_ui_group,
                &mut prev_render_group_data,
                &mut self._ui_render_data_list,
                true,
                opacity,
                self._dpi_scale,
                restrict_renderable_area,
            );
        }

        // last render count
        if 0 < render_ui_count {
            UIRenderGroupData::add_ui_render_group_data(
                &mut render_ui_group,
                render_ui_count,
                &mut prev_render_group_data,
                std::ptr::null(),
            );
        }
        self._render_ui_count = render_ui_count;
        self._render_ui_group = render_ui_group;
    }
}

impl<'a> UIWorldAxis<'a> {
    pub fn create_ui_world_axis(root_widget: &mut WidgetDefault<'a>) -> UIWorldAxis<'a> {
        let widget_axis_x = UIManager::create_widget("ui_axis_x", UIWidgetTypes::Default);
        let ui_component_axis_x = ptr_as_mut(widget_axis_x.as_ref()).get_ui_component_mut();
        ui_component_axis_x.set_enable_dpi_scale(false);
        ui_component_axis_x.set_text("X");
        ui_component_axis_x.set_size(10.0, 10.0);
        ui_component_axis_x.set_font_size(20.0);
        ui_component_axis_x.set_color(get_color32(255, 255, 255, 0));
        ui_component_axis_x.set_font_color(get_color32(255, 0, 0, 255));
        ui_component_axis_x.set_halign(HorizontalAlign::CENTER);
        ui_component_axis_x.set_valign(VerticalAlign::CENTER);
        ui_component_axis_x.set_pivot_preset(PIVOT_CENTER);
        root_widget.add_widget(&widget_axis_x);

        let widget_axis_y = UIManager::create_widget("ui_axis_y", UIWidgetTypes::Default);
        let ui_component_axis_y = ptr_as_mut(widget_axis_y.as_ref()).get_ui_component_mut();
        ui_component_axis_y.set_enable_dpi_scale(false);
        ui_component_axis_y.set_text("Y");
        ui_component_axis_y.set_size(10.0, 10.0);
        ui_component_axis_y.set_font_size(20.0);
        ui_component_axis_y.set_color(get_color32(255, 255, 255, 0));
        ui_component_axis_y.set_font_color(get_color32(0, 255, 0, 255));
        ui_component_axis_y.set_halign(HorizontalAlign::CENTER);
        ui_component_axis_y.set_valign(VerticalAlign::CENTER);
        ui_component_axis_y.set_pivot_preset(PIVOT_CENTER);
        root_widget.add_widget(&widget_axis_y);

        let widget_axis_z = UIManager::create_widget("ui_axis_z", UIWidgetTypes::Default);
        let ui_component_axis_z = ptr_as_mut(widget_axis_z.as_ref()).get_ui_component_mut();
        ui_component_axis_z.set_enable_dpi_scale(false);
        ui_component_axis_z.set_text("Z");
        ui_component_axis_z.set_size(10.0, 10.0);
        ui_component_axis_z.set_font_size(20.0);
        ui_component_axis_z.set_color(get_color32(255, 255, 255, 0));
        ui_component_axis_z.set_font_color(get_color32(0, 0, 255, 255));
        ui_component_axis_z.set_halign(HorizontalAlign::CENTER);
        ui_component_axis_z.set_valign(VerticalAlign::CENTER);
        ui_component_axis_z.set_pivot_preset(PIVOT_CENTER);
        root_widget.add_widget(&widget_axis_z);

        UIWorldAxis {
            _visible: true,
            _widget_axis_x: widget_axis_x,
            _widget_axis_y: widget_axis_y,
            _widget_axis_z: widget_axis_z,
        }
    }

    pub fn get_visible(&self) -> bool {
        self._visible
    }

    pub fn set_visible(&mut self, visible: bool) {
        self._visible = visible;
        ptr_as_mut(self._widget_axis_x.as_ref()).get_ui_component_mut().set_visible(visible);
        ptr_as_mut(self._widget_axis_y.as_ref()).get_ui_component_mut().set_visible(visible);
        ptr_as_mut(self._widget_axis_z.as_ref()).get_ui_component_mut().set_visible(visible);
    }

    pub fn update_world_axis(&mut self, main_camera: &CameraObjectData) {
        if false == self.get_visible() {
            return;
        }

        let debug_line_manager = get_debug_line_manager_mut();
        let window_height: f32 = main_camera._window_size.y as f32;
        let size: f32 = window_height * 0.05;
        let border: f32 = 20.0;
        let start_pos_x: f32 = size * 2.0 + border;
        let start_pos_y: f32 = window_height - (size * 2.0 + border);
        let camera_up = main_camera._transform_object.get_up();
        let camera_right = main_camera._transform_object.get_right();
        let axis_x: Vector2<f32> = Vector2::new(camera_right.x, -camera_up.x) * size;
        let axis_y: Vector2<f32> = Vector2::new(camera_right.y, -camera_up.y) * size;
        let axis_z: Vector2<f32> = Vector2::new(camera_right.z, -camera_up.z) * size;

        let ui_component_x = ptr_as_mut(self._widget_axis_x.as_ref()).get_ui_component_mut();
        ui_component_x.set_pos(start_pos_x + axis_x.x * 1.25, start_pos_y + axis_x.y * 1.25);

        let ui_component_y = ptr_as_mut(self._widget_axis_y.as_ref()).get_ui_component_mut();
        ui_component_y.set_pos(start_pos_x + axis_y.x * 1.25, start_pos_y + axis_y.y * 1.25);

        let ui_component_z = ptr_as_mut(self._widget_axis_z.as_ref()).get_ui_component_mut();
        ui_component_z.set_pos(start_pos_x + axis_z.x * 1.25, start_pos_y + axis_z.y * 1.25);

        // update debug line
        debug_line_manager.add_debug_line_2d(
            &Vector2::new(start_pos_x, start_pos_y),
            &Vector2::new(start_pos_x + axis_x.x, start_pos_y + axis_x.y),
            get_color32(255, 0, 0, 255),
        );

        debug_line_manager.add_debug_line_2d(
            &Vector2::new(start_pos_x, start_pos_y),
            &Vector2::new(start_pos_x + axis_y.x, start_pos_y + axis_y.y),
            get_color32(0, 255, 0, 255),
        );

        debug_line_manager.add_debug_line_2d(
            &Vector2::new(start_pos_x, start_pos_y),
            &Vector2::new(start_pos_x + axis_z.x, start_pos_y + axis_z.y),
            get_color32(0, 0, 255, 255),
        );
    }
}
