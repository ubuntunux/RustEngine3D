use super::*;

impl<'a> RendererData<'a> {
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

        // Reconstruct CaveMural RT only when stamps/preview change or after RT recreation.
        if self._cave_mural_dirty {
            let matinst_key = crate::render_pass::common::render_cave_mural::RENDER_CAVE_MURAL_MATINST_NAME;
            let pass_name = crate::render_pass::common::render_cave_mural::RENDER_CAVE_MURAL_PASS_NAME;
            let atlas_loaded =
                engine_resources._texture_data_map.get("ui/cave_mural_stamps").is_some_and(|e| e.is_loaded());
            if let Some(matinst_rc) = engine_resources._material_instance_data_map.get(matinst_key) {
                let _label_mural = ScopedDebugLabel::create_scoped_cmd_label(
                    renderer_context.get_debug_utils(),
                    command_buffer,
                    "render_cave_mural",
                );
                let matinst = matinst_rc.borrow();
                let binding_key = format!("{}/{}", pass_name, pass_name);
                if let Some(binding) = matinst._pipeline_binding_data_map.get(binding_key.as_str()) {
                    let render_pass_data = binding.get_render_pass_data().borrow();
                    let pipeline_data = binding.get_pipeline_data().borrow();
                    renderer_context.begin_render_pass_pipeline(
                        command_buffer,
                        swapchain_index,
                        &render_pass_data,
                        &pipeline_data,
                        None,
                    );
                    if atlas_loaded && !self._cave_mural_draws.is_empty() {
                        renderer_context.bind_descriptor_sets(
                            command_buffer,
                            swapchain_index,
                            binding,
                            Some(&binding._descriptor_sets),
                        );
                        for draw_pc in self._cave_mural_draws.iter() {
                            renderer_context.upload_push_constant_data(command_buffer, &pipeline_data, draw_pc);
                            renderer_context.draw_elements(command_buffer, &quad_geometry_data);
                        }
                    }
                    renderer_context.end_render_pass(command_buffer);
                }
                if atlas_loaded || self._cave_mural_draws.is_empty() {
                    self._cave_mural_dirty = false;
                }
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

        // render CSM + Dual-Paraboloid Point Light Shadow Atlases
        self.render_shadow_passes(
            command_buffer,
            swapchain_index,
            renderer_context,
            scene_manager,
            &main_light,
            &quad_geometry_data,
            static_shadow_render_elements,
            skeletal_shadow_render_elements,
        );

        // fft-simulation (run when ocean is visible OR translucent static water meshes need FFT_A in dark caves)
        let is_ocean_visible =
            self.has_render_option(RenderOption::RenderOcean) && self._fft_ocean.is_ocean_visible(&main_camera);
        let has_translucent_static = !static_translucent_render_elements.is_empty();
        if is_ocean_visible || has_translucent_static {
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

        // light probe refresh + blend
        self.update_light_probe_pass(
            command_buffer,
            swapchain_index,
            renderer_context,
            &quad_geometry_data,
            scene_manager,
            &main_camera,
            capture_height_map,
            static_render_elements,
            elapsed_time,
            delta_time,
        );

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
            if has_translucent_static {
                self.copy_scene_color_opaque(command_buffer, renderer_context);
            }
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
            self.render_debug_target_overlay(command_buffer, swapchain_index, renderer_context, &quad_geometry_data);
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

    fn render_shadow_passes(
        &self,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        renderer_context: &RendererContext<'a>,
        scene_manager: &SceneManager<'a>,
        main_light: &DirectionalLight,
        quad_geometry_data: &GeometryData,
        static_shadow_render_elements: &Vec<RenderElementData<'a>>,
        skeletal_shadow_render_elements: &Vec<RenderElementData<'a>>,
    ) {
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
                quad_geometry_data,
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
                    static_shadow_render_elements,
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
                    skeletal_shadow_render_elements,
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
                        static_shadow_render_elements,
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
                        skeletal_shadow_render_elements,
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
    }

    fn update_light_probe_pass(
        &mut self,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        renderer_context: &RendererContext<'a>,
        quad_geometry_data: &GeometryData,
        scene_manager: &SceneManager<'a>,
        main_camera: &CameraObjectData,
        capture_height_map: &CaptureHeightMap<'a>,
        static_render_elements: &Vec<RenderElementData<'a>>,
        elapsed_time: f64,
        delta_time: f64,
    ) {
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
                quad_geometry_data,
                scene_manager,
                main_camera,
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
    }

    fn render_debug_target_overlay(
        &self,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        renderer_context: &RendererContext<'a>,
        quad_geometry_data: &GeometryData,
    ) {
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
        renderer_context.draw_elements(command_buffer, quad_geometry_data);
        renderer_context.end_render_pass(command_buffer);
    }
}
