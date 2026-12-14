use super::*;

impl<'a> RendererData<'a> {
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
    pub(super) fn render_ray_tracing(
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
}
