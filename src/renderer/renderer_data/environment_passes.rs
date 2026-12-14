use super::*;

impl<'a> RendererData<'a> {
    pub fn clear_render_targets(
        &self,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        renderer_context: &RendererContext<'a>,
        _quad_geometry_data: &GeometryData,
    ) {
        let engine_resources = get_engine_resources();
        let _label_clear_render_targets = ScopedDebugLabel::create_scoped_cmd_label(
            renderer_context.get_debug_utils(),
            command_buffer,
            "clear_render_targets",
        );
        let material_instance_data = engine_resources.get_material_instance_data("common/clear_render_target").borrow();
        for (_, framebuffers) in self._render_context_clear_render_targets._color_framebuffer_data_list.iter() {
            let default_frame_buffer = &framebuffers[0][0];
            let mut render_pass_pipeline_name = String::from("clear");
            for attachment_format in default_frame_buffer._framebuffer_info._framebuffer_color_attachment_formats.iter()
            {
                render_pass_pipeline_name.push_str(&format!("_{:?}", attachment_format));
            }
            for attachment_format in default_frame_buffer._framebuffer_info._framebuffer_depth_attachment_formats.iter()
            {
                render_pass_pipeline_name.push_str(&format!("_{:?}", attachment_format));
            }
            render_pass_pipeline_name.push_str("/clear");
            let pipeline_binding_data = material_instance_data.get_pipeline_binding_data(&render_pass_pipeline_name);
            for layer in 0..framebuffers.len() {
                for mip_level in 0..framebuffers[layer].len() {
                    renderer_context.begin_render_pass_pipeline(
                        command_buffer,
                        swapchain_index,
                        &pipeline_binding_data.get_render_pass_data().borrow(),
                        &pipeline_binding_data.get_pipeline_data().borrow(),
                        Some(&framebuffers[layer][mip_level]),
                    );
                    renderer_context.end_render_pass(command_buffer);
                }
            }
        }

        // Clear 3D Froxel Volumetric Fog textures directly via vkCmdClearColorImage
        let fog_subresource_range = vk::ImageSubresourceRange {
            aspect_mask: vk::ImageAspectFlags::COLOR,
            base_mip_level: 0,
            level_count: 1,
            base_array_layer: 0,
            layer_count: 1,
        };
        let clear_zero = vk::ClearColorValue {
            float32: [0.0, 0.0, 0.0, 0.0],
        };
        let clear_identity_transmittance = vk::ClearColorValue {
            float32: [0.0, 0.0, 0.0, 1.0],
        };
        unsafe {
            renderer_context.get_device().cmd_clear_color_image(
                command_buffer,
                self.get_render_target(RenderTargetType::VolumetricFogInject)._image,
                vk::ImageLayout::GENERAL,
                &clear_zero,
                &[fog_subresource_range],
            );
            renderer_context.get_device().cmd_clear_color_image(
                command_buffer,
                self.get_render_target(RenderTargetType::VolumetricFogInjectPrev)._image,
                vk::ImageLayout::GENERAL,
                &clear_zero,
                &[fog_subresource_range],
            );
            renderer_context.get_device().cmd_clear_color_image(
                command_buffer,
                self.get_render_target(RenderTargetType::VolumetricFogAccum)._image,
                vk::ImageLayout::GENERAL,
                &clear_identity_transmittance,
                &[fog_subresource_range],
            );
            let point_shadow_range = vk::ImageSubresourceRange {
                aspect_mask: vk::ImageAspectFlags::DEPTH,
                base_mip_level: 0,
                level_count: 1,
                base_array_layer: 0,
                layer_count: 1,
            };
            let clear_depth_zero = vk::ClearDepthStencilValue { depth: 0.0, stencil: 0 };
            renderer_context.get_device().cmd_clear_depth_stencil_image(
                command_buffer,
                self.get_render_target(RenderTargetType::PointLightShadow)._image,
                vk::ImageLayout::GENERAL,
                &clear_depth_zero,
                &[point_shadow_range],
            );
        }
        let clear_barrier = vk::MemoryBarrier::default()
            .src_access_mask(vk::AccessFlags::TRANSFER_WRITE)
            .dst_access_mask(vk::AccessFlags::SHADER_READ | vk::AccessFlags::SHADER_WRITE);
        renderer_context.pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::TRANSFER,
            vk::PipelineStageFlags::COMPUTE_SHADER | vk::PipelineStageFlags::FRAGMENT_SHADER,
            vk::DependencyFlags::empty(),
            &[clear_barrier],
            &[],
            &[],
        );
    }

    pub fn copy_cube_map(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        render_pass_pipeline_data_name: &str,
        mip_level_descriptor_sets: &MipLevels<SwapchainArray<vk::DescriptorSet>>,
        image_width: u32,
        push_constant_data: Option<&PushConstant_BlendCubeMap>,
    ) {
        let engine_resources = get_engine_resources();
        let copy_cube_map_material_instance =
            engine_resources.get_material_instance_data("common/copy_cube_map").borrow();
        let pipeline_binding_data =
            copy_cube_map_material_instance.get_pipeline_binding_data(render_pass_pipeline_data_name);
        let pipeline_data = pipeline_binding_data.get_pipeline_data().borrow();
        renderer_context.begin_compute_pipeline(command_buffer, &pipeline_data);
        let mip_levels = mip_level_descriptor_sets.len();
        for mip_level in 0..mip_levels {
            if let Some(push_constant_data) = push_constant_data {
                renderer_context.upload_push_constant_data(command_buffer, &pipeline_data, push_constant_data);
            }
            let descriptor_sets = Some(&mip_level_descriptor_sets[mip_level]);
            renderer_context.bind_descriptor_sets(
                command_buffer,
                swapchain_index,
                pipeline_binding_data,
                descriptor_sets,
            );
            let dispatch_count: u32 = (image_width >> mip_level).max(1).div_ceil(constants::COMPUTE_WORKGROUP_SIZE_2D);
            renderer_context.dispatch_compute_pipeline(command_buffer, dispatch_count, dispatch_count, 1);
        }
    }

    pub fn convolve_cube_map_irradiance(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        convolve_descriptor_sets: &MipLevels<SwapchainArray<vk::DescriptorSet>>,
        image_width: u32,
    ) {
        let memory_barrier = vk::MemoryBarrier::default()
            .src_access_mask(vk::AccessFlags::SHADER_WRITE)
            .dst_access_mask(vk::AccessFlags::SHADER_READ);
        renderer_context.pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::DependencyFlags::empty(),
            &[memory_barrier],
            &[],
            &[],
        );

        let engine_resources = get_engine_resources();
        let copy_cube_map_material_instance =
            engine_resources.get_material_instance_data("common/copy_cube_map").borrow();
        let pipeline_binding_data =
            copy_cube_map_material_instance.get_pipeline_binding_data("copy_cube_map/convolve_irradiance");
        let pipeline_data = pipeline_binding_data.get_pipeline_data().borrow();
        renderer_context.begin_compute_pipeline(command_buffer, &pipeline_data);

        for (index, descriptor_sets) in convolve_descriptor_sets.iter().enumerate() {
            let dst_mip = RenderContext_LightProbe::IRRADIANCE_DST_MIP_START + index as u32;
            renderer_context.bind_descriptor_sets(
                command_buffer,
                swapchain_index,
                pipeline_binding_data,
                Some(descriptor_sets),
            );
            let dispatch_count: u32 = (image_width >> dst_mip).max(1).div_ceil(constants::COMPUTE_WORKGROUP_SIZE_2D);
            renderer_context.dispatch_compute_pipeline(command_buffer, dispatch_count, dispatch_count, 1);
        }

        renderer_context.pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::DependencyFlags::empty(),
            &[memory_barrier],
            &[],
            &[],
        );
    }

    pub fn prefilter_cube_map_specular(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        prefilter_descriptor_sets: &MipLevels<SwapchainArray<vk::DescriptorSet>>,
        image_width: u32,
    ) {
        let memory_barrier = vk::MemoryBarrier::default()
            .src_access_mask(vk::AccessFlags::SHADER_WRITE)
            .dst_access_mask(vk::AccessFlags::SHADER_READ);
        renderer_context.pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::DependencyFlags::empty(),
            &[memory_barrier],
            &[],
            &[],
        );

        let engine_resources = get_engine_resources();
        let copy_cube_map_material_instance =
            engine_resources.get_material_instance_data("common/copy_cube_map").borrow();
        let pipeline_binding_data =
            copy_cube_map_material_instance.get_pipeline_binding_data("copy_cube_map/prefilter_specular");
        let pipeline_data = pipeline_binding_data.get_pipeline_data().borrow();
        renderer_context.begin_compute_pipeline(command_buffer, &pipeline_data);

        let max_spec_mip = (RenderContext_LightProbe::PREFILTER_SPECULAR_MIP_END - 1).max(1) as f32;
        for (index, descriptor_sets) in prefilter_descriptor_sets.iter().enumerate() {
            let dst_mip = RenderContext_LightProbe::PREFILTER_SPECULAR_MIP_START + index as u32;
            let roughness = (dst_mip as f32 / max_spec_mip).clamp(0.05, 1.0);
            let push_constant = PushConstant_BlendCubeMap {
                _blend_ratio: roughness,
                ..Default::default()
            };
            renderer_context.upload_push_constant_data(command_buffer, &pipeline_data, &push_constant);
            renderer_context.bind_descriptor_sets(
                command_buffer,
                swapchain_index,
                pipeline_binding_data,
                Some(descriptor_sets),
            );
            let dispatch_count: u32 = (image_width >> dst_mip).max(1).div_ceil(constants::COMPUTE_WORKGROUP_SIZE_2D);
            renderer_context.dispatch_compute_pipeline(command_buffer, dispatch_count, dispatch_count, 1);
        }

        renderer_context.pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::PipelineStageFlags::COMPUTE_SHADER,
            vk::DependencyFlags::empty(),
            &[memory_barrier],
            &[],
            &[],
        );
    }

    pub fn reset_render_light_probe_time(&mut self) {
        self._render_context_light_probe.reset_light_probe_data()
    }

    pub fn render_light_probe(
        &self,
        renderer_context: &RendererContext<'a>,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        quad_geometry_data: &GeometryData,
        scene_manager: &SceneManager,
        main_camera: &CameraObjectData,
        capture_height_map: &CaptureHeightMap<'a>,
        static_render_elements: &Vec<RenderElementData>,
    ) {
        let engine_resources = get_engine_resources();
        let material_instance_data =
            engine_resources.get_material_instance_data("precomputed_atmosphere/precomputed_atmosphere").borrow();
        let render_atmosphere_pipeline_binding_data =
            material_instance_data.get_pipeline_binding_data("render_atmosphere/default");
        let composite_atmosphere_pipeline_binding_data =
            material_instance_data.get_pipeline_binding_data("composite_atmosphere/default");
        let downsampling_material_instance =
            engine_resources.get_material_instance_data("common/downsampling").borrow();
        let downsampling_pipeline_binding_data = downsampling_material_instance.get_default_pipeline_binding_data();
        let mut light_probe_view_constants = shader_buffer_data::ViewConstants::default();
        let light_probe_view_constant_types = [
            ShaderBufferDataType::LightProbeViewConstants0,
            ShaderBufferDataType::LightProbeViewConstants1,
            ShaderBufferDataType::LightProbeViewConstants2,
            ShaderBufferDataType::LightProbeViewConstants3,
            ShaderBufferDataType::LightProbeViewConstants4,
            ShaderBufferDataType::LightProbeViewConstants5,
        ];
        let render_atmosphere_push_constants = PushConstant_PrecomputedAtmosphere {
            _render_light_probe_mode: 1,
            ..Default::default()
        };
        let main_camera_position = main_camera._transform_object.get_position();

        // copy only_sky to only_sky_prev
        self.copy_cube_map(
            renderer_context,
            command_buffer,
            swapchain_index,
            "copy_cube_map/copy",
            &self._render_context_light_probe._only_sky_copy_descriptor_sets,
            constants::LIGHT_PROBE_SIZE,
            None,
        );

        // render atmosphere, inscatter
        for layer_index in 0..constants::CUBE_LAYER_COUNT {
            let mut light_probe_camera = scene_manager.get_light_probe_camera(layer_index).borrow_mut();
            light_probe_camera._transform_object.set_position(main_camera_position);
            light_probe_camera.update_camera_object_data();
            light_probe_view_constants.update_view_constants(&light_probe_camera, capture_height_map);
            self.upload_shader_buffer_data(
                command_buffer,
                swapchain_index,
                &light_probe_view_constant_types[layer_index].clone(),
                &light_probe_view_constants,
            );

            // render atmosphere
            let atm_quality_tier = Atmosphere::get_effective_atmosphere_quality_tier(
                constants::get_render_quality_level(),
                self._fft_ocean.get_ocean_quality(),
            );
            let atm_spec_key = Atmosphere::compute_atmosphere_specialization_key(self._render_option, atm_quality_tier);
            renderer_context.render_render_pass_pipeline_specialized(
                command_buffer,
                swapchain_index,
                render_atmosphere_pipeline_binding_data,
                quad_geometry_data,
                Some(&self._render_context_light_probe._render_atmosphere_framebuffer_data_list[layer_index]),
                Some(&self._render_context_light_probe._render_atmosphere_descriptor_sets[layer_index]),
                Some(&render_atmosphere_push_constants),
                atm_spec_key,
            );

            // composite atmosphere for only sky
            renderer_context.render_render_pass_pipeline(
                command_buffer,
                swapchain_index,
                composite_atmosphere_pipeline_binding_data,
                quad_geometry_data,
                Some(
                    &self._render_context_light_probe._composite_atmosphere_framebuffer_data_list_only_sky[layer_index],
                ),
                Some(&self._render_context_light_probe._composite_atmosphere_descriptor_sets[layer_index]),
                Some(&render_atmosphere_push_constants),
            );

            // Ensure mip 0 color attachment write completes before compute downsampling reads it
            let graphics_to_compute_barrier = vk::MemoryBarrier::default()
                .src_access_mask(vk::AccessFlags::COLOR_ATTACHMENT_WRITE)
                .dst_access_mask(vk::AccessFlags::SHADER_READ);
            renderer_context.pipeline_barrier(
                command_buffer,
                vk::PipelineStageFlags::COLOR_ATTACHMENT_OUTPUT,
                vk::PipelineStageFlags::COMPUTE_SHADER,
                vk::DependencyFlags::empty(),
                &[graphics_to_compute_barrier],
                &[],
                &[],
            );

            // downsampling for only sky (specular mips 0..IRRADIANCE_DST_MIP_START)
            renderer_context.begin_compute_pipeline(
                command_buffer,
                &downsampling_pipeline_binding_data.get_pipeline_data().borrow(),
            );
            let mip_level_descriptor_sets =
                &self._render_context_light_probe._only_sky_downsampling_descriptor_sets[layer_index];
            let specular_mip_count =
                (RenderContext_LightProbe::IRRADIANCE_DST_MIP_START as usize - 1).min(mip_level_descriptor_sets.len());
            for mip_level in 0..specular_mip_count {
                let descriptor_sets = Some(&mip_level_descriptor_sets[mip_level]);
                renderer_context.bind_descriptor_sets(
                    command_buffer,
                    swapchain_index,
                    downsampling_pipeline_binding_data,
                    descriptor_sets,
                );
                let dispatch_count = (constants::LIGHT_PROBE_SIZE >> (mip_level + 1))
                    .max(1)
                    .div_ceil(constants::COMPUTE_WORKGROUP_SIZE_2D);
                renderer_context.dispatch_compute_pipeline(command_buffer, dispatch_count, dispatch_count, 1);
                let memory_barrier = vk::MemoryBarrier::default()
                    .src_access_mask(vk::AccessFlags::SHADER_WRITE)
                    .dst_access_mask(vk::AccessFlags::SHADER_READ);
                renderer_context.pipeline_barrier(
                    command_buffer,
                    vk::PipelineStageFlags::COMPUTE_SHADER,
                    vk::PipelineStageFlags::COMPUTE_SHADER,
                    vk::DependencyFlags::empty(),
                    &[memory_barrier],
                    &[],
                    &[],
                );
            }
        }

        // convolve cosine-weighted diffuse irradiance for only sky
        self.convolve_cube_map_irradiance(
            renderer_context,
            command_buffer,
            swapchain_index,
            &self._render_context_light_probe._only_sky_convolve_irradiance_descriptor_sets,
            constants::LIGHT_PROBE_SIZE,
        );

        // prefilter GGX specular mip chain for only sky
        self.prefilter_cube_map_specular(
            renderer_context,
            command_buffer,
            swapchain_index,
            &self._render_context_light_probe._only_sky_prefilter_specular_descriptor_sets,
            constants::LIGHT_PROBE_SIZE,
        );

        // render static object for light probe
        if constants::RENDER_OBJECT_FOR_LIGHT_PROBE {
            // copy light_probe_forward to light_probe_forward_prev
            self.copy_cube_map(
                renderer_context,
                command_buffer,
                swapchain_index,
                "copy_cube_map/copy",
                &self._render_context_light_probe._light_probe_forward_copy_descriptor_sets,
                constants::LIGHT_PROBE_SIZE,
                None,
            );

            for layer_index in 0..constants::CUBE_LAYER_COUNT {
                // clear light probe depth
                const CLEAR_LIGHT_PROBE_PIPELINES: [&str; 6] = [
                    "clear_light_probe_depth_0/clear",
                    "clear_light_probe_depth_1/clear",
                    "clear_light_probe_depth_2/clear",
                    "clear_light_probe_depth_3/clear",
                    "clear_light_probe_depth_4/clear",
                    "clear_light_probe_depth_5/clear",
                ];
                renderer_context.render_material_instance(
                    command_buffer,
                    swapchain_index,
                    "common/clear_framebuffer",
                    CLEAR_LIGHT_PROBE_PIPELINES[layer_index],
                    &quad_geometry_data,
                    None,
                    None,
                    None,
                );

                // composite atmosphere
                renderer_context.render_render_pass_pipeline(
                    command_buffer,
                    swapchain_index,
                    composite_atmosphere_pipeline_binding_data,
                    quad_geometry_data,
                    Some(&self._render_context_light_probe._composite_atmosphere_framebuffer_data_list[layer_index]),
                    Some(&self._render_context_light_probe._composite_atmosphere_descriptor_sets[layer_index]),
                    Some(&render_atmosphere_push_constants),
                );

                // render forward for light probe
                self.render_solid_object(
                    renderer_context,
                    command_buffer,
                    swapchain_index,
                    render_forward_for_light_probe::get_render_pass_name(RenderObjectType::Static, layer_index as u32),
                    static_render_elements,
                );

                // downsampling light probe (specular mips 0..IRRADIANCE_DST_MIP_START)
                renderer_context.begin_compute_pipeline(
                    command_buffer,
                    &downsampling_pipeline_binding_data.get_pipeline_data().borrow(),
                );
                let mip_level_descriptor_sets =
                    &self._render_context_light_probe._light_probe_downsampling_descriptor_sets[layer_index];
                let specular_mip_count = (RenderContext_LightProbe::IRRADIANCE_DST_MIP_START as usize - 1)
                    .min(mip_level_descriptor_sets.len());
                for mip_level in 0..specular_mip_count {
                    let descriptor_sets = Some(&mip_level_descriptor_sets[mip_level]);
                    renderer_context.bind_descriptor_sets(
                        command_buffer,
                        swapchain_index,
                        downsampling_pipeline_binding_data,
                        descriptor_sets,
                    );
                    let dispatch_count = (constants::LIGHT_PROBE_SIZE >> (mip_level + 1))
                        .max(1)
                        .div_ceil(constants::COMPUTE_WORKGROUP_SIZE_2D);
                    renderer_context.dispatch_compute_pipeline(command_buffer, dispatch_count, dispatch_count, 1);
                    let memory_barrier = vk::MemoryBarrier::default()
                        .src_access_mask(vk::AccessFlags::SHADER_WRITE)
                        .dst_access_mask(vk::AccessFlags::SHADER_READ);
                    renderer_context.pipeline_barrier(
                        command_buffer,
                        vk::PipelineStageFlags::COMPUTE_SHADER,
                        vk::PipelineStageFlags::COMPUTE_SHADER,
                        vk::DependencyFlags::empty(),
                        &[memory_barrier],
                        &[],
                        &[],
                    );
                }
            }

            // convolve cosine-weighted diffuse irradiance for forward light probe
            self.convolve_cube_map_irradiance(
                renderer_context,
                command_buffer,
                swapchain_index,
                &self._render_context_light_probe._light_probe_forward_convolve_irradiance_descriptor_sets,
                constants::LIGHT_PROBE_SIZE,
            );

            // prefilter GGX specular mip chain for forward light probe
            self.prefilter_cube_map_specular(
                renderer_context,
                command_buffer,
                swapchain_index,
                &self._render_context_light_probe._light_probe_forward_prefilter_specular_descriptor_sets,
                constants::LIGHT_PROBE_SIZE,
            );
        }
    }
}
