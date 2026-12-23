use crate::constants::MAX_FRAME_COUNT;
use crate::render_pass::render_object::capture_height_map;
use crate::renderer::render_target::RenderTargetType;
use crate::renderer::renderer_context::RendererContext;
use crate::renderer::renderer_data::{RenderObjectType, RendererData};
use crate::scene::bounding_box::BoundingBox;
use crate::scene::height_map::HeightMapData;
use crate::scene::light::{DirectionalLight, DirectionalLightCreateInfo};
use crate::scene::render_element::RenderElementData;
use crate::scene::scene_manager::SceneObjectID;
use crate::utilities::math;
use crate::vulkan_context::buffer;
use crate::vulkan_context::debug_utils::ScopedDebugLabel;
use crate::vulkan_context::geometry_buffer::GeometryData;
use crate::vulkan_context::texture;
use crate::vulkan_context::texture::TextureRawData;
use ash::vk;
use nalgebra::{Matrix4, Vector4};

const CAPTURE_HEIGHT_MAP_Y_MARGIN: f32 = 1.0;
const SCENE_TOP_VIEW_HEIGHT_MARGIN: f32 = 1.0;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum CaptureHeightMapState {
    #[default]
    Idle,
    PendingTerrainCapture,
    RenderingTerrain,
    WaitingTerrainReadback {
        _target_frame: u64,
    },
    PendingSceneTopView,
    RenderingSceneTopView,
    WaitingSceneTopViewReadback {
        _target_frame: u64,
    },
}

#[derive(Default)]
pub struct CaptureHeightMap<'a> {
    pub _state: CaptureHeightMapState,
    pub _enable_capture_normal_map: bool,
    pub _capture_height_map_view: DirectionalLight,
    pub _static_render_elements: Vec<RenderElementData<'a>>,
    pub _skeletal_render_elements: Vec<RenderElementData<'a>>,
    pub _dead_zone: f32,
    pub _stretch_height_map_xz: bool,
    pub _bounding_box: BoundingBox,
    pub _top_view_bounding_box: BoundingBox,
    pub _readback_frame_index: usize,
    pub _pending_scene_top_view_recapture: bool,
    pub _height_map_data: HeightMapData,
}

impl<'a> CaptureHeightMap<'a> {
    pub fn create_capture_height_map(object_id: SceneObjectID) -> CaptureHeightMap<'a> {
        let capture_height_map_view = DirectionalLight::create_directional_light(
            object_id,
            &String::from("capture_height_map"),
            &DirectionalLightCreateInfo {
                _rotation: math::get_top_down_view(),
                ..Default::default()
            },
        );

        CaptureHeightMap {
            _state: CaptureHeightMapState::Idle,
            _enable_capture_normal_map: false,
            _capture_height_map_view: capture_height_map_view,
            _static_render_elements: Vec::new(),
            _skeletal_render_elements: Vec::new(),
            _dead_zone: 0.0,
            _stretch_height_map_xz: false,
            _bounding_box: BoundingBox::default(),
            _top_view_bounding_box: BoundingBox::default(),
            _readback_frame_index: 0,
            _pending_scene_top_view_recapture: false,
            _height_map_data: HeightMapData::default(),
        }
    }
    pub fn get_state(&self) -> CaptureHeightMapState {
        self._state
    }
    pub fn is_capture_height_map_complete(&self) -> bool {
        matches!(
            self._state,
            CaptureHeightMapState::Idle
                | CaptureHeightMapState::PendingSceneTopView
                | CaptureHeightMapState::RenderingSceneTopView
                | CaptureHeightMapState::WaitingSceneTopViewReadback { .. }
        )
    }
    pub fn request_terrain_capture(&mut self) {
        self._static_render_elements.clear();
        self._pending_scene_top_view_recapture = false;
        self._height_map_data.clear_top_view_height_map_data();
        self._state = CaptureHeightMapState::PendingTerrainCapture;
    }
    pub fn request_scene_top_view(&mut self) {
        match self._state {
            CaptureHeightMapState::Idle => {
                self._static_render_elements.clear();
                self._state = CaptureHeightMapState::PendingSceneTopView;
            }
            CaptureHeightMapState::RenderingSceneTopView
            | CaptureHeightMapState::WaitingSceneTopViewReadback { .. } => {
                // Coalesce requests arriving during an in-flight Stage 2 capture/readback into one follow-up pass
                self._pending_scene_top_view_recapture = true;
            }
            // Stage 1 automatically chains into PendingSceneTopView once terrain readback finishes;
            // PendingSceneTopView is already queued.
            CaptureHeightMapState::PendingTerrainCapture
            | CaptureHeightMapState::RenderingTerrain
            | CaptureHeightMapState::WaitingTerrainReadback { .. }
            | CaptureHeightMapState::PendingSceneTopView => {}
        }
    }
    pub fn finish_terrain_gather(&mut self, bounding_box: BoundingBox, dead_zone: f32) {
        self.update_capture_height_map(bounding_box, dead_zone);
        if self._static_render_elements.is_empty() {
            self._state = CaptureHeightMapState::PendingSceneTopView;
        } else {
            self._state = CaptureHeightMapState::RenderingTerrain;
        }
    }
    pub fn finish_scene_top_view_gather(&mut self, bounding_box: BoundingBox) {
        if self._static_render_elements.is_empty() {
            self._height_map_data.clear_top_view_height_map_data();
            self._state = CaptureHeightMapState::Idle;
        } else {
            self.update_scene_top_view(bounding_box);
            self._state = CaptureHeightMapState::RenderingSceneTopView;
        }
    }
    pub fn need_to_render_height_map(&self) -> bool {
        matches!(
            self._state,
            CaptureHeightMapState::RenderingTerrain | CaptureHeightMapState::RenderingSceneTopView
        ) && !self._static_render_elements.is_empty()
    }
    pub fn need_to_read_back_height_map(&self, current_render_frame: u64) -> bool {
        matches!(
            self._state,
            CaptureHeightMapState::WaitingTerrainReadback { _target_frame }
                | CaptureHeightMapState::WaitingSceneTopViewReadback { _target_frame }
                if _target_frame <= current_render_frame
        )
    }
    pub fn get_static_render_elements(&self) -> &Vec<RenderElementData<'a>> {
        &self._static_render_elements
    }
    pub fn clear_static_render_elements(&mut self) {
        self._static_render_elements.clear();
    }
    pub fn reset_capture_height_map(&mut self) {
        self._static_render_elements.clear();
        self._skeletal_render_elements.clear();
        self._pending_scene_top_view_recapture = false;
        self._height_map_data.clear_top_view_height_map_data();
        self._state = CaptureHeightMapState::Idle;
    }
    pub fn on_render_targets_recreated(&mut self) {
        self._static_render_elements.clear();
        self._skeletal_render_elements.clear();
        self._pending_scene_top_view_recapture = false;
        self._state = match self._state {
            // Restart Stage 1 if terrain capture or readback was in flight when GPU render targets were destroyed
            CaptureHeightMapState::PendingTerrainCapture
            | CaptureHeightMapState::RenderingTerrain
            | CaptureHeightMapState::WaitingTerrainReadback { .. } => CaptureHeightMapState::PendingTerrainCapture,
            // Re-render GPU top-view into the recreated CaptureHeightMap/CaptureNormalMap targets on the next frame
            CaptureHeightMapState::Idle
            | CaptureHeightMapState::PendingSceneTopView
            | CaptureHeightMapState::RenderingSceneTopView
            | CaptureHeightMapState::WaitingSceneTopViewReadback { .. } => CaptureHeightMapState::PendingSceneTopView,
        };
    }
    pub fn add_static_render_elements(&mut self, render_element: RenderElementData<'a>) {
        self._static_render_elements.push(render_element);
    }
    pub fn get_shadow_view_projection(&self) -> &Matrix4<f32> {
        self._capture_height_map_view.get_shadow_view_projection()
    }
    pub fn get_inv_shadow_view_projection(&self) -> &Matrix4<f32> {
        self._capture_height_map_view.get_inv_shadow_view_projection()
    }
    pub fn render_capture_height_map(
        &mut self,
        command_buffer: vk::CommandBuffer,
        frame_index: usize,
        swapchain_index: u32,
        quad_geometry_data: &GeometryData,
        renderer_context: &RendererContext<'a>,
        renderer_data: &RendererData<'a>,
    ) {
        let _label_capture_height_map = ScopedDebugLabel::create_scoped_cmd_label(
            renderer_context.get_debug_utils(),
            command_buffer,
            "capture_height_map",
        );

        renderer_context.render_material_instance(
            command_buffer,
            swapchain_index,
            "common/clear_framebuffer",
            "clear_capture_height_map/clear",
            &quad_geometry_data,
            None,
            None,
            None,
        );

        // capture height map
        renderer_data.render_solid_object(
            renderer_context,
            command_buffer,
            swapchain_index,
            capture_height_map::get_render_pass_name(RenderObjectType::Static),
            self.get_static_render_elements(),
        );
        self.clear_static_render_elements();

        // Record non-stalling async copy into the persistent per-frame HOST_VISIBLE staging buffer
        if let Some(staging_buffer) = renderer_data.get_height_map_readback_buffer(frame_index) {
            let device = renderer_context.get_device();
            let height_map_texture = renderer_data.get_render_target(RenderTargetType::CaptureHeightMap);
            let image_barrier = vk::ImageMemoryBarrier {
                src_access_mask: vk::AccessFlags::COLOR_ATTACHMENT_WRITE,
                dst_access_mask: vk::AccessFlags::TRANSFER_READ,
                old_layout: vk::ImageLayout::GENERAL,
                new_layout: vk::ImageLayout::GENERAL,
                src_queue_family_index: vk::QUEUE_FAMILY_IGNORED,
                dst_queue_family_index: vk::QUEUE_FAMILY_IGNORED,
                image: height_map_texture._image,
                subresource_range: vk::ImageSubresourceRange {
                    aspect_mask: vk::ImageAspectFlags::COLOR,
                    base_mip_level: 0,
                    level_count: 1,
                    base_array_layer: 0,
                    layer_count: 1,
                },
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
                    width: height_map_texture._image_width,
                    height: height_map_texture._image_height,
                    depth: 1,
                },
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
            unsafe {
                device.cmd_pipeline_barrier(
                    command_buffer,
                    vk::PipelineStageFlags::COLOR_ATTACHMENT_OUTPUT,
                    vk::PipelineStageFlags::TRANSFER,
                    vk::DependencyFlags::empty(),
                    &[],
                    &[],
                    &[image_barrier],
                );
                device.cmd_copy_image_to_buffer(
                    command_buffer,
                    height_map_texture._image,
                    vk::ImageLayout::GENERAL,
                    staging_buffer._buffer,
                    &[copy_region],
                );
                device.cmd_pipeline_barrier(
                    command_buffer,
                    vk::PipelineStageFlags::TRANSFER,
                    vk::PipelineStageFlags::HOST,
                    vk::DependencyFlags::empty(),
                    &[],
                    &[buffer_barrier],
                    &[],
                );
            }
            self._readback_frame_index = frame_index;
        }

        // Wait MAX_FRAME_COUNT frames so render_scene's per-frame vkWaitForFences guarantees GPU completion
        let target_frame = renderer_context.get_render_frame() + MAX_FRAME_COUNT;
        self._state = match self._state {
            CaptureHeightMapState::RenderingTerrain => CaptureHeightMapState::WaitingTerrainReadback {
                _target_frame: target_frame,
            },
            CaptureHeightMapState::RenderingSceneTopView => CaptureHeightMapState::WaitingSceneTopViewReadback {
                _target_frame: target_frame,
            },
            other => other,
        };
    }

    pub fn read_back_height_map(
        &mut self,
        command_buffer: vk::CommandBuffer,
        renderer_context: &RendererContext<'a>,
        renderer_data: &RendererData<'a>,
    ) {
        let _label_readback = ScopedDebugLabel::create_scoped_cmd_label(
            renderer_context.get_debug_utils(),
            command_buffer,
            "read_back_height_map",
        );

        let height_map_texture = renderer_data.get_render_target(RenderTargetType::CaptureHeightMap);
        let width = height_map_texture._image_width as i32;
        let height = height_map_texture._image_height as i32;
        let pixel_count = (height_map_texture._image_width as usize) * (height_map_texture._image_height as usize);

        let height_map_raw_data: Vec<f32> =
            if let Some(staging_buffer) = renderer_data.get_height_map_readback_buffer(self._readback_frame_index) {
                let mut read_data = vec![0.0_f32; pixel_count];
                buffer::read_buffer_data(renderer_context.get_device(), staging_buffer, 0, &mut read_data);
                read_data
            } else if let TextureRawData::R32(texture_raw_data) = texture::read_texture_data(
                renderer_context.get_device(),
                renderer_context.get_command_pool(),
                renderer_context.get_graphics_queue(),
                renderer_context.get_device_memory_properties(),
                renderer_context.get_debug_utils(),
                height_map_texture,
            ) {
                texture_raw_data
            } else {
                Vec::new()
            };

        match self._state {
            CaptureHeightMapState::WaitingTerrainReadback { .. } => {
                let mut normal_map_raw_data: Vec<Vector4<u8>> = Vec::new();
                if self._enable_capture_normal_map {
                    let normal_map_texture = renderer_data.get_render_target(RenderTargetType::CaptureNormalMap);
                    if let TextureRawData::R8G8B8A8_UNORM(texture_raw_data) = texture::read_texture_data(
                        renderer_context.get_device(),
                        renderer_context.get_command_pool(),
                        renderer_context.get_graphics_queue(),
                        renderer_context.get_device_memory_properties(),
                        renderer_context.get_debug_utils(),
                        normal_map_texture,
                    ) {
                        normal_map_raw_data = texture_raw_data;
                    }
                }

                self._height_map_data.initialize_height_map_data(
                    &self._bounding_box,
                    width,
                    height,
                    &normal_map_raw_data,
                    &height_map_raw_data,
                    self._dead_zone,
                );
                if crate::core::engine_service_locator::is_engine_core_valid() {
                    crate::core::engine_service_locator::get_physics_world_mut()
                        .sync_height_map(&self._height_map_data);
                }
                // CPU terrain readback finished; transition to Stage 2 full-scene top-view pass
                self._state = CaptureHeightMapState::PendingSceneTopView;
            }
            CaptureHeightMapState::WaitingSceneTopViewReadback { .. } => {
                self._height_map_data.initialize_top_view_height_map_data(
                    &self._top_view_bounding_box,
                    width,
                    height,
                    &height_map_raw_data,
                );
                if self._pending_scene_top_view_recapture {
                    self._pending_scene_top_view_recapture = false;
                    self._state = CaptureHeightMapState::PendingSceneTopView;
                } else {
                    self._state = CaptureHeightMapState::Idle;
                }
            }
            _ => {}
        }
    }

    fn apply_capture_view_projection(&mut self, mut bounding_box: BoundingBox) -> BoundingBox {
        if self._stretch_height_map_xz == false {
            let mut bounding_box_min = bounding_box._min.clone();
            let mut bounding_box_max = bounding_box._max.clone();
            bounding_box_min.x = bounding_box_min.x.min(bounding_box_min.z);
            bounding_box_max.x = bounding_box_max.x.max(bounding_box_max.z);
            bounding_box_min.z = bounding_box_min.x;
            bounding_box_max.z = bounding_box_max.x;
            bounding_box = BoundingBox::create_bounding_box(&bounding_box_min, &bounding_box_max);
        }

        let shadow_dimensions = Vector4::new(
            bounding_box._extents.x,
            bounding_box._extents.z,
            -bounding_box._extents.y,
            bounding_box._extents.y,
        );
        self._capture_height_map_view.update_shadow_orthogonal(&shadow_dimensions);
        self._capture_height_map_view.update_light_data(&bounding_box._center);
        bounding_box
    }

    pub fn update_capture_height_map(&mut self, bounding_box: BoundingBox, dead_zone: f32) {
        self._dead_zone = dead_zone;
        let mut expanded_min = bounding_box._min;
        let mut expanded_max = bounding_box._max;
        expanded_min.y -= CAPTURE_HEIGHT_MAP_Y_MARGIN;
        expanded_max.y += CAPTURE_HEIGHT_MAP_Y_MARGIN;
        let expanded_box = BoundingBox::create_bounding_box(&expanded_min, &expanded_max);
        self._bounding_box = self.apply_capture_view_projection(expanded_box);
    }

    pub fn update_scene_top_view(&mut self, bounding_box: BoundingBox) {
        let mut expanded_min = bounding_box._min.clone();
        let mut expanded_max = bounding_box._max.clone();
        expanded_min.y -= SCENE_TOP_VIEW_HEIGHT_MARGIN;
        expanded_max.y += SCENE_TOP_VIEW_HEIGHT_MARGIN;
        let expanded_box = BoundingBox::create_bounding_box(&expanded_min, &expanded_max);
        // Keep self._bounding_box intact for CPU terrain HeightMapData; store Stage 2 bounds separately
        self._top_view_bounding_box = self.apply_capture_view_projection(expanded_box);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use nalgebra::Vector3;

    #[test]
    fn test_scene_top_view_lifecycle_and_projection_isolation() {
        let mut capture = CaptureHeightMap::create_capture_height_map(uuid::Uuid::new_v4());
        assert_eq!(capture.get_state(), CaptureHeightMapState::Idle);
        assert!(capture.is_capture_height_map_complete());

        // Stage 1: Terrain capture requested -> not complete while pending or waiting readback
        capture.request_terrain_capture();
        assert_eq!(capture.get_state(), CaptureHeightMapState::PendingTerrainCapture);
        assert!(!capture.is_capture_height_map_complete());

        // Requesting scene top-view while Stage 1 is active must not clobber Stage 1
        capture.request_scene_top_view();
        assert_eq!(capture.get_state(), CaptureHeightMapState::PendingTerrainCapture);

        let terrain_bbox =
            BoundingBox::create_bounding_box(&Vector3::new(-50.0, 0.0, -50.0), &Vector3::new(50.0, 20.0, 50.0));
        capture.update_capture_height_map(terrain_bbox.clone(), -10.0);
        assert_eq!(capture._bounding_box._min.x, terrain_bbox._min.x);
        assert_eq!(capture._bounding_box._min.z, terrain_bbox._min.z);
        assert_eq!(
            capture._bounding_box._min.y,
            terrain_bbox._min.y - CAPTURE_HEIGHT_MAP_Y_MARGIN
        );
        assert_eq!(
            capture._bounding_box._max.y,
            terrain_bbox._max.y + CAPTURE_HEIGHT_MAP_Y_MARGIN
        );
        let terrain_vp = capture.get_shadow_view_projection().clone();

        // Waiting readback gates completion and readback frame cleanly
        capture._state = CaptureHeightMapState::WaitingTerrainReadback { _target_frame: 10 };
        assert!(!capture.is_capture_height_map_complete());
        assert!(!capture.need_to_read_back_height_map(9));
        assert!(capture.need_to_read_back_height_map(10));

        // Stage 2: Scene top-view updates GPU view projection and _top_view_bounding_box without clobbering terrain _bounding_box
        capture._state = CaptureHeightMapState::PendingSceneTopView;
        assert!(capture.is_capture_height_map_complete());
        let full_scene_bbox =
            BoundingBox::create_bounding_box(&Vector3::new(-50.0, 0.0, -50.0), &Vector3::new(50.0, 45.0, 50.0));
        capture.update_scene_top_view(full_scene_bbox);
        assert_eq!(capture._bounding_box._max.y, 20.0 + CAPTURE_HEIGHT_MAP_Y_MARGIN);
        assert_eq!(
            capture._top_view_bounding_box._max.y,
            45.0 + SCENE_TOP_VIEW_HEIGHT_MARGIN
        );
        assert_ne!(*capture.get_shadow_view_projection(), terrain_vp);

        // WaitingSceneTopViewReadback does not block scene load completion, gates readback frame,
        // and coalesces concurrent recapture requests without clobbering the in-flight readback
        capture._state = CaptureHeightMapState::WaitingSceneTopViewReadback { _target_frame: 20 };
        assert!(capture.is_capture_height_map_complete());
        assert!(!capture.need_to_read_back_height_map(19));
        assert!(capture.need_to_read_back_height_map(20));
        capture.request_scene_top_view();
        assert_eq!(
            capture.get_state(),
            CaptureHeightMapState::WaitingSceneTopViewReadback { _target_frame: 20 }
        );
        assert!(capture._pending_scene_top_view_recapture);

        // Reset returns cleanly to Idle and clears coalesced recapture flag
        capture.reset_capture_height_map();
        assert_eq!(capture.get_state(), CaptureHeightMapState::Idle);
        assert!(!capture._pending_scene_top_view_recapture);
        assert!(capture.is_capture_height_map_complete());
        assert!(!capture.need_to_read_back_height_map(100));
    }

    #[test]
    fn test_capture_height_map_projection_matches_terrain_bounding_box() {
        let mut capture = CaptureHeightMap::create_capture_height_map(uuid::Uuid::new_v4());
        let bbox = BoundingBox::create_bounding_box(&Vector3::new(-40.0, -5.0, -40.0), &Vector3::new(60.0, 35.0, 60.0));
        capture.update_capture_height_map(bbox.clone(), -10.0);

        let vp = capture.get_shadow_view_projection();
        let expanded_min_y = capture._bounding_box._min.y;
        let expanded_height = capture._bounding_box._max.y - expanded_min_y;
        let p_center = vp * Vector4::new(bbox._center.x, bbox._center.y, bbox._center.z, 1.0);
        let p_top = vp * Vector4::new(bbox._center.x, bbox._max.y, bbox._center.z, 1.0);
        let p_bottom = vp * Vector4::new(bbox._center.x, bbox._min.y, bbox._center.z, 1.0);
        let p_min_x = vp * Vector4::new(bbox._min.x, bbox._center.y, bbox._center.z, 1.0);
        let p_max_x = vp * Vector4::new(bbox._max.x, bbox._center.y, bbox._center.z, 1.0);

        // Center projects to NDC (0, 0, 0.5)
        assert!(p_center.x.abs() < 1e-4, "center x={}", p_center.x);
        assert!(p_center.y.abs() < 1e-4, "center y={}", p_center.y);
        assert!((p_center.z - 0.5).abs() < 1e-4, "center z={}", p_center.z);
        // Reverse-Z top-down projection stays strictly inside (0, 1) and reconstructs world Y accurately
        assert!(p_top.z > 0.0 && p_top.z < 1.0, "top z={}", p_top.z);
        assert!(p_bottom.z > 0.0 && p_bottom.z < 1.0, "bottom z={}", p_bottom.z);
        assert!((expanded_min_y + p_top.z * expanded_height - bbox._max.y).abs() < 1e-4);
        assert!((expanded_min_y + p_bottom.z * expanded_height - bbox._min.y).abs() < 1e-4);
        // X extents map tightly to [-1, 1]
        assert!((p_min_x.x.abs() - 1.0).abs() < 1e-4, "min_x={}", p_min_x.x);
        assert!((p_max_x.x.abs() - 1.0).abs() < 1e-4, "max_x={}", p_max_x.x);
    }

    #[test]
    fn test_flat_tile_terrain_never_clips_at_z_bounds() {
        let mut capture = CaptureHeightMap::create_capture_height_map(uuid::Uuid::new_v4());
        // Matches test_assets 7x7 TileGround_01 grid (top surface entirely at Y = 1.0)
        let bbox = BoundingBox::create_bounding_box(&Vector3::new(-35.0, 0.0, -35.0), &Vector3::new(35.0, 1.0, 35.0));
        capture.update_capture_height_map(bbox, -100.0);

        let vp = capture.get_shadow_view_projection();
        let min_y = capture._bounding_box._min.y;
        let height_span = capture._bounding_box._max.y - min_y;
        for &x in &[-35.0_f32, 0.0, 35.0] {
            for &z in &[-35.0_f32, 0.0, 35.0] {
                let top = vp * Vector4::new(x, 1.0, z, 1.0);
                assert!(
                    top.z > 0.01 && top.z < 0.99,
                    "corner ({x}, 1.0, {z}) clipped: ndc_z={}",
                    top.z
                );
                let reconstructed = min_y + top.z * height_span;
                assert!(
                    (reconstructed - 1.0).abs() < 1e-4,
                    "corner ({x}, 1.0, {z}) height mismatch: {reconstructed}"
                );
            }
        }
    }

    #[test]
    fn test_on_render_targets_recreated_state_transitions() {
        let mut capture = CaptureHeightMap::create_capture_height_map(uuid::Uuid::new_v4());

        // Idle -> PendingSceneTopView so recreated GPU CaptureHeightMap/CaptureNormalMap re-render immediately
        capture._state = CaptureHeightMapState::Idle;
        capture.on_render_targets_recreated();
        assert_eq!(capture.get_state(), CaptureHeightMapState::PendingSceneTopView);
        assert!(capture.is_capture_height_map_complete());
        assert!(!capture.need_to_render_height_map());

        // Stage 2 states stay/return to PendingSceneTopView
        capture._state = CaptureHeightMapState::PendingSceneTopView;
        capture.on_render_targets_recreated();
        assert_eq!(capture.get_state(), CaptureHeightMapState::PendingSceneTopView);

        capture._state = CaptureHeightMapState::RenderingSceneTopView;
        capture.on_render_targets_recreated();
        assert_eq!(capture.get_state(), CaptureHeightMapState::PendingSceneTopView);

        capture._state = CaptureHeightMapState::WaitingSceneTopViewReadback { _target_frame: 25 };
        capture._pending_scene_top_view_recapture = true;
        capture.on_render_targets_recreated();
        assert_eq!(capture.get_state(), CaptureHeightMapState::PendingSceneTopView);
        assert!(!capture._pending_scene_top_view_recapture);
        assert!(!capture.need_to_read_back_height_map(25));
        assert!(capture.is_capture_height_map_complete());

        // Stage 1 states (including WaitingTerrainReadback) restart PendingTerrainCapture so readback never reads empty targets
        capture._state = CaptureHeightMapState::PendingTerrainCapture;
        capture.on_render_targets_recreated();
        assert_eq!(capture.get_state(), CaptureHeightMapState::PendingTerrainCapture);

        capture._state = CaptureHeightMapState::RenderingTerrain;
        capture.on_render_targets_recreated();
        assert_eq!(capture.get_state(), CaptureHeightMapState::PendingTerrainCapture);

        capture._state = CaptureHeightMapState::WaitingTerrainReadback { _target_frame: 10 };
        capture.on_render_targets_recreated();
        assert_eq!(capture.get_state(), CaptureHeightMapState::PendingTerrainCapture);
        assert!(!capture.need_to_read_back_height_map(10));
        assert!(!capture.is_capture_height_map_complete());
    }
}
