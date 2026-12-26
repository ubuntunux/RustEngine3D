use std::collections::HashMap;
use std::rc::Rc;

use crate::constants::{
    COLLISION_BLOCK_SIZE, DISTANCE_CULL_FACTOR, INSTANCING_BLOCK_SIZE, MAX_FRAME_COUNT, MAX_LOCAL_LIGHT_PROBES,
    MAX_POINT_LIGHTS, MAX_SPOT_LIGHTS, MAX_TRANSFORM_COUNT,
};
use crate::core::engine_service_locator::{
    get_effect_manager, get_effect_manager_mut, get_engine_resources, get_engine_resources_mut, get_renderer_data_mut,
};
use crate::effect::effect_data::{EffectCreateInfo, EffectInstance};
use crate::renderer::push_constants::PushConstantParameter;
use crate::renderer::renderer_data::RenderObjectType;
use crate::scene::bounding_box::BoundingBox;
use crate::scene::camera::{CameraCreateInfo, CameraObjectData};
use crate::scene::capture_height_map::{CaptureHeightMap, CaptureHeightMapState};
use crate::scene::collision::{COLLISION_LAYER_DEFAULT, CollisionMask, CollisionType};
use crate::scene::height_map::HeightMapData;
use crate::scene::light::{
    DirectionalLight, DirectionalLightCreateInfo, LightData, LocalLightProbe, LocalLightProbeCreateInfo,
    LocalLightingData, PointLight, PointLightCreateInfo, PointLights, SpotLight, SpotLightCreateInfo,
};
use crate::scene::mesh::MeshData;
use crate::scene::model::ModelData;
use crate::scene::render_element::{RenderElementData, RenderElementInfo};
use crate::scene::render_object::{RenderObjectCreateInfo, RenderObjectData, SceneObjectType};
use crate::scene::transform_object::{TransformStorage, TransformSystem};
use crate::utilities::math;
use crate::utilities::system::{RcRefCell, newRcRefCell, ptr_as_mut, ptr_as_ref};
use crate::{begin_block, constants};
use nalgebra::{Matrix4, Vector2, Vector3, Vector4};
use serde::{Deserialize, Serialize};
use uuid::Uuid;

pub type CameraObjectMap = HashMap<SceneObjectID, Rc<CameraObjectData>>;
pub type DirectionalLightObjectMap = HashMap<SceneObjectID, RcRefCell<DirectionalLight>>;
pub type PointLightObjectMap = HashMap<SceneObjectID, RcRefCell<PointLight>>;
pub type SpotLightObjectMap = HashMap<SceneObjectID, RcRefCell<SpotLight>>;
pub type LocalLightProbeMap = HashMap<SceneObjectID, RcRefCell<LocalLightProbe>>;
pub type RenderObjectInstancingMap<'a> = HashMap<RenderObjectInstanceKey<'a>, RcRefCell<RenderObjectData<'a>>>;
pub type RenderObjectMap<'a> = HashMap<SceneObjectID, RcRefCell<RenderObjectData<'a>>>;
pub type RenderObjectCreateInfoMap = HashMap<String, RenderObjectCreateInfo>;
pub type CollisionObjectMap<'a> = HashMap<CollisionObjectKey, Vec<RcRefCell<RenderObjectData<'a>>>>;

pub type SceneObjectID = Uuid;

#[derive(Copy, Clone, Debug, Default, Hash, Eq, PartialEq)]
pub struct CollisionObjectKey {
    pub _indices: Vector3<i32>,
}

impl CollisionObjectKey {
    pub fn new(x: i32, y: i32, z: i32) -> Self {
        CollisionObjectKey {
            _indices: Vector3::new(x, y, z),
        }
    }

    pub fn from_position(position: &Vector3<f32>) -> Self {
        CollisionObjectKey {
            _indices: Vector3::new(
                (position.x / COLLISION_BLOCK_SIZE) as i32,
                (position.y / COLLISION_BLOCK_SIZE) as i32,
                (position.z / COLLISION_BLOCK_SIZE) as i32,
            ),
        }
    }
}

#[derive(Hash, Debug, Clone, Eq, PartialEq)]
pub struct RenderObjectInstanceKey<'a> {
    pub _model_ptr: *const ModelData<'a>,
    pub _is_render_camera: bool,
    pub _is_render_shadow: bool,
    pub _is_render_height_map: bool,
    pub _is_translucent: bool,
    pub _instancing_block_indices: Vector3<i32>,
}

#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct BoundBoxInstanceData {
    pub _transform: Matrix4<f32>,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
#[serde(default)]
pub struct SceneDataCreateInfo {
    pub _sea_height: f32,
    pub _cameras: HashMap<String, CameraCreateInfo>,
    pub _directional_lights: HashMap<String, DirectionalLightCreateInfo>,
    pub _point_lights: HashMap<String, PointLightCreateInfo>,
    pub _spot_lights: HashMap<String, SpotLightCreateInfo>,
    pub _local_light_probes: HashMap<String, LocalLightProbeCreateInfo>,
    pub _effects: HashMap<String, EffectCreateInfo>,
    pub _static_objects: RenderObjectCreateInfoMap,
    pub _skeletal_objects: RenderObjectCreateInfoMap,
}

pub struct SceneManager<'a> {
    pub _window_size: Vector2<i32>,
    pub _scene_name: String,
    pub _sea_height: f32,
    pub _main_camera: Option<Rc<CameraObjectData>>,
    pub _main_light: Option<RcRefCell<DirectionalLight>>,
    pub _light_probe_cameras: Vec<RcRefCell<CameraObjectData>>,
    pub _camera_object_map: CameraObjectMap,
    pub _capture_height_map: Box<CaptureHeightMap<'a>>,
    pub _directional_light_object_map: DirectionalLightObjectMap,
    pub _point_light_object_map: PointLightObjectMap,
    pub _render_point_lights: PointLights,
    pub _render_point_light_count: i32,
    pub _render_shadow_point_light_count: i32,
    pub _spot_light_object_map: SpotLightObjectMap,
    pub _local_light_probe_map: LocalLightProbeMap,
    pub _render_local_lighting_data: LocalLightingData,
    pub _dynamic_update_object_map: RenderObjectMap<'a>,
    pub _collision_object_map: CollisionObjectMap<'a>,
    pub _collision_object_key_map: HashMap<SceneObjectID, Vec<CollisionObjectKey>>,
    pub _static_render_object_instancing_map: RenderObjectInstancingMap<'a>,
    pub _static_render_object_map: RenderObjectMap<'a>,
    pub _skeletal_render_object_map: RenderObjectMap<'a>,
    pub _static_render_elements: Vec<RenderElementData<'a>>,
    pub _static_translucent_render_elements: Vec<RenderElementData<'a>>,
    pub _static_shadow_render_elements: Vec<RenderElementData<'a>>,
    pub _skeletal_render_elements: Vec<RenderElementData<'a>>,
    pub _skeletal_translucent_render_elements: Vec<RenderElementData<'a>>,
    pub _skeletal_shadow_render_elements: Vec<RenderElementData<'a>>,
    pub _render_element_transform_count: usize,
    pub _render_element_transform_offset_count: usize,
    pub _render_element_transform_matrices: Vec<Matrix4<f32>>,
    pub _render_element_transform_offsets: Vec<Vector4<i32>>,
    pub _bound_boxes: Vec<BoundBoxInstanceData>,
    pub _frame_count_for_refresh_light_probe: i32,
    pub _transform_storage: TransformStorage,
}

// Implementation
impl SceneDataCreateInfo {
    pub fn is_empty(&self) -> bool {
        self._cameras.is_empty()
            && self._directional_lights.is_empty()
            && self._point_lights.is_empty()
            && self._spot_lights.is_empty()
            && self._local_light_probes.is_empty()
            && self._effects.is_empty()
            && self._static_objects.is_empty()
            && self._skeletal_objects.is_empty()
    }
}

impl Default for SceneDataCreateInfo {
    fn default() -> SceneDataCreateInfo {
        SceneDataCreateInfo {
            _sea_height: 0.0,
            _cameras: HashMap::new(),
            _directional_lights: HashMap::new(),
            _point_lights: HashMap::new(),
            _spot_lights: HashMap::new(),
            _local_light_probes: HashMap::new(),
            _effects: HashMap::new(),
            _static_objects: HashMap::new(),
            _skeletal_objects: HashMap::new(),
        }
    }
}

impl<'a> SceneManager<'a> {
    pub fn are_all_render_objects_ready(&self) -> bool {
        for render_object in self._static_render_object_map.values() {
            if !render_object.borrow().is_ready() {
                return false;
            }
        }
        for render_object in self._skeletal_render_object_map.values() {
            if !render_object.borrow().is_ready() {
                return false;
            }
        }
        true
    }

    pub fn get_render_objects_ready_counts(&self) -> (usize, usize) {
        let mut ready = 0;
        let mut total = 0;
        for render_object in self._static_render_object_map.values() {
            total += 1;
            if render_object.borrow().is_ready() {
                ready += 1;
            }
        }
        for render_object in self._skeletal_render_object_map.values() {
            total += 1;
            if render_object.borrow().is_ready() {
                ready += 1;
            }
        }
        (ready, total)
    }

    pub fn are_essential_render_objects_ready(&self) -> bool {
        for render_object in self._static_render_object_map.values() {
            let obj = render_object.borrow();
            if obj._scene_object_type == SceneObjectType::Terrain && !obj.is_ready() {
                return false;
            }
        }
        true
    }

    pub fn is_essential_load_complete(&self) -> bool {
        if !self.are_essential_render_objects_ready() {
            return false;
        }
        self._capture_height_map.is_capture_height_map_complete()
    }

    pub fn is_load_complete(&self) -> bool {
        if crate::core::engine_service_locator::is_engine_core_valid() {
            let engine_resources = crate::core::engine_service_locator::get_engine_resources();
            if engine_resources.get_pending_async_count() > 0 {
                return false;
            }
        }
        if !self.are_all_render_objects_ready() {
            return false;
        }
        self._capture_height_map.is_capture_height_map_complete()
    }
    pub fn get_main_camera(&self) -> &CameraObjectData {
        self._main_camera.as_ref().unwrap().as_ref()
    }
    pub fn get_main_camera_mut(&self) -> &mut CameraObjectData {
        ptr_as_mut(self._main_camera.as_ref().unwrap().as_ref())
    }
    pub fn get_main_light(&self) -> &RcRefCell<DirectionalLight> {
        &self._main_light.as_ref().unwrap()
    }
    pub fn get_maybe_main_light(&self) -> Option<&RcRefCell<DirectionalLight>> {
        self._main_light.as_ref()
    }
    pub fn get_render_point_lights(&self) -> &PointLights {
        &self._render_point_lights
    }
    pub fn get_render_point_light_count(&self) -> i32 {
        self._render_point_light_count
    }
    pub fn get_render_shadow_point_light_count(&self) -> i32 {
        self._render_shadow_point_light_count
    }
    pub fn get_render_local_lighting_data(&self) -> &LocalLightingData {
        &self._render_local_lighting_data
    }
    pub fn get_light_probe_camera(&self, index: usize) -> &RcRefCell<CameraObjectData> {
        &self._light_probe_cameras[index]
    }
    pub fn get_capture_height_map(&self) -> &CaptureHeightMap<'a> {
        self._capture_height_map.as_ref()
    }
    pub fn get_capture_height_map_mut(&self) -> &mut CaptureHeightMap<'a> {
        ptr_as_mut(self._capture_height_map.as_ref())
    }
    pub fn request_terrain_height_map_capture(&mut self) {
        self._capture_height_map.request_terrain_capture();
    }
    pub fn request_scene_top_view_capture(&mut self) {
        self._capture_height_map.request_scene_top_view();
    }
    pub fn on_render_targets_recreated(&mut self) {
        self._capture_height_map.on_render_targets_recreated();
    }
    pub fn get_height_map_data(&self) -> &HeightMapData {
        &self._capture_height_map._height_map_data
    }
    pub fn get_height_map_collision_point(
        &self,
        start_pos: &Vector3<f32>,
        dir: &Vector3<f32>,
        limit_dist: f32,
        padding: f32,
        collision_point: &mut Vector3<f32>,
    ) -> bool {
        self._capture_height_map._height_map_data.get_collision_point(
            start_pos,
            dir,
            limit_dist,
            padding,
            collision_point,
        )
    }
    pub fn get_height_bilinear(&self, pos: &Vector3<f32>, lod: usize) -> f32 {
        self._capture_height_map._height_map_data.get_height_bilinear(pos, lod)
    }
    pub fn get_height_point(&self, pos: &Vector3<f32>, lod: usize) -> f32 {
        self._capture_height_map._height_map_data.get_height_point(pos, lod)
    }
    pub fn get_static_render_elements(&self) -> &Vec<RenderElementData<'a>> {
        &self._static_render_elements
    }
    pub fn get_static_translucent_render_elements(&self) -> &Vec<RenderElementData<'a>> {
        &self._static_translucent_render_elements
    }
    pub fn get_static_shadow_render_elements(&self) -> &Vec<RenderElementData<'a>> {
        &self._static_shadow_render_elements
    }
    pub fn get_skeletal_render_elements(&self) -> &Vec<RenderElementData<'a>> {
        &self._skeletal_render_elements
    }
    pub fn get_skeletal_translucent_render_elements(&self) -> &Vec<RenderElementData<'a>> {
        &self._skeletal_translucent_render_elements
    }
    pub fn get_skeletal_shadow_render_elements(&self) -> &Vec<RenderElementData<'a>> {
        &self._skeletal_shadow_render_elements
    }
    pub fn get_render_element_transform_count(&self) -> usize {
        self._render_element_transform_count
    }
    pub fn get_render_element_transform_offset_count(&self) -> usize {
        self._render_element_transform_offset_count
    }
    pub fn get_render_element_transform_matrices(&self) -> &Vec<Matrix4<f32>> {
        &self._render_element_transform_matrices
    }
    pub fn get_render_element_transform_offsets(&self) -> &Vec<Vector4<i32>> {
        &self._render_element_transform_offsets
    }
    pub fn get_bound_boxes(&self) -> &Vec<BoundBoxInstanceData> {
        &self._bound_boxes
    }
    pub fn create_scene_manager() -> Box<SceneManager<'a>> {
        Box::new(SceneManager {
            _window_size: Vector2::new(1024, 768),
            _scene_name: String::new(),
            _sea_height: 0.0,
            _main_camera: None,
            _main_light: None,
            _light_probe_cameras: Vec::new(),
            _camera_object_map: HashMap::new(),
            _capture_height_map: Box::new(CaptureHeightMap::default()),
            _directional_light_object_map: HashMap::new(),
            _point_light_object_map: HashMap::new(),
            _render_point_lights: PointLights::default(),
            _render_point_light_count: 0,
            _render_shadow_point_light_count: 0,
            _spot_light_object_map: HashMap::new(),
            _local_light_probe_map: HashMap::new(),
            _render_local_lighting_data: LocalLightingData::default(),
            _dynamic_update_object_map: HashMap::new(),
            _collision_object_map: HashMap::new(),
            _collision_object_key_map: HashMap::new(),
            _static_render_object_instancing_map: HashMap::new(),
            _static_render_object_map: HashMap::new(),
            _skeletal_render_object_map: HashMap::new(),
            _static_render_elements: Vec::new(),
            _static_translucent_render_elements: Vec::new(),
            _static_shadow_render_elements: Vec::new(),
            _skeletal_render_elements: Vec::new(),
            _skeletal_translucent_render_elements: Vec::new(),
            _skeletal_shadow_render_elements: Vec::new(),
            _render_element_transform_count: 0,
            _render_element_transform_offset_count: 0,
            _render_element_transform_matrices: vec![Matrix4::identity(); MAX_TRANSFORM_COUNT],
            _render_element_transform_offsets: vec![Vector4::zeros(); MAX_TRANSFORM_COUNT],
            _bound_boxes: Vec::new(),
            _frame_count_for_refresh_light_probe: 0,
            _transform_storage: TransformStorage::new(),
        })
    }

    pub fn initialize_scene_manager(&mut self, window_size: &Vector2<i32>) {
        let default_camera = self.add_camera_object(&String::from("default_camera"), &CameraCreateInfo::default());
        let default_light =
            self.add_light_object(&String::from("default_light"), &DirectionalLightCreateInfo::default());

        let light_probe_camera_create_info = CameraCreateInfo {
            fov: 90.0,
            window_size: Vector2::new(constants::LIGHT_PROBE_SIZE as i32, constants::LIGHT_PROBE_SIZE as i32),
            enable_jitter: false,
            ..Default::default()
        };
        let light_probe_cameras = vec![
            newRcRefCell(CameraObjectData::create_camera_object_data(
                self.generate_object_id(),
                &String::from("light_probe_camera0"),
                &light_probe_camera_create_info,
            )),
            newRcRefCell(CameraObjectData::create_camera_object_data(
                self.generate_object_id(),
                &String::from("light_probe_camera1"),
                &light_probe_camera_create_info,
            )),
            newRcRefCell(CameraObjectData::create_camera_object_data(
                self.generate_object_id(),
                &String::from("light_probe_camera2"),
                &light_probe_camera_create_info,
            )),
            newRcRefCell(CameraObjectData::create_camera_object_data(
                self.generate_object_id(),
                &String::from("light_probe_camera3"),
                &light_probe_camera_create_info,
            )),
            newRcRefCell(CameraObjectData::create_camera_object_data(
                self.generate_object_id(),
                &String::from("light_probe_camera4"),
                &light_probe_camera_create_info,
            )),
            newRcRefCell(CameraObjectData::create_camera_object_data(
                self.generate_object_id(),
                &String::from("light_probe_camera5"),
                &light_probe_camera_create_info,
            )),
        ];
        let capture_height_map = Box::new(CaptureHeightMap::create_capture_height_map(self.generate_object_id()));

        // assign
        self._main_camera = Some(default_camera);
        self._main_light = Some(default_light);
        self._capture_height_map = capture_height_map;
        self._light_probe_cameras = light_probe_cameras;

        // done
        self.update_window_size(window_size.x, window_size.y);
    }
    pub fn get_sea_height(&self) -> f32 {
        self._sea_height
    }
    pub fn get_dead_zone_height(&self) -> f32 {
        self._sea_height - 5.0
    }
    pub fn generate_object_id(&self) -> Uuid {
        Uuid::new_v4()
    }
    pub fn add_camera_object(
        &mut self,
        object_name: &str,
        camera_create_info: &CameraCreateInfo,
    ) -> Rc<CameraObjectData> {
        let object_id = self.generate_object_id();
        let camera_object_data = Rc::new(CameraObjectData::create_camera_object_data(
            object_id,
            &String::from(object_name),
            camera_create_info,
        ));
        self._camera_object_map.insert(object_id, camera_object_data.clone());
        camera_object_data
    }
    pub fn add_light_object(
        &mut self,
        object_name: &str,
        light_create_info: &DirectionalLightCreateInfo,
    ) -> RcRefCell<DirectionalLight> {
        let object_id = self.generate_object_id();
        let light_object_data = newRcRefCell(DirectionalLight::create_directional_light(
            object_id,
            &String::from(object_name),
            light_create_info,
        ));
        self._directional_light_object_map.insert(object_id, light_object_data.clone());
        light_object_data
    }
    pub fn add_point_light_object(
        &mut self,
        object_name: &str,
        light_create_info: &PointLightCreateInfo,
    ) -> RcRefCell<PointLight> {
        let object_id = self.generate_object_id();
        let light_object_data = newRcRefCell(PointLight::create_point_light(
            object_id,
            &String::from(object_name),
            light_create_info,
        ));
        self._point_light_object_map.insert(object_id, light_object_data.clone());
        light_object_data
    }
    pub fn remove_point_light_object(&mut self, object_id: SceneObjectID) {
        self._point_light_object_map.remove(&object_id);
    }
    pub fn add_spot_light_object(
        &mut self,
        object_name: &str,
        light_create_info: &SpotLightCreateInfo,
    ) -> RcRefCell<SpotLight> {
        let object_id = self.generate_object_id();
        let spot_light = newRcRefCell(SpotLight::create_spot_light(
            object_id,
            &String::from(object_name),
            light_create_info,
        ));
        self._spot_light_object_map.insert(object_id, spot_light.clone());
        spot_light
    }
    pub fn remove_spot_light_object(&mut self, object_id: SceneObjectID) {
        self._spot_light_object_map.remove(&object_id);
    }
    pub fn add_local_light_probe(
        &mut self,
        probe_name: &str,
        probe_create_info: &LocalLightProbeCreateInfo,
    ) -> RcRefCell<LocalLightProbe> {
        let object_id = self.generate_object_id();
        let probe = newRcRefCell(LocalLightProbe::create_local_light_probe(
            object_id,
            &String::from(probe_name),
            probe_create_info,
        ));
        self._local_light_probe_map.insert(object_id, probe.clone());
        probe
    }
    pub fn remove_local_light_probe(&mut self, object_id: SceneObjectID) {
        self._local_light_probe_map.remove(&object_id);
    }
    pub fn collect_collision_objects(&self, bound_min: &Vector3<f32>, bound_max: &Vector3<f32>) -> RenderObjectMap<'a> {
        self.collect_collision_objects_with_mask(bound_min, bound_max, COLLISION_LAYER_DEFAULT)
    }
    pub fn collect_collision_objects_with_mask(
        &self,
        bound_min: &Vector3<f32>,
        bound_max: &Vector3<f32>,
        layer_mask: CollisionMask,
    ) -> RenderObjectMap<'a> {
        let mut collision_object_map: RenderObjectMap<'a> = HashMap::new();
        let key_min = CollisionObjectKey::from_position(&bound_min);
        let key_max = CollisionObjectKey::from_position(&bound_max);
        for z in key_min._indices.z..(key_max._indices.z + 1) {
            for y in key_min._indices.y..(key_max._indices.y + 1) {
                for x in key_min._indices.x..(key_max._indices.x + 1) {
                    if let Some(collision_objects) = self._collision_object_map.get(&CollisionObjectKey::new(x, y, z)) {
                        for collision_object in collision_objects.iter() {
                            let obj = collision_object.borrow();
                            if obj._collision.matches_layer_mask(layer_mask) {
                                collision_object_map.insert(obj.get_object_id(), collision_object.clone());
                            }
                        }
                    }
                }
            }
        }
        collision_object_map
    }
    pub fn raycast_collision_objects(
        &self,
        origin: &Vector3<f32>,
        dir: &Vector3<f32>,
        max_distance: f32,
        layer_mask: CollisionMask,
    ) -> Option<(RcRefCell<RenderObjectData<'a>>, f32)> {
        if max_distance <= 0.0 || dir.magnitude_squared() <= 1e-12 {
            return None;
        }
        let end_point = origin + dir * max_distance;
        let bound_min = math::get_min(origin, &end_point);
        let bound_max = math::get_max(origin, &end_point);
        let candidates = self.collect_collision_objects_with_mask(&bound_min, &bound_max, layer_mask);

        let mut closest_hit: Option<(RcRefCell<RenderObjectData<'a>>, f32)> = None;
        let mut closest_dist = max_distance;
        for candidate in candidates.values() {
            let hit_dist = candidate.borrow()._collision.collide_ray_with_mask(origin, dir, layer_mask);
            if let Some(dist) = hit_dist {
                if dist <= closest_dist {
                    closest_dist = dist;
                    closest_hit = Some((candidate.clone(), dist));
                }
            }
        }
        closest_hit
    }
    pub fn register_collision_object(&mut self, object: &RcRefCell<RenderObjectData<'a>>) {
        if object.borrow().get_collision_type() != CollisionType::NONE {
            let key_min = CollisionObjectKey::from_position(&object.borrow()._collision._bounding_box._min);
            let key_max = CollisionObjectKey::from_position(&object.borrow()._collision._bounding_box._max);
            for z in key_min._indices.z..(key_max._indices.z + 1) {
                for y in key_min._indices.y..(key_max._indices.y + 1) {
                    for x in key_min._indices.x..(key_max._indices.x + 1) {
                        let new_key = CollisionObjectKey::new(x, y, z);
                        if let Some(collision_objects) = self._collision_object_map.get_mut(&new_key) {
                            collision_objects.push(object.clone());
                        } else {
                            self._collision_object_map.insert(new_key, vec![object.clone()]);
                        }

                        let scene_object_id = object.borrow().get_object_id();
                        if let Some(collision_object_keys) = self._collision_object_key_map.get_mut(&scene_object_id) {
                            collision_object_keys.push(new_key);
                        } else {
                            self._collision_object_key_map.insert(scene_object_id, vec![new_key]);
                        }
                    }
                }
            }
            if crate::core::engine_service_locator::is_engine_core_valid() {
                let obj = object.borrow();
                let compound = obj.get_compound_collisions();
                let physics = crate::core::engine_service_locator::get_physics_world_mut();
                if !compound.is_empty() {
                    physics.register_static_object_collisions(obj.get_object_id(), compound);
                } else {
                    physics.register_static_object(obj.get_object_id(), &obj._collision);
                }
            }
        }
    }
    pub fn unregister_collision_object(&mut self, object_id: &SceneObjectID) {
        if let Some(keys) = self._collision_object_key_map.remove(&object_id) {
            for key in keys {
                if let Some(collision_objects) = self._collision_object_map.get_mut(&key) {
                    for (i, collision_object) in collision_objects.iter().enumerate() {
                        if collision_object.borrow().get_object_id() == *object_id {
                            collision_objects.remove(i);
                            break;
                        }
                    }
                }
            }
        }
        if crate::core::engine_service_locator::is_engine_core_valid() {
            crate::core::engine_service_locator::get_physics_world_mut().unregister_static_object(*object_id);
        }
    }
    pub fn get_dynamic_update_objects(&self) -> &RenderObjectMap<'a> {
        &self._dynamic_update_object_map
    }
    pub fn register_dynamic_update_object(&mut self, object: &RcRefCell<RenderObjectData<'a>>) {
        self._dynamic_update_object_map.insert(object.borrow().get_object_id(), object.clone());
    }
    pub fn unregister_dynamic_update_object(&mut self, object_id: &SceneObjectID) {
        self._dynamic_update_object_map.remove(&object_id);
    }
    pub fn add_dynamic_render_object(
        &mut self,
        object_name: &str,
        render_object_create_info: &RenderObjectCreateInfo,
        collision_type: Option<CollisionType>,
    ) -> RcRefCell<RenderObjectData<'a>> {
        let is_dynamic_update_object: bool = true;
        self.add_static_render_object_internal(
            object_name,
            render_object_create_info,
            collision_type,
            is_dynamic_update_object,
        )
    }
    pub fn add_static_render_object(
        &mut self,
        object_name: &str,
        render_object_create_info: &RenderObjectCreateInfo,
    ) -> RcRefCell<RenderObjectData<'a>> {
        let custom_collision_type: Option<CollisionType>;
        let is_dynamic_update_object: bool = false;

        match render_object_create_info._scene_object_type {
            SceneObjectType::Default | SceneObjectType::Collision | SceneObjectType::CameraCollision => {
                custom_collision_type = None;
            }
            SceneObjectType::NoCollision | SceneObjectType::Terrain => {
                custom_collision_type = Some(CollisionType::NONE);
            }
        }

        self.add_static_render_object_internal(
            object_name,
            render_object_create_info,
            custom_collision_type,
            is_dynamic_update_object,
        )
    }
    pub fn add_static_render_object_internal(
        &mut self,
        object_name: &str,
        render_object_create_info: &RenderObjectCreateInfo,
        custom_collision_type: Option<CollisionType>,
        is_dynamic_update_object: bool,
    ) -> RcRefCell<RenderObjectData<'a>> {
        let object_id = self.generate_object_id();
        let is_terrain = render_object_create_info._scene_object_type == SceneObjectType::Terrain;
        if is_terrain {
            get_engine_resources().load_model_resources_sync(&render_object_create_info._model_data_name);
        } else {
            let model_data = get_engine_resources().get_model_data(&render_object_create_info._model_data_name);
            get_engine_resources().request_model_resources(&model_data.borrow());
        }
        let model_data = get_engine_resources().get_model_data(&render_object_create_info._model_data_name);
        let (mut render_object_data_obj, transform_object_data) = RenderObjectData::create_render_object_data(
            object_id,
            &String::from(object_name),
            model_data,
            &render_object_create_info,
            custom_collision_type,
        );

        let entity_id = self._transform_storage.register(transform_object_data);
        render_object_data_obj.set_entity_id(entity_id);

        let render_object_data = newRcRefCell(render_object_data_obj);
        render_object_data.borrow_mut().initialize_render_object_data();
        if is_terrain {
            render_object_data.borrow_mut().check_and_update_ready_state();
        }

        // register a collision object
        if render_object_data.borrow().get_collision_type() != CollisionType::NONE {
            self.register_collision_object(&render_object_data);
        }

        // register render object
        if is_dynamic_update_object {
            self.register_dynamic_update_object(&render_object_data);
            self._static_render_object_map.insert(object_id, render_object_data.clone());
        } else {
            // auto instancing
            let render_object_data_ref = render_object_data.borrow();
            let instance_key = RenderObjectInstanceKey {
                _model_ptr: render_object_data_ref.get_model_data().as_ptr(),
                _is_render_camera: render_object_data_ref.is_render_camera(),
                _is_render_shadow: render_object_data_ref.is_render_shadow(),
                _is_render_height_map: render_object_data_ref.is_render_height_map(),
                _is_translucent: render_object_data_ref.is_translucent(),
                _instancing_block_indices: Vector3::new(
                    (render_object_create_info._position.x / INSTANCING_BLOCK_SIZE) as i32,
                    (render_object_create_info._position.y / INSTANCING_BLOCK_SIZE) as i32,
                    (render_object_create_info._position.z / INSTANCING_BLOCK_SIZE) as i32,
                ),
            };

            let instancing_render_object: RcRefCell<RenderObjectData<'a>> = if let Some(find_object) =
                self._static_render_object_instancing_map.get(&instance_key)
            {
                find_object.clone()
            } else {
                let new_instancing_object_id = self.generate_object_id();
                let (mut new_instancing_obj, instancing_transform) = RenderObjectData::create_render_object_data(
                    new_instancing_object_id,
                    &String::from(object_name),
                    render_object_data_ref.get_model_data(),
                    &RenderObjectCreateInfo {
                        _scene_object_type: render_object_create_info._scene_object_type,
                        _model_data_name: render_object_create_info._model_data_name.clone(),
                        _position: Vector3::zeros(),
                        _rotation: Vector3::zeros(),
                        _scale: Vector3::new(1.0, 1.0, 1.0),
                        _is_translucent: render_object_create_info._is_translucent,
                    },
                    custom_collision_type,
                );

                let entity_id = self._transform_storage.register(instancing_transform);
                new_instancing_obj.set_entity_id(entity_id);

                let new_instancing_render_object = newRcRefCell(new_instancing_obj);
                new_instancing_render_object.borrow_mut().initialize_render_object_data();

                self._static_render_object_map.insert(new_instancing_object_id, new_instancing_render_object.clone());

                self._static_render_object_instancing_map.insert(instance_key, new_instancing_render_object.clone());

                new_instancing_render_object
            };
            instancing_render_object.borrow_mut().register_instancing_render_object(&render_object_data);
        }

        if !is_terrain && render_object_data.borrow().is_render_scene_top_view() {
            self.request_scene_top_view_capture();
        }

        render_object_data
    }
    pub fn add_skeletal_render_object(
        &mut self,
        object_name: &str,
        render_object_create_info: &RenderObjectCreateInfo,
    ) -> RcRefCell<RenderObjectData<'a>> {
        self.add_skeletal_render_object_with_collision(object_name, render_object_create_info, None)
    }

    pub fn add_skeletal_render_object_with_collision(
        &mut self,
        object_name: &str,
        render_object_create_info: &RenderObjectCreateInfo,
        custom_collision_type: Option<CollisionType>,
    ) -> RcRefCell<RenderObjectData<'a>> {
        let object_id = self.generate_object_id();
        let model_data = get_engine_resources().get_model_data(&render_object_create_info._model_data_name);
        get_engine_resources().request_model_resources(&model_data.borrow());
        let (mut render_object_data_obj, transform_object_data) = RenderObjectData::create_render_object_data(
            object_id,
            &String::from(object_name),
            model_data,
            &render_object_create_info,
            custom_collision_type,
        );

        let entity_id = self._transform_storage.register(transform_object_data);
        render_object_data_obj.set_entity_id(entity_id);

        let render_object_data = newRcRefCell(render_object_data_obj);
        render_object_data.borrow_mut().initialize_render_object_data();
        self.register_dynamic_update_object(&render_object_data);
        self._skeletal_render_object_map.insert(object_id, render_object_data.clone());
        render_object_data
    }

    pub fn add_effect(&mut self, object_name: &str, effect_create_info: &EffectCreateInfo) -> Uuid {
        let effect_data = get_engine_resources().get_effect_data(&effect_create_info._effect_data_name);
        get_effect_manager_mut().create_effect(object_name, effect_create_info, &effect_data)
    }

    pub fn get_static_render_object_map(&self) -> &RenderObjectMap<'a> {
        &self._static_render_object_map
    }

    pub fn update_render_object_data_resources(&mut self) {
        for render_object in self._static_render_object_map.values() {
            render_object.borrow_mut().update_render_object_data_resources();
        }
        for render_object in self._skeletal_render_object_map.values() {
            render_object.borrow_mut().update_render_object_data_resources();
        }
        for render_object in self._static_render_object_instancing_map.values() {
            render_object.borrow_mut().update_render_object_data_resources();
        }
    }

    pub fn get_static_render_object(&self, object_id: SceneObjectID) -> Option<&RcRefCell<RenderObjectData<'a>>> {
        self._static_render_object_map.get(&object_id)
    }

    pub fn remove_static_render_object(&mut self, object_id: SceneObjectID) {
        if let Some(removed_obj) = self._static_render_object_map.remove(&object_id) {
            let obj_ref = removed_obj.borrow();
            if obj_ref._is_render_height_map {
                self.request_terrain_height_map_capture();
            } else if obj_ref.is_render_scene_top_view() {
                self.request_scene_top_view_capture();
            }
        }
        self.unregister_collision_object(&object_id);
        self.unregister_dynamic_update_object(&object_id);
    }

    pub fn get_skeletal_render_object_map(&self) -> &RenderObjectMap<'a> {
        &self._skeletal_render_object_map
    }

    pub fn get_skeletal_render_object(&self, object_id: SceneObjectID) -> Option<&RcRefCell<RenderObjectData<'a>>> {
        self._skeletal_render_object_map.get(&object_id)
    }

    pub fn remove_skeletal_render_object(&mut self, object_id: SceneObjectID) {
        self._skeletal_render_object_map.remove(&object_id);
        self.unregister_collision_object(&object_id);
        self.unregister_dynamic_update_object(&object_id);
    }

    pub fn notify_mesh_loaded(&mut self, mesh_name: &str, loaded_mesh: &RcRefCell<MeshData>) {
        let mut need_recapture_height_map = false;
        let mut need_recapture_scene_top_view = false;
        let mut need_refresh_light_probe = false;

        for static_object in self._static_render_object_map.values() {
            let was_ready = static_object.borrow().is_ready();
            static_object.borrow_mut().notify_mesh_loaded(mesh_name, loaded_mesh);
            let obj_ref = static_object.borrow();
            if !was_ready && obj_ref.is_ready() {
                need_recapture_height_map |= obj_ref._is_render_height_map;
                need_recapture_scene_top_view |= !obj_ref._is_render_height_map && obj_ref.is_render_scene_top_view();
                need_refresh_light_probe |= obj_ref._is_render_camera;
            }
        }

        for skeletal_object in self._skeletal_render_object_map.values() {
            let was_ready = skeletal_object.borrow().is_ready();
            skeletal_object.borrow_mut().notify_mesh_loaded(mesh_name, loaded_mesh);
            let obj_ref = skeletal_object.borrow();
            if !was_ready && obj_ref.is_ready() {
                need_recapture_height_map |= obj_ref._is_render_height_map;
                need_refresh_light_probe |= obj_ref._is_render_camera;
            }
        }

        if need_recapture_height_map {
            self.request_terrain_height_map_capture();
        } else if need_recapture_scene_top_view {
            self.request_scene_top_view_capture();
        }
        if need_refresh_light_probe {
            self.reset_frame_count_for_refresh_light_probe();
        }
    }

    pub fn get_effect(&self, effect_id: Uuid) -> Option<&RcRefCell<EffectInstance<'a>>> {
        get_effect_manager().get_effect(effect_id)
    }

    pub fn initialize_light_probe_cameras(&mut self) {
        let pi = std::f32::consts::PI;
        let half_pi = std::f32::consts::PI * 0.5;
        let rotations: [Vector3<f32>; constants::CUBE_LAYER_COUNT] = [
            Vector3::new(0.0, half_pi, 0.0),
            Vector3::new(0.0, -half_pi, 0.0),
            Vector3::new(-half_pi, 0.0, 0.0),
            Vector3::new(half_pi, 0.0, 0.0),
            Vector3::new(0.0, 0.0, 0.0),
            Vector3::new(0.0, pi, 0.0),
        ];
        for i in 0..constants::CUBE_LAYER_COUNT {
            self._light_probe_cameras[i].borrow_mut()._transform_object.set_rotation(&rotations[i]);
            self._light_probe_cameras[i].borrow_mut()._transform_object.set_scale(&Vector3::new(1.0, 1.0, 1.0));
            self._light_probe_cameras[i].borrow_mut().update_camera_object_data();
        }
    }
    pub fn view_frustum_culling_geometry(
        camera: &CameraObjectData,
        geometry_bound_box: &BoundingBox,
        to_geometry: &Vector3<f32>,
    ) -> bool {
        for plane in camera._view_frustum_planes.iter() {
            let d = plane.dot(&to_geometry);
            if geometry_bound_box._radius < d {
                return true;
            }
        }
        false
    }
    pub fn overlaps_shadow_point_light(
        shadow_point_lights: &[crate::scene::light::PointLightData],
        geometry_bound_box: &BoundingBox,
    ) -> bool {
        for pl in shadow_point_lights.iter() {
            if geometry_bound_box.intersects_sphere(&pl._light_position, pl._radius.max(0.001)) {
                return true;
            }
        }
        false
    }

    pub fn shadow_culling(
        light: &DirectionalLight,
        shadow_point_lights: &[crate::scene::light::PointLightData],
        geometry_bound_box: &BoundingBox,
    ) -> bool {
        let active_count =
            light.get_light_data()._csm_cascade_count.clamp(0, constants::CSM_CASCADE_COUNT as i32) as usize;
        let c = geometry_bound_box._center;
        let e = geometry_bound_box._extents;
        let c4 = Vector4::new(c.x, c.y, c.z, 1.0);
        // Object is visible to shadow map if it overlaps ANY active CSM cascade
        for shadow_view_projection in light.get_csm_view_projections().iter().take(active_count) {
            let clip_center = shadow_view_projection * c4;
            let clip_extents = Vector3::new(
                shadow_view_projection.m11.abs() * e.x
                    + shadow_view_projection.m12.abs() * e.y
                    + shadow_view_projection.m13.abs() * e.z,
                shadow_view_projection.m21.abs() * e.x
                    + shadow_view_projection.m22.abs() * e.y
                    + shadow_view_projection.m23.abs() * e.z,
                shadow_view_projection.m31.abs() * e.x
                    + shadow_view_projection.m32.abs() * e.y
                    + shadow_view_projection.m33.abs() * e.z,
            );
            let minimum = clip_center.xyz() - clip_extents;
            let maximum = clip_center.xyz() + clip_extents;
            let culled = maximum.x < -1.0
                || 1.0 < minimum.x
                || maximum.y < -1.0
                || 1.0 < minimum.y
                || maximum.z < 0.0
                || 1.0 < minimum.z;
            if !culled {
                return false;
            }
        }
        // Or if it overlaps any Dual-Paraboloid shadow-casting point light sphere
        if SceneManager::overlaps_shadow_point_light(shadow_point_lights, geometry_bound_box) {
            return false;
        }
        true
    }

    pub fn compare_render_element_sort_order(
        is_translucent_a: bool,
        camera_distance_sq_a: f32,
        material_ptr_a: usize,
        mesh_ptr_a: usize,
        geometry_ptr_a: usize,
        is_translucent_b: bool,
        camera_distance_sq_b: f32,
        material_ptr_b: usize,
        mesh_ptr_b: usize,
        geometry_ptr_b: usize,
    ) -> std::cmp::Ordering {
        is_translucent_a.cmp(&is_translucent_b).then_with(|| {
            if is_translucent_a {
                camera_distance_sq_b.total_cmp(&camera_distance_sq_a).then_with(|| {
                    (material_ptr_a, mesh_ptr_a, geometry_ptr_a).cmp(&(material_ptr_b, mesh_ptr_b, geometry_ptr_b))
                })
            } else {
                (material_ptr_a, mesh_ptr_a, geometry_ptr_a).cmp(&(material_ptr_b, mesh_ptr_b, geometry_ptr_b))
            }
        })
    }

    pub fn gather_render_elements(
        render_object_type: RenderObjectType,
        camera: &CameraObjectData,
        light: &DirectionalLight,
        shadow_point_lights: &[crate::scene::light::PointLightData],
        render_object_map: &RenderObjectMap<'a>,
        render_elements: &mut Vec<RenderElementData<'a>>,
        translucent_render_elements: &mut Vec<RenderElementData<'a>>,
        render_shadow_elements: &mut Vec<RenderElementData<'a>>,
        capture_height_map_elements: &mut Vec<RenderElementData<'a>>,
        transform_offset_index: &mut usize,
        transform_offset_index_for_shadow: &mut usize,
        transform_offset_index_for_height_map: &mut usize,
        render_element_transform_count: &mut usize,
        render_element_transform_offsets: &mut Vec<Vector4<i32>>,
        render_element_transform_matrices: &mut Vec<Matrix4<f32>>,
        bound_boxes: &mut Vec<BoundBoxInstanceData>,
        enable_capture_height_map: bool,
        capture_scene_top_view: bool,
        height_map_bounding_box: &mut BoundingBox,
    ) {
        let mut render_element_info_list: Vec<RenderElementInfo<'a>> = Vec::new();
        let mut bound_min = Vector3::new(f32::MAX, f32::MAX, f32::MAX) * 0.5;
        let mut bound_max = Vector3::new(f32::MIN, f32::MIN, f32::MIN) * 0.5;

        // gather render object
        for (_key, render_object_refcell) in render_object_map.iter() {
            let render_object_data = ptr_as_ref(render_object_refcell.as_ptr());

            let to_geometry = &render_object_data._bounding_box._center - camera.get_camera_position();
            let camera_distance_sq = to_geometry.dot(&to_geometry);
            let is_distance_culled = render_object_data._is_render_height_map == false
                && render_object_data._bounding_box._radius * DISTANCE_CULL_FACTOR <= camera_distance_sq;

            let is_render_camera = render_object_data.is_visible()
                && render_object_data._is_render_camera
                && SceneManager::view_frustum_culling_geometry(camera, &render_object_data._bounding_box, &to_geometry)
                    == false;

            let is_translucent = render_object_data._is_translucent;
            let in_shadow_point_light = !is_translucent
                && SceneManager::overlaps_shadow_point_light(shadow_point_lights, &render_object_data._bounding_box);
            let is_render_shadow = !is_translucent
                && render_object_data.is_visible()
                && render_object_data._is_render_shadow
                && (in_shadow_point_light
                    || SceneManager::shadow_culling(light, &[], &render_object_data._bounding_box) == false);

            let is_render_height_map = !is_translucent
                && enable_capture_height_map
                && render_object_data.is_ready()
                && if capture_scene_top_view {
                    render_object_data.is_render_scene_top_view()
                } else {
                    render_object_data._is_render_height_map
                };

            if is_render_height_map {
                bound_min = math::get_min(&bound_min, &render_object_data._bounding_box._min);
                bound_max = math::get_max(&bound_max, &render_object_data._bounding_box._max);
            }

            // render element for bound box
            if constants::is_render_bound_box() && is_render_camera {
                bound_boxes.push(BoundBoxInstanceData {
                    _transform: math::combinate_matrix2(
                        &render_object_data._bounding_box._center,
                        &render_object_data._bounding_box._orientation,
                        &(render_object_data._bounding_box._extents),
                    ),
                });
            }

            // gather render element infos
            if is_render_camera || is_render_shadow || is_render_height_map {
                let local_matrix_count = if render_object_data.is_instancing_render_object() {
                    render_object_data.get_instancing_render_object_transforms().len()
                } else {
                    1
                };
                let bone_count = render_object_data.get_bone_count();
                let required_transform_count = match render_object_type {
                    RenderObjectType::Static => local_matrix_count,
                    RenderObjectType::Skeletal =>
                    // transform matrix offset: localMatrixPrev(1) + localMatrix(1) + prev_animation_bone_count + curr_animation_bone_count
                    {
                        local_matrix_count + local_matrix_count + bone_count + bone_count
                    }
                };

                if 0 < local_matrix_count
                    && (*render_element_transform_count + required_transform_count) <= MAX_TRANSFORM_COUNT
                {
                    let mesh_data_refcell = render_object_data.get_mesh_data();
                    let mesh_data = ptr_as_ref(mesh_data_refcell.as_ptr());
                    let geometry_count = mesh_data
                        .get_geometry_data_count()
                        .min(render_object_data.get_material_instance_data_list().len())
                        .min(render_object_data._push_constant_data_list_group.len());

                    // gather render element
                    for geometry_index in 0..geometry_count {
                        render_element_info_list.push(RenderElementInfo {
                            _render_object: render_object_refcell.clone(),
                            _mesh_data: mesh_data_refcell.clone(),
                            _transform_offset: *render_element_transform_count,
                            _is_render_camera: is_render_camera && is_distance_culled == false,
                            _is_render_shadow: is_render_shadow
                                && (in_shadow_point_light || is_distance_culled == false),
                            _is_render_height_map: is_render_height_map,
                            _is_translucent: is_translucent,
                            _camera_distance_sq: camera_distance_sq,
                            _geometry_index: geometry_index,
                            _geometry_data: mesh_data.get_geometry_data(geometry_index).clone(),
                            _material_instance_data: render_object_data
                                .get_material_instance_data(geometry_index)
                                .clone(),
                        });
                    }

                    // update render_element_transform_matrices
                    match render_object_type {
                        RenderObjectType::Static => {
                            // local matrix
                            if render_object_data.is_instancing_render_object() {
                                let require_render_element_transform_count: usize =
                                    *render_element_transform_count + local_matrix_count;
                                render_element_transform_matrices
                                    [*render_element_transform_count..require_render_element_transform_count]
                                    .copy_from_slice(render_object_data.get_instancing_render_object_transforms());
                            } else {
                                render_element_transform_matrices[*render_element_transform_count]
                                    .copy_from(&render_object_data._final_transform);
                            }
                            *render_element_transform_count += local_matrix_count;
                        }
                        RenderObjectType::Skeletal => {
                            // local matrix prev
                            render_element_transform_matrices[*render_element_transform_count]
                                .copy_from(&render_object_data._prev_transform);
                            *render_element_transform_count += local_matrix_count;

                            // local matrix
                            render_element_transform_matrices[*render_element_transform_count]
                                .copy_from(&render_object_data._final_transform);
                            *render_element_transform_count += local_matrix_count;

                            if render_object_data.has_animation() {
                                // prev animation buffer
                                let prev_animation_buffer: &Vec<Matrix4<f32>> =
                                    render_object_data.get_prev_animation_buffer();
                                assert_eq!(bone_count, prev_animation_buffer.len());
                                let require_render_element_transform_count: usize =
                                    *render_element_transform_count + bone_count;
                                render_element_transform_matrices
                                    [*render_element_transform_count..require_render_element_transform_count]
                                    .copy_from_slice(prev_animation_buffer);
                                *render_element_transform_count = require_render_element_transform_count;

                                // current animation buffer
                                let animation_buffer: &Vec<Matrix4<f32>> = render_object_data.get_animation_buffer();
                                assert_eq!(bone_count, animation_buffer.len());
                                let require_render_element_transform_count: usize =
                                    *render_element_transform_count + bone_count;
                                render_element_transform_matrices
                                    [*render_element_transform_count..require_render_element_transform_count]
                                    .copy_from_slice(animation_buffer);
                                *render_element_transform_count = require_render_element_transform_count;
                            }
                        }
                    }
                }
            }
        }

        // update height map bounding box
        if enable_capture_height_map && bound_min.x <= bound_max.x {
            *height_map_bounding_box = BoundingBox::create_bounding_box(&bound_min, &bound_max);
        }

        // Opaque elements sort by material/mesh/geometry to maximize batching;
        // translucent elements sort back-to-front by camera distance so alpha blending composites cleanly.
        render_element_info_list.sort_by(|a: &RenderElementInfo<'a>, b: &RenderElementInfo<'a>| {
            SceneManager::compare_render_element_sort_order(
                a._is_translucent,
                a._camera_distance_sq,
                a._material_instance_data.as_ptr() as usize,
                a._mesh_data.as_ptr() as usize,
                a._geometry_data.as_ptr() as usize,
                b._is_translucent,
                b._camera_distance_sq,
                b._material_instance_data.as_ptr() as usize,
                b._mesh_data.as_ptr() as usize,
                b._geometry_data.as_ptr() as usize,
            )
        });

        // build render element data
        let init_bound_min = Vector3::new(f32::MAX, f32::MAX, f32::MAX) * 0.5;
        let init_bound_max = Vector3::new(f32::MIN, f32::MIN, f32::MIN) * 0.5;
        let mut render_element_count: usize = 0;
        let mut render_batch_min = init_bound_min;
        let mut render_batch_max = init_bound_max;
        let mut render_shadow_element_count: usize = 0;
        let mut shadow_batch_min = init_bound_min;
        let mut shadow_batch_max = init_bound_max;
        let mut capture_height_map_element_count: usize = 0;
        let mut height_map_batch_min = init_bound_min;
        let mut height_map_batch_max = init_bound_max;
        let mut capture_height_map_non_terrain_elements: Vec<RenderElementData<'a>> = Vec::new();
        let num_render_element_info = render_element_info_list.len();
        for render_element_index in 0..num_render_element_info {
            let render_element_info = &render_element_info_list[render_element_index];
            let render_object_data = ptr_as_ref(render_element_info._render_object.as_ptr());
            let instancing_count = if render_object_data.is_instancing_render_object() {
                render_object_data.get_instancing_render_object_count()
            } else {
                1
            };

            let prev_render_element_count = render_element_count;
            let prev_render_shadow_element_count = render_shadow_element_count;
            let prev_capture_height_map_element_count = capture_height_map_element_count;

            // update transform offset
            for instance_index in 0..instancing_count {
                let transform_offset = (render_element_info._transform_offset + instance_index) as i32;
                if render_element_info._is_render_camera && *transform_offset_index < MAX_TRANSFORM_COUNT {
                    render_element_transform_offsets[*transform_offset_index].x = transform_offset;
                    *transform_offset_index += 1;
                    render_element_count += 1;
                }

                if render_element_info._is_render_shadow && *transform_offset_index_for_shadow < MAX_TRANSFORM_COUNT {
                    render_element_transform_offsets[*transform_offset_index_for_shadow].y = transform_offset;
                    *transform_offset_index_for_shadow += 1;
                    render_shadow_element_count += 1;
                }

                if enable_capture_height_map
                    && render_element_info._is_render_height_map
                    && *transform_offset_index_for_height_map < MAX_TRANSFORM_COUNT
                {
                    render_element_transform_offsets[*transform_offset_index_for_height_map].z = transform_offset;
                    *transform_offset_index_for_height_map += 1;
                    capture_height_map_element_count += 1;
                }
            }

            if render_element_count > prev_render_element_count {
                render_batch_min = math::get_min(&render_batch_min, &render_object_data._bounding_box._min);
                render_batch_max = math::get_max(&render_batch_max, &render_object_data._bounding_box._max);
            }
            if render_shadow_element_count > prev_render_shadow_element_count {
                shadow_batch_min = math::get_min(&shadow_batch_min, &render_object_data._bounding_box._min);
                shadow_batch_max = math::get_max(&shadow_batch_max, &render_object_data._bounding_box._max);
            }
            if capture_height_map_element_count > prev_capture_height_map_element_count {
                height_map_batch_min = math::get_min(&height_map_batch_min, &render_object_data._bounding_box._min);
                height_map_batch_max = math::get_max(&height_map_batch_max, &render_object_data._bounding_box._max);
            }

            let next_render_element_info =
                &render_element_info_list[(num_render_element_info - 1).min(render_element_index + 1)];
            let is_changed = render_element_info._is_translucent != next_render_element_info._is_translucent
                || render_element_info._mesh_data.as_ptr() != next_render_element_info._mesh_data.as_ptr()
                || render_element_info._geometry_data.as_ptr() != next_render_element_info._geometry_data.as_ptr()
                || render_element_info._material_instance_data.as_ptr()
                    != next_render_element_info._material_instance_data.as_ptr();
            let is_last = render_element_index == (num_render_element_info - 1);

            // update push constants data
            if is_last || is_changed {
                let bound_height = {
                    let bound_box = &render_element_info._mesh_data.borrow()._bound_box;
                    bound_box._max.y.max(bound_box._max.y - bound_box._min.y).max(0.01)
                };
                let mut push_constant_data_list =
                    render_object_data.get_push_constant_data_list(render_element_info._geometry_index).clone();
                for push_constant_data_mut in push_constant_data_list.iter_mut() {
                    push_constant_data_mut._push_constant.set_push_constant_parameter(
                        "_transform_offset_index",
                        &PushConstantParameter::Int((*transform_offset_index - render_element_count) as i32),
                    );
                    push_constant_data_mut._push_constant.set_push_constant_parameter(
                        "_bone_count",
                        &PushConstantParameter::Int(render_object_data.get_bone_count() as i32),
                    );
                    push_constant_data_mut
                        ._push_constant
                        .set_push_constant_parameter("_bound_height", &PushConstantParameter::Float(bound_height));
                }

                begin_block!("render element");
                {
                    if 0 < render_element_count {
                        let target_list = if render_element_info._is_translucent {
                            &mut *translucent_render_elements
                        } else {
                            &mut *render_elements
                        };
                        target_list.push(RenderElementData {
                            _geometry_data: render_element_info._geometry_data.clone(),
                            _material_instance_data: render_element_info._material_instance_data.clone(),
                            _push_constant_data_list: push_constant_data_list.clone(),
                            _num_render_instances: render_element_count as u32,
                            _bounding_box: BoundingBox::create_bounding_box(&render_batch_min, &render_batch_max),
                        });
                        render_element_count = 0;
                        render_batch_min = init_bound_min;
                        render_batch_max = init_bound_max;
                    }
                }

                begin_block!("render shadow element");
                {
                    // update push constants data for shadow
                    for push_constant_data_mut in push_constant_data_list.iter_mut() {
                        push_constant_data_mut._push_constant.set_push_constant_parameter(
                            "_transform_offset_index",
                            &PushConstantParameter::Int(
                                (*transform_offset_index_for_shadow - render_shadow_element_count) as i32,
                            ),
                        );
                    }

                    // add render shadow element
                    if 0 < render_shadow_element_count {
                        render_shadow_elements.push(RenderElementData {
                            _geometry_data: render_element_info._geometry_data.clone(),
                            _material_instance_data: render_element_info._material_instance_data.clone(),
                            _push_constant_data_list: push_constant_data_list.clone(),
                            _num_render_instances: render_shadow_element_count as u32,
                            _bounding_box: BoundingBox::create_bounding_box(&shadow_batch_min, &shadow_batch_max),
                        });
                        render_shadow_element_count = 0;
                        shadow_batch_min = init_bound_min;
                        shadow_batch_max = init_bound_max;
                    }
                }

                begin_block!("capture height map element");
                {
                    // update push constants data for shadow
                    for push_constant_data_mut in push_constant_data_list.iter_mut() {
                        push_constant_data_mut._push_constant.set_push_constant_parameter(
                            "_transform_offset_index",
                            &PushConstantParameter::Int(
                                (*transform_offset_index_for_height_map - capture_height_map_element_count) as i32,
                            ),
                        );
                    }

                    // add capture height map element (terrain first so roofs/props overwrite CaptureNormalMap)
                    if 0 < capture_height_map_element_count {
                        let element = RenderElementData {
                            _geometry_data: render_element_info._geometry_data.clone(),
                            _material_instance_data: render_element_info._material_instance_data.clone(),
                            _push_constant_data_list: push_constant_data_list.clone(),
                            _num_render_instances: capture_height_map_element_count as u32,
                            _bounding_box: BoundingBox::create_bounding_box(
                                &height_map_batch_min,
                                &height_map_batch_max,
                            ),
                        };
                        if capture_scene_top_view && !render_object_data._is_render_height_map {
                            capture_height_map_non_terrain_elements.push(element);
                        } else {
                            capture_height_map_elements.push(element);
                        }
                        capture_height_map_element_count = 0;
                        height_map_batch_min = init_bound_min;
                        height_map_batch_max = init_bound_max;
                    }
                }
            }
        }
        capture_height_map_elements.append(&mut capture_height_map_non_terrain_elements);
    }

    pub fn update_window_size(&mut self, width: i32, height: i32) {
        self._window_size.x = width;
        self._window_size.y = height;
        if let Some(main_camera) = self._main_camera.as_ref() {
            ptr_as_mut(main_camera.as_ref()).set_aspect(width, height);
        }
    }

    pub fn create_default_scene_data(&self, scene_data_name: &str) {
        let mut scene_data_create_info = SceneDataCreateInfo {
            _sea_height: 0.0,
            _cameras: HashMap::new(),
            _directional_lights: HashMap::new(),
            _point_lights: HashMap::new(),
            _spot_lights: HashMap::new(),
            _local_light_probes: HashMap::new(),
            _effects: HashMap::new(),
            _static_objects: HashMap::new(),
            _skeletal_objects: HashMap::new(),
        };

        scene_data_create_info._cameras.insert(
            String::from("main_camera"),
            CameraCreateInfo {
                position: Vector3::new(2.0, 2.0, -1.0),
                rotation: Vector3::new(-0.157, 1.3, 0.0),
                ..Default::default()
            },
        );

        let pitch: f32 = std::f32::consts::PI * 0.47;
        scene_data_create_info._directional_lights.insert(
            String::from("main_light"),
            DirectionalLightCreateInfo {
                _position: Vector3::zeros(),
                _rotation: Vector3::new(pitch, 0.0, 0.3),
                _light_data: LightData {
                    _light_direction: Vector3::new(pitch, 0.0, 0.3),
                    ..Default::default()
                },
                ..Default::default()
            },
        );

        scene_data_create_info._static_objects.insert(
            String::from("stage"),
            RenderObjectCreateInfo {
                _model_data_name: String::from("stages/default_stage"),
                _position: Vector3::new(0.0, -20.0, 0.0),
                _scale: Vector3::new(2000.0, 1000.0, 2000.0),
                ..Default::default()
            },
        );
        get_engine_resources_mut().save_scene_data(scene_data_name, &scene_data_create_info);
    }

    pub fn open_scene_data(&mut self, scene_data_name: &str) {
        self._scene_name = String::from(scene_data_name);
        if false == get_engine_resources().has_scene_data(scene_data_name) {
            self.create_default_scene_data(scene_data_name);
        }

        let scene_data_create_info = get_engine_resources().get_scene_data(scene_data_name).borrow();

        self.create_scene_data(&scene_data_create_info);
    }

    pub fn create_scene_data(&mut self, scene_data_create_info: &SceneDataCreateInfo) {
        self.initialize_light_probe_cameras();

        self._sea_height = scene_data_create_info._sea_height;
        get_renderer_data_mut()._fft_ocean.set_height(scene_data_create_info._sea_height);

        // cameras
        for (index, (object_name, camera_create_info)) in scene_data_create_info._cameras.iter().enumerate() {
            let camera_create_info = CameraCreateInfo {
                window_size: self._window_size.into(),
                ..camera_create_info.clone()
            };
            let camera_object = self.add_camera_object(object_name, &camera_create_info);
            if 0 == index {
                self._main_camera = Some(camera_object);
            }
        }

        // directional lights
        for (index, (object_name, light_create_info)) in scene_data_create_info._directional_lights.iter().enumerate() {
            let light_create_info = DirectionalLightCreateInfo {
                _position: light_create_info._position.clone() as Vector3<f32>,
                _rotation: light_create_info._rotation.clone() as Vector3<f32>,
                _light_data: LightData {
                    _light_position: light_create_info._light_data._light_position.clone(),
                    _light_direction: light_create_info._light_data._light_direction.clone(),
                    _light_color: light_create_info._light_data._light_color.clone(),
                    ..Default::default()
                },
                ..Default::default()
            };
            let light_object = self.add_light_object(object_name, &light_create_info);
            if 0 == index {
                self._main_light = Some(light_object);
            }
        }

        // point lights
        for (object_name, light_create_info) in scene_data_create_info._point_lights.iter() {
            self.add_point_light_object(object_name, light_create_info);
        }

        // spot lights
        for (object_name, light_create_info) in scene_data_create_info._spot_lights.iter() {
            self.add_spot_light_object(object_name, light_create_info);
        }

        // local light probes
        for (probe_name, probe_create_info) in scene_data_create_info._local_light_probes.iter() {
            self.add_local_light_probe(probe_name, probe_create_info);
        }

        // effects
        for (object_name, effect_create_info) in scene_data_create_info._effects.iter() {
            self.add_effect(object_name, effect_create_info);
        }

        // static objects
        for (object_name, render_object_create_info) in scene_data_create_info._static_objects.iter() {
            self.add_static_render_object(object_name, render_object_create_info);
        }

        // skeletal objects
        for (object_name, render_object_create_info) in scene_data_create_info._skeletal_objects.iter() {
            self.add_skeletal_render_object(object_name, render_object_create_info);
        }

        // refresh light probe
        self.reset_frame_count_for_refresh_light_probe();
        self.request_terrain_height_map_capture();
    }

    pub fn close_scene_data(&mut self) {
        self._capture_height_map.reset_capture_height_map();
        get_effect_manager_mut().clear_effects();

        self._camera_object_map.clear();
        self._directional_light_object_map.clear();
        self._point_light_object_map.clear();
        self._render_point_light_count = 0;
        self._render_shadow_point_light_count = 0;
        self._spot_light_object_map.clear();
        self._local_light_probe_map.clear();
        self._render_local_lighting_data._spot_light_count = 0;
        self._render_local_lighting_data._local_light_probe_count = 0;
        self._dynamic_update_object_map.clear();
        self._collision_object_map.clear();
        self._collision_object_key_map.clear();
        if crate::core::engine_service_locator::is_engine_core_valid() {
            crate::core::engine_service_locator::get_physics_world_mut().clear();
        }
        self._static_render_object_instancing_map.clear();
        self._static_render_object_map.clear();
        self._skeletal_render_object_map.clear();
        self._static_render_elements.clear();
        self._static_translucent_render_elements.clear();
        self._static_shadow_render_elements.clear();
        self._skeletal_render_elements.clear();
        self._skeletal_translucent_render_elements.clear();
        self._skeletal_shadow_render_elements.clear();
        self._render_element_transform_count = 0;
        self._bound_boxes.clear();
    }

    pub fn save_scene_data(&mut self) {
        let mut scene_data_create_info = SceneDataCreateInfo {
            _sea_height: self._sea_height,
            _cameras: HashMap::new(),
            _directional_lights: HashMap::new(),
            _point_lights: HashMap::new(),
            _spot_lights: HashMap::new(),
            _local_light_probes: HashMap::new(),
            _effects: HashMap::new(),
            _static_objects: HashMap::new(),
            _skeletal_objects: HashMap::new(),
        };

        // cameras
        for camera in self._camera_object_map.values() {
            let camera_create_info = CameraCreateInfo {
                fov: camera._fov,
                near: camera._near,
                far: camera._far,
                position: camera._transform_object.get_position().clone() as Vector3<f32>,
                rotation: camera._transform_object.get_rotation().clone() as Vector3<f32>,
                ..Default::default()
            };
            scene_data_create_info._cameras.insert(camera._name.clone(), camera_create_info);
        }
        // lights
        for light_object in self._directional_light_object_map.values() {
            let light = light_object.borrow();
            let light_create_info = DirectionalLightCreateInfo {
                _position: light._transform_object.get_position().clone() as Vector3<f32>,
                _rotation: light._transform_object.get_rotation().clone() as Vector3<f32>,
                ..Default::default()
            };
            scene_data_create_info._directional_lights.insert(light._light_name.clone(), light_create_info);
        }
        // effects
        for (_effect_id, effect) in get_effect_manager().get_effects() {
            let effect = effect.borrow();
            let effect_create_info = EffectCreateInfo {
                _effect_position: effect._effect_transform.get_position().clone() as Vector3<f32>,
                _effect_rotation: effect._effect_transform.get_rotation().clone() as Vector3<f32>,
                _effect_scale: effect._effect_transform.get_scale().clone() as Vector3<f32>,
                _effect_data_name: effect._effect_data.borrow()._effect_data_name.clone(),
            };
            scene_data_create_info._effects.insert(effect.get_effect_name().clone(), effect_create_info);
        }
        // static objects
        for static_object in self._static_render_object_map.values() {
            let object = static_object.borrow();
            let static_object_create_info = RenderObjectCreateInfo {
                _scene_object_type: object._scene_object_type,
                _model_data_name: object._model_data.borrow()._model_data_name.clone(),
                _position: object.get_transform_object_data().get_position().clone() as Vector3<f32>,
                _rotation: object.get_transform_object_data().get_rotation().clone() as Vector3<f32>,
                _scale: object.get_transform_object_data().get_scale().clone() as Vector3<f32>,
                _is_translucent: object._is_translucent,
            };
            scene_data_create_info
                ._static_objects
                .insert(object._render_object_name.clone(), static_object_create_info);
        }
        // skeletal objects
        for skeletal_object in self._skeletal_render_object_map.values() {
            let object = skeletal_object.borrow();
            let skeletal_object_create_info = RenderObjectCreateInfo {
                _scene_object_type: object._scene_object_type,
                _model_data_name: object._model_data.borrow()._model_data_name.clone(),
                _position: object.get_transform_object_data().get_position().clone() as Vector3<f32>,
                _rotation: object.get_transform_object_data().get_rotation().clone() as Vector3<f32>,
                _scale: object.get_transform_object_data().get_scale().clone() as Vector3<f32>,
                _is_translucent: object._is_translucent,
            };
            scene_data_create_info
                ._skeletal_objects
                .insert(object._render_object_name.clone(), skeletal_object_create_info);
        }

        get_engine_resources_mut().save_scene_data(&self._scene_name, &scene_data_create_info);
    }

    pub fn destroy_scene_manager(&mut self) {}

    pub fn reset_frame_count_for_refresh_light_probe(&mut self) {
        self._frame_count_for_refresh_light_probe = MAX_FRAME_COUNT as i32 + 1;
    }

    pub fn reset_render_light_probe_time(&mut self) {
        get_renderer_data_mut().reset_render_light_probe_time();
    }

    pub fn update_scene_manager(&mut self, delta_time: f64) {
        {
            let _prof = crate::utilities::scope_profiler::cpu_profile_scope("Scene.Transforms");
            TransformSystem::update(&mut self._transform_storage);
        }

        let mut need_recapture_height_map = false;
        let mut need_recapture_scene_top_view = false;
        let mut need_refresh_light_probe = false;

        {
            let _prof = crate::utilities::scope_profiler::cpu_profile_scope("Scene.ObjectsReady");
            let mut dependent_keys: Vec<SceneObjectID> = Vec::new();
            for (&key, update_object_data) in self._dynamic_update_object_map.iter() {
                let obj_borrow = update_object_data.borrow();
                if obj_borrow.has_attached_socket() || obj_borrow.has_master_pose_leader() {
                    dependent_keys.push(key);
                    continue;
                }
                let was_ready = obj_borrow.is_ready();
                drop(obj_borrow);
                update_object_data.borrow_mut().update_render_object_data(delta_time as f32);
                let obj_ref = update_object_data.borrow();
                if !was_ready && obj_ref.is_ready() {
                    need_recapture_height_map |= obj_ref._is_render_height_map;
                    need_recapture_scene_top_view |=
                        !obj_ref._is_render_height_map && obj_ref.is_render_scene_top_view();
                    need_refresh_light_probe |= obj_ref._is_render_camera;
                }
            }
            for key in dependent_keys {
                if let Some(update_object_data) = self._dynamic_update_object_map.get(&key) {
                    let was_ready = update_object_data.borrow().is_ready();
                    let leader_id = update_object_data.borrow().get_master_pose_leader();
                    update_object_data.borrow_mut().update_render_object_data(delta_time as f32);
                    if let Some(lid) = leader_id
                        && lid != key
                        && let Some(leader_obj) = self._skeletal_render_object_map.get(&lid)
                    {
                        update_object_data.borrow_mut().sync_from_master_pose_leader(&leader_obj.borrow());
                    }
                    let obj_ref = update_object_data.borrow();
                    if !was_ready && obj_ref.is_ready() {
                        need_recapture_height_map |= obj_ref._is_render_height_map;
                        need_recapture_scene_top_view |=
                            !obj_ref._is_render_height_map && obj_ref.is_render_scene_top_view();
                        need_refresh_light_probe |= obj_ref._is_render_camera;
                    }
                }
            }

            for static_object_data in self._static_render_object_map.values() {
                if !static_object_data.borrow().is_ready()
                    && static_object_data.borrow_mut().check_and_update_ready_state()
                {
                    let obj_ref = static_object_data.borrow();
                    need_recapture_height_map |= obj_ref._is_render_height_map;
                    need_recapture_scene_top_view |=
                        !obj_ref._is_render_height_map && obj_ref.is_render_scene_top_view();
                    need_refresh_light_probe |= obj_ref._is_render_camera;
                }
            }

            for skeletal_object_data in self._skeletal_render_object_map.values() {
                if !skeletal_object_data.borrow().is_ready()
                    && skeletal_object_data.borrow_mut().check_and_update_ready_state()
                {
                    let obj_ref = skeletal_object_data.borrow();
                    need_recapture_height_map |= obj_ref._is_render_height_map;
                    need_refresh_light_probe |= obj_ref._is_render_camera;
                }
            }
        }

        if need_recapture_height_map {
            self.request_terrain_height_map_capture();
        } else if need_recapture_scene_top_view {
            self.request_scene_top_view_capture();
        }
        if need_refresh_light_probe {
            self.reset_frame_count_for_refresh_light_probe();
        }

        // refresh environment map
        if 0 <= self._frame_count_for_refresh_light_probe {
            get_renderer_data_mut().reset_render_light_probe_time();
            self._frame_count_for_refresh_light_probe -= 1;
        }

        let main_camera = ptr_as_mut(self.get_main_camera());
        let mut main_light = self._main_light.as_ref().unwrap().borrow_mut();

        begin_block!("gather local lights & probes");
        {
            let _prof = crate::utilities::scope_profiler::cpu_profile_scope("Scene.LightsProbes");
            main_camera.update_camera_object_data();
            let camera_position = *main_camera.get_camera_position();
            main_light.update_light_data_with_camera(main_camera);
            // Gather closest visible point lights sorted by distance to camera,
            // placing shadow-casting lights first so DPSM slots [0..shadow_count) match 1:1.
            let mut point_light_candidates: Vec<(f32, bool, crate::scene::light::PointLightData)> =
                Vec::with_capacity(self._point_light_object_map.len());
            for point_light_data in self._point_light_object_map.values() {
                let pl = point_light_data.borrow();
                let color = &pl._light_data._light_color;
                if pl._light_data._radius <= 0.001 || (color.x <= 1e-4 && color.y <= 1e-4 && color.z <= 1e-4) {
                    continue;
                }
                let to_light = pl._light_data._light_position - camera_position;
                let frustum_culled =
                    main_camera._view_frustum_planes.iter().any(|plane| pl._light_data._radius < plane.dot(&to_light));
                let dist = (to_light.norm() - pl._light_data._radius) + if frustum_culled { 10_000.0 } else { 0.0 };
                point_light_candidates.push((dist, pl._cast_shadow, pl._light_data.clone()));
            }
            let (render_count, shadow_count) =
                SceneManager::pack_render_point_lights(point_light_candidates, &mut self._render_point_lights);
            self._render_point_light_count = render_count;
            self._render_shadow_point_light_count = shadow_count;

            // Gather closest spot lights sorted by distance to camera
            let mut spot_light_candidates: Vec<(f32, crate::scene::light::SpotLightData)> =
                Vec::with_capacity(self._spot_light_object_map.len());
            for spot_light_data in self._spot_light_object_map.values() {
                let sl = spot_light_data.borrow();
                let to_light = sl._light_data._light_position - camera_position;
                let dist = to_light.norm() - sl._light_data._radius;
                spot_light_candidates.push((dist, sl._light_data));
            }
            spot_light_candidates.sort_by(|a, b| a.0.partial_cmp(&b.0).unwrap_or(std::cmp::Ordering::Equal));
            let mut spot_count: i32 = 0;
            for (_dist, sl_data) in spot_light_candidates.into_iter().take(MAX_SPOT_LIGHTS) {
                self._render_local_lighting_data._spot_lights[spot_count as usize] = sl_data;
                spot_count += 1;
            }
            self._render_local_lighting_data._spot_light_count = spot_count;

            // Gather closest local light probes sorted by distance to camera
            let mut probe_candidates: Vec<(f32, crate::scene::light::LocalLightProbeData)> =
                Vec::with_capacity(self._local_light_probe_map.len());
            for probe_data in self._local_light_probe_map.values() {
                let probe = probe_data.borrow();
                let to_probe = probe._probe_data._position - camera_position;
                let dist = to_probe.norm() - probe._bounding_box._radius;
                probe_candidates.push((dist, probe._probe_data));
            }
            probe_candidates.sort_by(|a, b| a.0.partial_cmp(&b.0).unwrap_or(std::cmp::Ordering::Equal));
            let mut probe_count: i32 = 0;
            for (_dist, probe_data) in probe_candidates.into_iter().take(MAX_LOCAL_LIGHT_PROBES) {
                self._render_local_lighting_data._local_light_probes[probe_count as usize] = probe_data;
                probe_count += 1;
            }
            self._render_local_lighting_data._local_light_probe_count = probe_count;
        }

        begin_block!("gather render elements");
        {
            let _prof = crate::utilities::scope_profiler::cpu_profile_scope("Scene.GatherElements");
            self._static_render_elements.clear();
            self._static_translucent_render_elements.clear();
            self._static_shadow_render_elements.clear();
            self._skeletal_render_elements.clear();
            self._skeletal_translucent_render_elements.clear();
            self._skeletal_shadow_render_elements.clear();
            self._capture_height_map._skeletal_render_elements.clear();
            self._render_element_transform_count = 0;
            self._render_element_transform_offset_count = 0;
            let mut transform_offset_index: usize = 0;
            let mut transform_offset_index_for_shadow: usize = 0;
            let mut transform_offset_index_for_height_map: usize = 0;

            self._bound_boxes.clear();

            let capture_state = self._capture_height_map.get_state();
            let capture_terrain_height_map = capture_state == CaptureHeightMapState::PendingTerrainCapture;
            let capture_scene_top_view = capture_state == CaptureHeightMapState::PendingSceneTopView;
            let capture_height_map_for_static_mesh = capture_terrain_height_map || capture_scene_top_view;
            if capture_height_map_for_static_mesh {
                self._capture_height_map.clear_static_render_elements();
            }
            let capture_height_map_for_skeletal_mesh: bool = false;
            let mut height_map_bounding_box_for_static_mesh = BoundingBox::default();
            let mut height_map_bounding_box_for_skeletal_mesh = BoundingBox::default();

            let dpsm_enabled = (constants::get_engine_config()._current_render_option
                & (crate::renderer::renderer_data::RenderOption::RenderPointLightDPSM as u32))
                != 0;
            let shadow_point_light_count = if dpsm_enabled {
                (self._render_shadow_point_light_count.max(0) as usize).min(constants::MAX_SHADOW_POINT_LIGHTS)
            } else {
                0
            };
            let shadow_point_lights = &self._render_point_lights._point_light_data[..shadow_point_light_count];

            SceneManager::gather_render_elements(
                RenderObjectType::Static,
                &main_camera,
                &main_light,
                shadow_point_lights,
                &self._static_render_object_map,
                &mut self._static_render_elements,
                &mut self._static_translucent_render_elements,
                &mut self._static_shadow_render_elements,
                &mut self._capture_height_map._static_render_elements,
                &mut transform_offset_index,
                &mut transform_offset_index_for_shadow,
                &mut transform_offset_index_for_height_map,
                &mut self._render_element_transform_count,
                &mut self._render_element_transform_offsets,
                &mut self._render_element_transform_matrices,
                &mut self._bound_boxes,
                capture_height_map_for_static_mesh,
                capture_scene_top_view,
                &mut height_map_bounding_box_for_static_mesh,
            );

            SceneManager::gather_render_elements(
                RenderObjectType::Skeletal,
                &main_camera,
                &main_light,
                shadow_point_lights,
                &self._skeletal_render_object_map,
                &mut self._skeletal_render_elements,
                &mut self._skeletal_translucent_render_elements,
                &mut self._skeletal_shadow_render_elements,
                &mut self._capture_height_map._skeletal_render_elements,
                &mut transform_offset_index,
                &mut transform_offset_index_for_shadow,
                &mut transform_offset_index_for_height_map,
                &mut self._render_element_transform_count,
                &mut self._render_element_transform_offsets,
                &mut self._render_element_transform_matrices,
                &mut self._bound_boxes,
                capture_height_map_for_skeletal_mesh,
                false,
                &mut height_map_bounding_box_for_skeletal_mesh,
            );

            self._render_element_transform_offset_count = transform_offset_index
                .max(transform_offset_index_for_shadow)
                .max(transform_offset_index_for_height_map);

            match capture_state {
                CaptureHeightMapState::PendingTerrainCapture => {
                    let dead_zone = self.get_dead_zone_height();
                    self._capture_height_map.finish_terrain_gather(height_map_bounding_box_for_static_mesh, dead_zone);
                }
                CaptureHeightMapState::PendingSceneTopView => {
                    self._capture_height_map.finish_scene_top_view_gather(height_map_bounding_box_for_static_mesh);
                }
                _ => {}
            }
        }
    }

    pub fn pack_render_point_lights(
        mut candidates: Vec<(f32, bool, crate::scene::light::PointLightData)>,
        out_lights: &mut PointLights,
    ) -> (i32, i32) {
        candidates.sort_by(|a, b| a.0.partial_cmp(&b.0).unwrap_or(std::cmp::Ordering::Equal));

        let mut shadow_lights: Vec<crate::scene::light::PointLightData> =
            Vec::with_capacity(constants::MAX_SHADOW_POINT_LIGHTS);
        let mut non_shadow_lights: Vec<crate::scene::light::PointLightData> = Vec::with_capacity(MAX_POINT_LIGHTS);

        for (_dist, cast_shadow, pl_data) in candidates.into_iter() {
            let has_radius = pl_data._radius > 0.001;
            let has_color =
                pl_data._light_color.x > 1e-4 || pl_data._light_color.y > 1e-4 || pl_data._light_color.z > 1e-4;
            if cast_shadow && has_radius && has_color && shadow_lights.len() < constants::MAX_SHADOW_POINT_LIGHTS {
                shadow_lights.push(pl_data);
            } else if non_shadow_lights.len() < MAX_POINT_LIGHTS {
                non_shadow_lights.push(pl_data);
            }
        }

        let shadow_count = shadow_lights.len() as i32;
        let remaining = MAX_POINT_LIGHTS.saturating_sub(shadow_lights.len());
        let mut total_count: i32 = 0;
        for pl_data in shadow_lights.into_iter().chain(non_shadow_lights.into_iter().take(remaining)) {
            out_lights._point_light_data[total_count as usize] = pl_data;
            total_count += 1;
        }
        (total_count, shadow_count)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::scene::light::PointLightData;

    fn make_pl(x: f32, radius: f32) -> PointLightData {
        PointLightData {
            _light_position: Vector3::new(x, 0.0, 0.0),
            _radius: radius,
            _light_color: Vector3::new(1.0, 1.0, 1.0),
            _reserved0: 0,
        }
    }

    #[test]
    fn test_update_window_size_without_camera() {
        let mut scene_manager = SceneManager::create_scene_manager();
        assert!(scene_manager._main_camera.is_none());
        // Should not panic when updating window size before scene is loaded
        scene_manager.update_window_size(1920, 1080);
        assert_eq!(scene_manager._window_size.x, 1920);
        assert_eq!(scene_manager._window_size.y, 1080);
    }

    #[test]
    fn test_pack_render_point_lights_excludes_non_shadow_lights_from_dpsm_slots() {
        let mut out_lights = PointLights::default();
        // Lanterns at dist 0 and 1 have cast_shadow=false; shadow lights are farther at dist 5 and 10
        let candidates = vec![
            (0.0, false, make_pl(1.0, 12.0)),
            (1.0, false, make_pl(2.0, 12.0)),
            (5.0, true, make_pl(3.0, 20.0)),
            (10.0, true, make_pl(4.0, 20.0)),
            (2.0, true, make_pl(5.0, 0.0)), // zero-radius shadow light should not take a DPSM slot
        ];
        let (total, shadow) = SceneManager::pack_render_point_lights(candidates, &mut out_lights);
        assert_eq!(total, 5);
        assert_eq!(shadow, 2);
        // Shadow-casting lights occupy slots [0..2) in distance order
        assert_eq!(out_lights._point_light_data[0]._light_position.x, 3.0);
        assert_eq!(out_lights._point_light_data[1]._light_position.x, 4.0);
        // Non-shadow / zero-radius lights occupy slots [2..5)
        assert_eq!(out_lights._point_light_data[2]._light_position.x, 1.0);
        assert_eq!(out_lights._point_light_data[3]._light_position.x, 2.0);
        assert_eq!(out_lights._point_light_data[4]._light_position.x, 5.0);
    }

    #[test]
    fn test_pack_render_point_lights_only_non_shadow_lights_gives_zero_shadow_count() {
        let mut out_lights = PointLights::default();
        let candidates = vec![(0.0, false, make_pl(10.0, 12.0)), (3.0, false, make_pl(20.0, 12.0))];
        let (total, shadow) = SceneManager::pack_render_point_lights(candidates, &mut out_lights);
        assert_eq!(total, 2);
        assert_eq!(shadow, 0);
        assert_eq!(out_lights._point_light_data[0]._light_position.x, 10.0);
        assert_eq!(out_lights._point_light_data[1]._light_position.x, 20.0);
    }

    #[test]
    fn test_pack_render_point_lights_caps_shadow_slots_at_max() {
        let mut out_lights = PointLights::default();
        let candidates: Vec<_> =
            (0..(constants::MAX_SHADOW_POINT_LIGHTS + 2)).map(|i| (i as f32, true, make_pl(i as f32, 10.0))).collect();
        let (total, shadow) = SceneManager::pack_render_point_lights(candidates, &mut out_lights);
        assert_eq!(total, (constants::MAX_SHADOW_POINT_LIGHTS + 2) as i32);
        assert_eq!(shadow, constants::MAX_SHADOW_POINT_LIGHTS as i32);
        for i in 0..(constants::MAX_SHADOW_POINT_LIGHTS + 2) {
            assert_eq!(out_lights._point_light_data[i]._light_position.x, i as f32);
        }
    }

    #[test]
    fn test_overlaps_shadow_point_light_preserves_small_caster_at_any_camera_distance() {
        let light = make_pl(100.0, 20.0);
        let caster_inside =
            BoundingBox::create_bounding_box(&Vector3::new(112.0, 0.0, 0.0), &Vector3::new(112.3, 0.3, 0.3));
        let caster_outside =
            BoundingBox::create_bounding_box(&Vector3::new(125.0, 0.0, 0.0), &Vector3::new(125.3, 0.3, 0.3));
        assert!(SceneManager::overlaps_shadow_point_light(
            &[light.clone()],
            &caster_inside
        ));
        assert!(!SceneManager::overlaps_shadow_point_light(&[light], &caster_outside));
    }

    #[test]
    fn test_pack_render_point_lights_keeps_distant_shadow_light_past_many_non_shadow_lights() {
        let mut out_lights = PointLights::default();
        let mut candidates: Vec<_> =
            (0..(MAX_POINT_LIGHTS + 4)).map(|i| (i as f32, false, make_pl(i as f32, 10.0))).collect();
        candidates.push((500.0, true, make_pl(999.0, 25.0)));
        let (total, shadow) = SceneManager::pack_render_point_lights(candidates, &mut out_lights);
        assert_eq!(total, MAX_POINT_LIGHTS as i32);
        assert_eq!(shadow, 1);
        assert_eq!(out_lights._point_light_data[0]._light_position.x, 999.0);
    }

    #[test]
    fn test_compare_render_element_sort_order_opaque_batched_translucent_back_to_front() {
        let mut items = vec![
            // (label, is_translucent, dist_sq, mat, mesh, geom)
            ("translucent_near", true, 10.0f32, 1usize, 1usize, 1usize),
            ("opaque_mat2", false, 5.0, 2, 1, 1),
            ("translucent_far", true, 90.0, 2, 1, 1),
            ("opaque_mat1", false, 100.0, 1, 1, 1),
            ("translucent_mid", true, 40.0, 1, 2, 1),
        ];
        items.sort_by(|a, b| {
            SceneManager::compare_render_element_sort_order(a.1, a.2, a.3, a.4, a.5, b.1, b.2, b.3, b.4, b.5)
        });
        let order: Vec<&str> = items.iter().map(|i| i.0).collect();
        assert_eq!(
            order,
            vec![
                "opaque_mat1",
                "opaque_mat2",
                "translucent_far",
                "translucent_mid",
                "translucent_near",
            ]
        );
    }
}
