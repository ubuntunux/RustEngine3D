use crate::effect::effect_manager::EffectManager;
use crate::renderer::renderer_data::BlendMode;
use crate::resource::resource::DEFAULT_EFFECT_MATERIAL_INSTANCE_NAME;
use crate::scene::bounding_box::BoundingBox;
use crate::scene::material_instance::MaterialInstanceData;
use crate::scene::mesh::MeshData;
use crate::scene::transform_object::TransformObjectData;
use crate::utilities::math;
use crate::utilities::system::{RcRefCell, newRcRefCell, ptr_as_mut, ptr_as_ref};
use nalgebra::{Matrix4, Vector3, Vector4};
use serde::{Deserialize, Serialize};
use std::rc::Rc;
use uuid::Uuid;

pub const INVALID_ALLOCATED_EMITTER_INDEX: i32 = -1;
pub const INVALID_ALLOCATED_PARTICLE_OFFSET: i32 = -1;

// NOTE: Ensure enum values match in effect/common.glsl
#[derive(Serialize, Deserialize, Clone, Copy, Debug, PartialEq)]
pub enum ParticleSpawnVolumeType {
    Box = 0,
    Sphere = 1,
    Cone = 2,
    Cylinder = 3,
}

impl Default for ParticleSpawnVolumeType {
    fn default() -> Self {
        ParticleSpawnVolumeType::Box
    }
}

// NOTE: Ensure enum values match in effect/common.glsl
#[derive(Serialize, Deserialize, Clone, Copy, Debug, PartialEq)]
pub enum ParticleGeometryType {
    Mesh = 0,
    Decal = 1,
    Ribbon = 2,
    Beam = 3,
    Capsule = 4,
}

impl Default for ParticleGeometryType {
    fn default() -> Self {
        ParticleGeometryType::Mesh
    }
}

// NOTE: Ensure enum values match in effect/common.glsl
#[derive(Serialize, Deserialize, Clone, Copy, Debug, PartialEq)]
pub enum ParticleAlignMode {
    None = 0,
    Billboard = 1,
    VelocityAlign = 2,
}

impl Default for ParticleAlignMode {
    fn default() -> Self {
        ParticleAlignMode::Billboard
    }
}

// NOTE: Ensure enum values match in effect/common.glsl
#[allow(non_camel_case_types)]
#[derive(Serialize, Deserialize, Clone, Copy, Debug, PartialEq)]
pub enum ParticleVelocityType {
    Local = 0,
    WorldY_LocalXZ = 1,
    NormalDirection = 2,
}

impl Default for ParticleVelocityType {
    fn default() -> Self {
        ParticleVelocityType::Local
    }
}

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
#[serde(default)]
pub struct EffectDataCreateInfo {
    pub _emitter_data_create_infos: Vec<EmitterDataCreateInfo>,
}

impl Default for EffectDataCreateInfo {
    fn default() -> EffectDataCreateInfo {
        EffectDataCreateInfo {
            _emitter_data_create_infos: Vec::new(),
        }
    }
}

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
#[serde(default)]
pub struct EmitterDataCreateInfo {
    pub _enable: bool,
    pub _emitter_data_name: String,
    pub _emitter_position: Vector3<f32>,
    pub _emitter_rotation: Vector3<f32>,
    pub _emitter_scale: Vector3<f32>,
    pub _emitter_lifetime: f32,
    pub _spawn_volume_type: ParticleSpawnVolumeType,
    pub _spawn_volume_info: Vector4<f32>,
    pub _spawn_volume_position: Vector3<f32>,
    pub _spawn_volume_rotation: Vector3<f32>,
    pub _spawn_volume_scale: Vector3<f32>,
    pub _max_particle_count: i32,
    pub _spawn_count: i32,
    pub _spawn_term: f32,
    pub _delay: f32,
    pub _particle_lifetime_min: f32,
    pub _particle_lifetime_max: f32,
    pub _align_mode: ParticleAlignMode,
    pub _velocity_stretch: f32,
    pub _blend_mode: BlendMode,
    pub _geometry_type: ParticleGeometryType,
    pub _material_instance_name: String,
    pub _mesh_name: String,
    pub _rotation_min: Vector3<f32>,
    pub _rotation_max: Vector3<f32>,
    pub _scale_min: Vector3<f32>,
    pub _scale_max: Vector3<f32>,
    pub _velocity_min: Vector3<f32>,
    pub _velocity_max: Vector3<f32>,
    pub _force_min: Vector3<f32>,
    pub _force_max: Vector3<f32>,
    pub _elasticity: f32,
    pub _friction: f32,
    pub _death_on_collide: bool,
    pub _allow_indoor_spawn: bool,
    pub _sub_uv_columns: u32,
    pub _sub_uv_rows: u32,
    pub _fade_alpha: bool,
}

impl Default for EmitterDataCreateInfo {
    fn default() -> EmitterDataCreateInfo {
        EmitterDataCreateInfo {
            _enable: true,
            _emitter_data_name: String::new(),
            _emitter_position: Vector3::zeros(),
            _emitter_rotation: Vector3::zeros(),
            _emitter_scale: Vector3::new(1.0, 1.0, 1.0),
            _emitter_lifetime: 5.0,
            _spawn_volume_type: ParticleSpawnVolumeType::Sphere,
            _spawn_volume_info: Vector4::new(0.0, 1.0, 1.0, 1.0),
            _spawn_volume_position: Vector3::zeros(),
            _spawn_volume_rotation: Vector3::zeros(),
            _spawn_volume_scale: Vector3::new(1.0, 1.0, 1.0),
            _max_particle_count: 100,
            _spawn_count: 1,
            _spawn_term: 0.1,
            _delay: 0.0,
            _particle_lifetime_min: 1.0,
            _particle_lifetime_max: 1.0,
            _align_mode: ParticleAlignMode::Billboard,
            _velocity_stretch: 1.0,
            _blend_mode: BlendMode::AlphaBlend,
            _geometry_type: ParticleGeometryType::Mesh,
            _material_instance_name: String::from(DEFAULT_EFFECT_MATERIAL_INSTANCE_NAME),
            _mesh_name: String::from("quad"),
            _rotation_min: Vector3::zeros(),
            _rotation_max: Vector3::zeros(),
            _scale_min: Vector3::zeros(),
            _scale_max: Vector3::zeros(),
            _velocity_min: Vector3::zeros(),
            _velocity_max: Vector3::zeros(),
            _force_min: Vector3::zeros(),
            _force_max: Vector3::zeros(),
            _elasticity: 0.0,
            _friction: 0.0,
            _death_on_collide: false,
            _allow_indoor_spawn: true,
            _sub_uv_columns: 1,
            _sub_uv_rows: 1,
            _fade_alpha: false,
        }
    }
}

pub struct EffectData<'a> {
    pub _effect_data_name: String,
    pub _emitter_data_list: Vec<EmitterData<'a>>,
}

pub struct EmitterData<'a> {
    pub _enable: bool,
    pub _emitter_data_name: String,
    pub _emitter_transform: Matrix4<f32>,
    pub _emitter_lifetime: f32,
    pub _spawn_volume_type: ParticleSpawnVolumeType,
    pub _spawn_volume_info: Vector4<f32>,
    pub _spawn_volume_transform: Matrix4<f32>,
    pub _max_particle_count: i32,
    pub _spawn_count: i32,
    pub _spawn_term: f32,
    pub _delay: f32,
    pub _particle_lifetime_min: f32,
    pub _particle_lifetime_max: f32,
    pub _align_mode: ParticleAlignMode,
    pub _velocity_stretch: f32,
    pub _blend_mode: BlendMode,
    pub _geometry_type: ParticleGeometryType,
    pub _material_instance_data: RcRefCell<MaterialInstanceData<'a>>,
    pub _mesh_data: RcRefCell<MeshData>,
    pub _rotation_min: Vector3<f32>,
    pub _rotation_max: Vector3<f32>,
    pub _scale_min: Vector3<f32>,
    pub _scale_max: Vector3<f32>,
    pub _velocity_min: Vector3<f32>,
    pub _velocity_max: Vector3<f32>,
    pub _force_min: Vector3<f32>,
    pub _force_max: Vector3<f32>,
    pub _elasticity: f32,
    pub _friction: f32,
    pub _death_on_collide: bool,
    pub _allow_indoor_spawn: bool,
    pub _sub_uv_columns: u32,
    pub _sub_uv_rows: u32,
    pub _fade_alpha: bool,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
#[serde(default)]
pub struct EffectCreateInfo {
    pub _effect_position: Vector3<f32>,
    pub _effect_rotation: Vector3<f32>,
    pub _effect_scale: Vector3<f32>,
    pub _effect_data_name: String,
}

impl Default for EffectCreateInfo {
    fn default() -> EffectCreateInfo {
        EffectCreateInfo {
            _effect_position: Vector3::zeros(),
            _effect_rotation: Vector3::zeros(),
            _effect_scale: Vector3::new(1.0, 1.0, 1.0),
            _effect_data_name: String::new(),
        }
    }
}

pub struct EffectInstance<'a> {
    pub _effect_manager: *const EffectManager<'a>,
    pub _effect_id: Uuid,
    pub _effect_name: String,
    pub _update_first_time: bool,
    pub _is_alive: bool,
    pub _is_culled_from_view: bool,
    pub _elapsed_time: f32,
    pub _bound_box: BoundingBox,
    pub _effect_transform: TransformObjectData,
    pub _effect_data: RcRefCell<EffectData<'a>>,
    pub _emitters: Vec<Rc<EmitterInstance<'a>>>,
}

pub struct EmitterInstance<'a> {
    pub _parent_effect: *const EffectInstance<'a>,
    pub _is_alive: bool,
    pub _ready_to_destroy: bool,
    pub _elapsed_time: f32,
    pub _remained_spawn_term: f32,
    pub _particle_spawn_count: i32,
    pub _allocated_emitter_index: i32,
    pub _allocated_particle_offset: i32,
    pub _allocated_particle_count: i32,
    pub _need_to_upload_static_constant_buffer: bool,
    pub _emitter_world_transform: Matrix4<f32>,
    pub _emitter_transform: TransformObjectData,
    pub _emitter_data: *const EmitterData<'a>,
}

// interface
impl<'a> EffectData<'a> {
    pub fn create_effect_data(
        effect_data_name: &String,
        _effect_data_create_info: &EffectDataCreateInfo,
        emitter_data_list: Vec<EmitterData<'a>>,
    ) -> EffectData<'a> {
        EffectData {
            _effect_data_name: effect_data_name.clone(),
            _emitter_data_list: emitter_data_list,
        }
    }

    pub fn destroy_effect_data(&mut self) {}
}

impl<'a> EmitterData<'a> {
    pub fn create_emitter_data(
        emitter_data_create_info: &EmitterDataCreateInfo,
        material_instance: RcRefCell<MaterialInstanceData<'a>>,
        mesh_data: RcRefCell<MeshData>,
    ) -> EmitterData<'a> {
        EmitterData {
            _enable: emitter_data_create_info._enable,
            _emitter_data_name: emitter_data_create_info._emitter_data_name.clone(),
            _emitter_transform: math::make_srt_transform(
                &emitter_data_create_info._emitter_position,
                &emitter_data_create_info._emitter_rotation,
                &emitter_data_create_info._emitter_scale,
            ),
            _emitter_lifetime: emitter_data_create_info._emitter_lifetime,
            _spawn_volume_type: emitter_data_create_info._spawn_volume_type,
            _spawn_volume_info: emitter_data_create_info._spawn_volume_info.clone() as Vector4<f32>,
            _spawn_volume_transform: math::make_srt_transform(
                &emitter_data_create_info._spawn_volume_position,
                &emitter_data_create_info._spawn_volume_rotation,
                &emitter_data_create_info._spawn_volume_scale,
            ),
            _max_particle_count: emitter_data_create_info._max_particle_count,
            _spawn_count: emitter_data_create_info._spawn_count,
            _spawn_term: emitter_data_create_info._spawn_term,
            _delay: emitter_data_create_info._delay,
            _particle_lifetime_min: emitter_data_create_info._particle_lifetime_min,
            _particle_lifetime_max: emitter_data_create_info._particle_lifetime_max,
            _align_mode: emitter_data_create_info._align_mode,
            _velocity_stretch: emitter_data_create_info._velocity_stretch,
            _blend_mode: emitter_data_create_info._blend_mode,
            _geometry_type: emitter_data_create_info._geometry_type,
            _material_instance_data: material_instance,
            _mesh_data: mesh_data,
            _rotation_min: emitter_data_create_info._rotation_min.clone() as Vector3<f32>,
            _rotation_max: emitter_data_create_info._rotation_max.clone() as Vector3<f32>,
            _scale_min: emitter_data_create_info._scale_min.clone() as Vector3<f32>,
            _scale_max: emitter_data_create_info._scale_max.clone() as Vector3<f32>,
            _velocity_min: emitter_data_create_info._velocity_min.clone() as Vector3<f32>,
            _velocity_max: emitter_data_create_info._velocity_max.clone() as Vector3<f32>,
            _force_min: emitter_data_create_info._force_min.clone() as Vector3<f32>,
            _force_max: emitter_data_create_info._force_max.clone() as Vector3<f32>,
            _elasticity: emitter_data_create_info._elasticity.max(0.0),
            _friction: emitter_data_create_info._friction.max(0.0),
            _death_on_collide: emitter_data_create_info._death_on_collide,
            _allow_indoor_spawn: emitter_data_create_info._allow_indoor_spawn,
            _sub_uv_columns: emitter_data_create_info._sub_uv_columns.clamp(1, 255),
            _sub_uv_rows: emitter_data_create_info._sub_uv_rows.clamp(1, 255),
            _fade_alpha: emitter_data_create_info._fade_alpha,
        }
    }
}

pub fn pack_particle_sub_uv_flags(columns: u32, rows: u32, fade_alpha: bool) -> u32 {
    let cols = columns.clamp(1, 255);
    let rows = rows.clamp(1, 255);
    let fade_bit = u32::from(fade_alpha) << 16;
    (cols & 0xFF) | ((rows & 0xFF) << 8) | fade_bit
}

impl<'a> EffectInstance<'a> {
    pub fn create_effect_instance(
        effect_manager: *const EffectManager<'a>,
        effect_id: Uuid,
        effect_name: &String,
        effect_create_info: &EffectCreateInfo,
        effect_data: &RcRefCell<EffectData<'a>>,
    ) -> RcRefCell<EffectInstance<'a>> {
        let emitters = effect_data
            .borrow()
            ._emitter_data_list
            .iter()
            .map(|emitter_data| Rc::new(EmitterInstance::create_emitter_instance(emitter_data)))
            .collect();

        let effect_instance = newRcRefCell(EffectInstance {
            _effect_manager: effect_manager,
            _effect_id: effect_id,
            _effect_name: effect_name.clone(),
            _update_first_time: true,
            _is_alive: false,
            _is_culled_from_view: false,
            _elapsed_time: 0.0,
            _bound_box: BoundingBox::default(),
            _effect_transform: TransformObjectData::create_transform_object_data(),
            _effect_data: effect_data.clone(),
            _emitters: emitters,
        });
        effect_instance.borrow_mut().initialize_effect(effect_create_info);
        effect_instance
    }

    pub fn initialize_effect(&mut self, effect_create_info: &EffectCreateInfo) {
        self._effect_transform.set_position(&effect_create_info._effect_position);
        self._effect_transform.set_rotation(&effect_create_info._effect_rotation);
        self._effect_transform.set_scale(&effect_create_info._effect_scale);
        let parent_effect = self as *const EffectInstance;
        for emitter in self._emitters.iter_mut() {
            ptr_as_mut(emitter.as_ref()).initialize_emitter(parent_effect);
        }
    }

    pub fn get_effect_id(&self) -> Uuid {
        self._effect_id
    }
    pub fn get_effect_name(&self) -> &String {
        &self._effect_name
    }

    pub fn get_effect_manager(&self) -> &EffectManager<'a> {
        ptr_as_ref(self._effect_manager)
    }

    pub fn get_effect_manager_mut(&self) -> &mut EffectManager<'a> {
        ptr_as_mut(self._effect_manager)
    }

    pub fn get_effect_world_transform(&self) -> &Matrix4<f32> {
        &self._effect_transform._matrix
    }

    pub fn play_effect(&mut self) {
        self._is_alive = true;
        self._elapsed_time = 0.0;

        let effect_manager = ptr_as_mut(self._effect_manager);
        for emitter in self._emitters.iter_mut() {
            effect_manager.allocate_emitter(emitter);
            ptr_as_mut(emitter.as_ref()).play_emitter();
        }
    }

    pub fn set_dead(&mut self) {
        self._is_alive = false;
    }

    pub fn update_effect(&mut self, delta_time: f32) {
        if self._update_first_time {
            self.play_effect();
            self._update_first_time = false;
        }

        let updated_effect_transform = self._effect_transform.update_transform_object();

        let effect_manager = ptr_as_mut(self._effect_manager);
        let mut is_alive = false;
        for emitter in self._emitters.iter() {
            let mut emitter = ptr_as_mut(emitter.as_ref());
            let is_alive_now = emitter._is_alive.clone();
            if is_alive_now {
                emitter.update_emitter(delta_time, updated_effect_transform);
            }

            let is_alive_now = emitter._is_alive.clone();
            if false == is_alive_now {
                effect_manager.deallocate_emitter(&mut emitter);
            }
            is_alive |= is_alive_now;
        }
        self._is_alive = is_alive;
        self._elapsed_time += delta_time;
    }
}

impl<'a> EmitterInstance<'a> {
    pub fn create_emitter_instance(emitter_data: &EmitterData<'a>) -> EmitterInstance<'a> {
        EmitterInstance {
            _parent_effect: std::ptr::null(),
            _is_alive: false,
            _ready_to_destroy: false,
            _elapsed_time: 0.0,
            _remained_spawn_term: 0.0,
            _particle_spawn_count: 0,
            _allocated_emitter_index: INVALID_ALLOCATED_EMITTER_INDEX,
            _allocated_particle_offset: INVALID_ALLOCATED_PARTICLE_OFFSET,
            _allocated_particle_count: 0,
            _need_to_upload_static_constant_buffer: false,
            _emitter_world_transform: Matrix4::identity(),
            _emitter_transform: TransformObjectData::create_transform_object_data(),
            _emitter_data: emitter_data,
        }
    }

    pub fn initialize_emitter(&mut self, parent_effect: *const EffectInstance<'a>) {
        self._parent_effect = parent_effect;
    }

    pub fn get_parent_effect(&self) -> &EffectInstance<'a> {
        ptr_as_ref(self._parent_effect)
    }

    pub fn get_parent_effect_mut(&self) -> &mut EffectInstance<'a> {
        ptr_as_mut(self._parent_effect)
    }

    pub fn is_valid_allocated(&self) -> bool {
        INVALID_ALLOCATED_EMITTER_INDEX != self._allocated_emitter_index
    }

    pub fn is_infinite_emitter(&self) -> bool {
        self.get_emitter_data()._emitter_lifetime < 0.0
    }

    pub fn get_emitter_data(&self) -> &EmitterData<'a> {
        ptr_as_ref(self._emitter_data)
    }

    pub fn play_emitter(&mut self) {
        self._is_alive = true;
        self._ready_to_destroy = false;
        self._elapsed_time = 0.0;
        self._remained_spawn_term = 0.0;
        self._particle_spawn_count = 0;
    }

    pub fn update_emitter(&mut self, delta_time: f32, updated_effect_transform: bool) {
        let emitter_data = ptr_as_ref(self._emitter_data);
        if self._is_alive {
            self._particle_spawn_count = 0;

            if self._ready_to_destroy {
                self._is_alive = false;
            } else {
                if false == self.is_infinite_emitter()
                    && (emitter_data._particle_lifetime_max + emitter_data._emitter_lifetime) < self._elapsed_time
                {
                    self._ready_to_destroy = true;
                } else {
                    let updated_emitter_transform = self._emitter_transform.update_transform_object();
                    if updated_effect_transform || updated_emitter_transform {
                        self._emitter_world_transform =
                            self.get_parent_effect().get_effect_world_transform() * &self._emitter_transform._matrix;
                    }

                    if self.is_infinite_emitter() || self._elapsed_time <= emitter_data._emitter_lifetime {
                        if self._remained_spawn_term <= 0.0 {
                            // particle spawn
                            self._particle_spawn_count = self.get_emitter_data()._spawn_count;
                            self._remained_spawn_term = self.get_emitter_data()._spawn_term;
                        }
                    }
                    self._remained_spawn_term -= delta_time;
                }
            }
        }
        self._elapsed_time += delta_time;
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_emitter_collision_fields_defaults_and_serde() {
        let default_info = EmitterDataCreateInfo::default();
        assert_eq!(default_info._elasticity, 0.0);
        assert_eq!(default_info._friction, 0.0);
        assert!(!default_info._death_on_collide);
        assert!(default_info._allow_indoor_spawn);

        // Legacy JSON without collision fields deserializes cleanly with defaults
        let legacy_json = r#"{"_emitter_data_name":"legacy"}"#;
        let parsed_legacy: EmitterDataCreateInfo = serde_json::from_str(legacy_json).unwrap();
        assert_eq!(parsed_legacy._emitter_data_name, "legacy");
        assert_eq!(parsed_legacy._elasticity, 0.0);
        assert_eq!(parsed_legacy._friction, 0.0);
        assert!(!parsed_legacy._death_on_collide);
        assert!(parsed_legacy._allow_indoor_spawn);

        // JSON with explicit collision options round-trips cleanly
        let collision_json = r#"{
            "_emitter_data_name": "bounce",
            "_elasticity": 0.65,
            "_friction": 0.25,
            "_death_on_collide": true,
            "_allow_indoor_spawn": false
        }"#;
        let parsed: EmitterDataCreateInfo = serde_json::from_str(collision_json).unwrap();
        assert!((parsed._elasticity - 0.65).abs() < 1e-6);
        assert!((parsed._friction - 0.25).abs() < 1e-6);
        assert!(parsed._death_on_collide);
        assert!(!parsed._allow_indoor_spawn);
    }
}
