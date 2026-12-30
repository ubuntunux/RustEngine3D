use std::collections::HashMap;

use nalgebra::{Quaternion, UnitQuaternion, Vector3};
use rapier3d::parry::query::{DefaultQueryDispatcher, ShapeCastOptions};
use rapier3d::parry::utils::Array2;
use rapier3d::prelude::{
    BroadPhaseBvh, CCDSolver, ColliderBuilder, ColliderHandle, ColliderSet, CollisionPipeline, DefaultBroadPhase,
    GenericJointBuilder, HeightFieldFlags, ImpulseJointHandle, ImpulseJointSet, IntegrationParameters, IslandManager,
    JointAxesMask, JointAxis, MultibodyJointSet, NarrowPhase, PhysicsPipeline, Pose, QueryFilter, Ray,
    RigidBodyBuilder, RigidBodyHandle, RigidBodySet, SharedShape, SoftBodySet, Vec3,
};

use crate::constants::MAX_ACTIVE_RAGDOLLS;
use crate::physics::collision_shape::{
    build_rapier_shape_from_collision_data, make_interaction_groups, make_query_filter_groups,
};
use crate::physics::coord::{
    clamp_vec3_magnitude, decompose_lh_matrix, is_finite_vec3, lh_euler_to_quat, lh_quat_to_euler, lh_to_rh_axial,
    lh_to_rh_polar, lh_to_rh_pose, rh_to_lh_axial, rh_to_lh_polar, rh_to_lh_pose, rh_to_lh_quat,
};
use crate::physics::debug_draw::draw_physics_world_wireframes;
use crate::physics::ragdoll::{
    BoneCapsuleSpec, BoneInitialVelocity, RagdollHitboxProfile, RagdollImpulseParams, RagdollPoseSnapshot,
    build_bone_override_from_capsule_pose, compute_capsule_scale_ratio,
};
use crate::scene::animation::{BoneOverrideSpace, BoneTransformOverride, SkeletonData};
use crate::scene::bounding_box::BoundingBox;
use crate::scene::collision::{
    COLLISION_LAYER_ALL, COLLISION_LAYER_DEFAULT, COLLISION_LAYER_PROJECTILE, COLLISION_LAYER_RAGDOLL, CollisionData,
    CollisionMask,
};
use crate::scene::debug_line::DebugLineManager;
use crate::scene::height_map::HeightMapData;
use crate::scene::scene_manager::SceneObjectID;

const DEFAULT_GRAVITY_Y: f32 = -9.81;
const MAX_HEIGHTFIELD_RESOLUTION: i32 = 256;
const ITEM_ONLY_SOLVER_ITERATIONS: usize = 4;
const ITEM_ONLY_INTERNAL_PGS_ITERATIONS: usize = 1;
const RAGDOLL_SOLVER_ITERATIONS: usize = 12;
const RAGDOLL_INTERNAL_PGS_ITERATIONS: usize = 2;
const DYNAMIC_ITEM_CCD_SPEED_RADIUS_FACTOR: f32 = 20.0;
const DYNAMIC_ITEM_CCD_MIN_SPEED: f32 = 2.5;
const DYNAMIC_ITEM_CCD_MAX_SPEED: f32 = 4.0;
const MAX_DYNAMIC_ITEM_LINEAR_SPEED: f32 = 45.0;
const MAX_DYNAMIC_ITEM_ANGULAR_SPEED: f32 = 25.0;
const DYNAMIC_ITEM_WATER_GRAVITY_SCALE: f32 = 0.35;
const DYNAMIC_ITEM_WATER_DRAG: f32 = 3.5;
const DYNAMIC_ITEM_LINEAR_DAMPING: f32 = 0.08;
const DYNAMIC_ITEM_ANGULAR_DAMPING_SPHERE: f32 = 0.25;
const DYNAMIC_ITEM_ANGULAR_DAMPING_DEFAULT: f32 = 0.25;
const DYNAMIC_ITEM_GROUND_ROLL_DRAG_SPHERE: f32 = 2.8;
const DYNAMIC_ITEM_GROUND_SLIDE_DRAG: f32 = 2.6;
const DYNAMIC_ITEM_GENTLE_SLOPE_NORMAL_Y: f32 = 0.96;
const DYNAMIC_ITEM_SLOW_STOP_SPEED: f32 = 0.55;
const DYNAMIC_ITEM_SLOW_STOP_DECEL: f32 = 1.6;
const DYNAMIC_ITEM_SLOW_SPIN_DRAG: f32 = 8.0;
const DYNAMIC_ITEM_SLEEP_LINEAR_SPEED: f32 = 0.25;
const DYNAMIC_ITEM_SLEEP_TANGENTIAL_SPEED: f32 = 0.18;
const DYNAMIC_ITEM_SLEEP_HOLD_SEC: f32 = 0.22;
const DYNAMIC_ITEM_MAX_ACTIVE_SEC: f32 = 7.5;
const MAX_RAGDOLL_LINEAR_SPEED: f32 = 30.0;
const MAX_RAGDOLL_ANGULAR_SPEED: f32 = 20.0;
const RAGDOLL_UNDERWATER_GRAVITY_SCALE: f32 = 0.15;
const RAGDOLL_UNDERWATER_DAMPING: f32 = 4.0;
const RAGDOLL_SETTLE_TIME_SEC: f32 = 0.4;
const RAGDOLL_MAX_ACTIVE_TIME_SEC: f32 = 2.5;
const RAGDOLL_EXTENDED_MAX_ACTIVE_TIME_SEC: f32 = 4.5;
const RAGDOLL_FALLING_EXTENSION_MIN_VY: f32 = -2.5;
const RAGDOLL_DEFAULT_RESTITUTION: f32 = 0.12;
const RAGDOLL_DEFAULT_FRICTION: f32 = 0.95;
const RAGDOLL_DEFAULT_LINEAR_DAMPING: f32 = 0.55;
const RAGDOLL_DEFAULT_ANGULAR_DAMPING: f32 = 1.0;
const RAGDOLL_COM_TORQUE_SCALE: f32 = 0.22;
const RAGDOLL_MAX_COM_OMEGA: f32 = 6.0;
const RAGDOLL_MAX_WHIPLASH_DELTA_V: f32 = 3.5;
const RAGDOLL_MASS_SCALE_MIN: f32 = 0.12;
const RAGDOLL_MASS_SCALE_MAX: f32 = 1.50;
const RAGDOLL_FLOOR_CLAMP_RADIUS_RATIO: f32 = 0.4;
const RAGDOLL_HIGH_FALL_BOUNCE_THRESHOLD: f32 = -3.0;
const RAGDOLL_HIGH_FALL_CLAMP_BOUNCE: f32 = 0.25;

#[inline]
fn should_enable_dynamic_item_ccd(linvel_lh: &Vector3<f32>, radius_hint: f32) -> bool {
    let threshold = (radius_hint * DYNAMIC_ITEM_CCD_SPEED_RADIUS_FACTOR)
        .clamp(DYNAMIC_ITEM_CCD_MIN_SPEED, DYNAMIC_ITEM_CCD_MAX_SPEED);
    linvel_lh.magnitude_squared() >= threshold * threshold
}

#[inline]
fn clamp_rh_vec3_magnitude(v: Vec3, max_mag: f32) -> Vec3 {
    if !v.is_finite() {
        return Vec3::ZERO;
    }
    let len_sq = v.length_squared();
    let max_sq = max_mag * max_mag;
    if len_sq > max_sq && len_sq > 1e-12 {
        v * (max_mag / len_sq.sqrt())
    } else {
        v
    }
}

pub struct RagdollBoneBody {
    pub _spec: BoneCapsuleSpec,
    pub _bone_scale: Vector3<f32>,
    pub _scaled_half_length: f32,
    pub _scaled_radius: f32,
    pub _body_handle: RigidBodyHandle,
    pub _collider_handle: ColliderHandle,
}

pub struct RagdollFollowerBody {
    pub _bone_name: String,
    pub _driver_body_idx: usize,
    pub _rel_pos_lh: Vector3<f32>,
    pub _rel_rot_lh: Quaternion<f32>,
}

pub struct RagdollInstance {
    pub _id: u64,
    pub _root_bone_name: String,
    pub _bones: Vec<RagdollBoneBody>,
    pub _followers: Vec<RagdollFollowerBody>,
    pub _joints: Vec<ImpulseJointHandle>,
    pub _elapsed_sec: f32,
    pub _low_speed_timer_sec: f32,
    pub _is_frozen: bool,
    pub _is_underwater: bool,
    pub _frozen_snapshot: Option<RagdollPoseSnapshot>,
}

#[derive(Clone, Copy, Debug)]
pub enum DynamicItemShape {
    Sphere { _radius: f32 },
    Box { _half_extents: Vector3<f32> },
    CapsuleY { _half_height: f32, _radius: f32 },
}

#[derive(Clone, Debug)]
pub struct DynamicItemDesc {
    pub _position: Vector3<f32>,
    pub _rotation_euler: Vector3<f32>,
    pub _linear_velocity: Vector3<f32>,
    pub _angular_velocity: Vector3<f32>,
    pub _shape: DynamicItemShape,
    pub _restitution: f32,
    pub _friction: f32,
    pub _mass: f32,
}

#[derive(Clone, Debug, Default)]
pub struct DynamicItemState {
    pub _position: Vector3<f32>,
    pub _rotation_euler: Vector3<f32>,
    pub _linear_velocity: Vector3<f32>,
    pub _angular_velocity: Vector3<f32>,
    pub _is_sleeping: bool,
    pub _hit_static_object_ids: Vec<SceneObjectID>,
    pub _max_impact_speed: f32,
}

pub struct DynamicItemBody {
    pub _body_handle: RigidBodyHandle,
    pub _collider_handle: ColliderHandle,
    pub _radius_hint: f32,
    pub _is_sphere: bool,
    pub _elapsed_sec: f32,
    pub _last_hit_static_ids: Vec<SceneObjectID>,
    pub _last_max_impact_speed: f32,
    pub _low_speed_timer_sec: f32,
}

#[derive(Clone, Debug)]
pub struct PhysicsHit {
    pub _scene_object_id: Option<SceneObjectID>,
    pub _toi: f32,
    pub _world_point: Vector3<f32>,
    pub _world_normal: Vector3<f32>,
}

pub struct PhysicsWorld {
    pub _gravity: Vec3,
    pub _integration_parameters: IntegrationParameters,
    pub _physics_pipeline: PhysicsPipeline,
    pub _collision_pipeline: CollisionPipeline,
    pub _island_manager: IslandManager,
    pub _broad_phase: DefaultBroadPhase,
    pub _narrow_phase: NarrowPhase,
    pub _rigid_body_set: RigidBodySet,
    pub _collider_set: ColliderSet,
    pub _impulse_joint_set: ImpulseJointSet,
    pub _multibody_joint_set: MultibodyJointSet,
    pub _soft_body_set: SoftBodySet,
    pub _ccd_solver: CCDSolver,
    pub _height_field_collider: Option<ColliderHandle>,
    pub _static_object_colliders: HashMap<SceneObjectID, Vec<ColliderHandle>>,
    pub _collider_to_scene_object: HashMap<ColliderHandle, SceneObjectID>,
    pub _dynamic_items: HashMap<u128, DynamicItemBody>,
    pub _ragdolls: HashMap<u64, RagdollInstance>,
    pub _next_ragdoll_id: u64,
    pub _cached_height_map_bounds: Option<BoundingBox>,
    pub _broad_phase_dirty: bool,
    pub _debug_draw_enabled: bool,
}

impl Default for PhysicsWorld {
    fn default() -> Self {
        Self::create_physics_world()
    }
}

impl PhysicsWorld {
    pub fn create_physics_world() -> Self {
        let mut integration_parameters = IntegrationParameters::default();
        integration_parameters.num_solver_iterations = ITEM_ONLY_SOLVER_ITERATIONS;
        integration_parameters.num_internal_pgs_iterations = ITEM_ONLY_INTERNAL_PGS_ITERATIONS;
        Self {
            _gravity: Vec3::new(0.0, DEFAULT_GRAVITY_Y, 0.0),
            _integration_parameters: integration_parameters,
            _physics_pipeline: PhysicsPipeline::new(),
            _collision_pipeline: CollisionPipeline::new(),
            _island_manager: IslandManager::new(),
            _broad_phase: BroadPhaseBvh::new(),
            _narrow_phase: NarrowPhase::new(),
            _rigid_body_set: RigidBodySet::new(),
            _collider_set: ColliderSet::new(),
            _impulse_joint_set: ImpulseJointSet::new(),
            _multibody_joint_set: MultibodyJointSet::new(),
            _soft_body_set: SoftBodySet::new(),
            _ccd_solver: CCDSolver::new(),
            _height_field_collider: None,
            _static_object_colliders: HashMap::new(),
            _collider_to_scene_object: HashMap::new(),
            _dynamic_items: HashMap::new(),
            _ragdolls: HashMap::new(),
            _next_ragdoll_id: 1,
            _cached_height_map_bounds: None,
            _broad_phase_dirty: false,
            _debug_draw_enabled: false,
        }
    }

    pub fn is_debug_draw_enabled(&self) -> bool {
        self._debug_draw_enabled
    }

    pub fn set_debug_draw_enabled(&mut self, enabled: bool) {
        self._debug_draw_enabled = enabled;
    }

    pub fn toggle_debug_draw(&mut self) -> bool {
        self._debug_draw_enabled = !self._debug_draw_enabled;
        self._debug_draw_enabled
    }

    pub fn clear(&mut self) {
        *self = Self {
            _debug_draw_enabled: self._debug_draw_enabled,
            ..Self::create_physics_world()
        };
    }

    pub fn static_collider_count(&self) -> usize {
        self._static_object_colliders.values().map(|v| v.len()).sum()
    }

    pub fn has_height_field(&self) -> bool {
        self._height_field_collider.is_some()
    }

    pub fn dynamic_item_count(&self) -> usize {
        self._dynamic_items.len()
    }

    pub fn has_dynamic_item(&self, item_id: u128) -> bool {
        self._dynamic_items.contains_key(&item_id)
    }

    pub fn spawn_dynamic_item(&mut self, item_id: u128, desc: &DynamicItemDesc) {
        self.remove_dynamic_item(item_id);
        let q_lh = lh_euler_to_quat(&desc._rotation_euler);
        let pose_rh = lh_to_rh_pose(&desc._position, &q_lh);
        let linvel_lh = clamp_vec3_magnitude(desc._linear_velocity, MAX_DYNAMIC_ITEM_LINEAR_SPEED);
        let angvel_lh = clamp_vec3_magnitude(desc._angular_velocity, MAX_DYNAMIC_ITEM_ANGULAR_SPEED);

        let is_sphere = matches!(desc._shape, DynamicItemShape::Sphere { .. });
        let (shape, radius_hint) = match desc._shape {
            DynamicItemShape::Sphere { _radius } => {
                let r = _radius.clamp(0.08, 2.0);
                (SharedShape::ball(r), r)
            }
            DynamicItemShape::Box { _half_extents } => {
                let hx = _half_extents.x.clamp(0.05, 2.0);
                let hy = _half_extents.y.clamp(0.05, 2.0);
                let hz = _half_extents.z.clamp(0.05, 2.0);
                (SharedShape::cuboid(hx, hy, hz), hx.min(hy).min(hz))
            }
            DynamicItemShape::CapsuleY { _half_height, _radius } => {
                let r = _radius.clamp(0.05, 1.5);
                let hh = _half_height.clamp(0.02, 2.0);
                (SharedShape::capsule_y(hh, r), r)
            }
        };

        let rb = RigidBodyBuilder::dynamic()
            .pose(pose_rh)
            .linvel(lh_to_rh_polar(&linvel_lh))
            .angvel(lh_to_rh_axial(&angvel_lh))
            .ccd_enabled(should_enable_dynamic_item_ccd(&linvel_lh, radius_hint))
            .linear_damping(DYNAMIC_ITEM_LINEAR_DAMPING)
            .angular_damping(if is_sphere {
                DYNAMIC_ITEM_ANGULAR_DAMPING_SPHERE
            } else {
                DYNAMIC_ITEM_ANGULAR_DAMPING_DEFAULT
            })
            .build();
        let rb_handle = self._rigid_body_set.insert(rb);

        let col = ColliderBuilder::new(shape)
            .restitution(desc._restitution.clamp(0.0, 0.9))
            .friction(desc._friction.clamp(0.05, 2.0))
            .mass(desc._mass.max(0.1))
            .collision_groups(make_interaction_groups(
                COLLISION_LAYER_PROJECTILE,
                COLLISION_LAYER_DEFAULT,
            ))
            .build();
        let col_handle = self._collider_set.insert_with_parent(col, rb_handle, &mut self._rigid_body_set);
        let _ = col_handle;

        self._dynamic_items.insert(
            item_id,
            DynamicItemBody {
                _body_handle: rb_handle,
                _collider_handle: col_handle,
                _radius_hint: radius_hint,
                _is_sphere: is_sphere,
                _elapsed_sec: 0.0,
                _last_hit_static_ids: Vec::new(),
                _last_max_impact_speed: 0.0,
                _low_speed_timer_sec: 0.0,
            },
        );
        self._broad_phase_dirty = true;
    }

    pub fn remove_dynamic_item(&mut self, item_id: u128) {
        if let Some(entry) = self._dynamic_items.remove(&item_id) {
            self._rigid_body_set.remove(
                entry._body_handle,
                &mut self._island_manager,
                &mut self._collider_set,
                &mut self._impulse_joint_set,
                &mut self._multibody_joint_set,
                &mut self._soft_body_set,
                true,
            );
            self._broad_phase_dirty = true;
        }
    }

    pub fn apply_dynamic_item_impulse(&mut self, item_id: u128, impulse_lh: &Vector3<f32>) {
        if !is_finite_vec3(impulse_lh) {
            return;
        }
        if let Some(entry) = self._dynamic_items.get(&item_id)
            && let Some(rb) = self._rigid_body_set.get_mut(entry._body_handle)
        {
            rb.apply_impulse(lh_to_rh_polar(impulse_lh), true);
            let linvel_lh = rh_to_lh_polar(rb.linvel());
            let want_ccd = should_enable_dynamic_item_ccd(&linvel_lh, entry._radius_hint);
            if rb.is_ccd_enabled() != want_ccd {
                rb.enable_ccd(want_ccd);
            }
            rb.wake_up(true);
        }
    }

    pub fn set_dynamic_item_velocity(
        &mut self,
        item_id: u128,
        linvel_lh: &Vector3<f32>,
        angvel_lh: Option<&Vector3<f32>>,
    ) {
        if !is_finite_vec3(linvel_lh) {
            return;
        }
        if let Some(entry) = self._dynamic_items.get_mut(&item_id)
            && let Some(rb) = self._rigid_body_set.get_mut(entry._body_handle)
        {
            let clamped_lin = clamp_vec3_magnitude(*linvel_lh, MAX_DYNAMIC_ITEM_LINEAR_SPEED);
            rb.set_linvel(lh_to_rh_polar(&clamped_lin), true);
            let want_ccd = should_enable_dynamic_item_ccd(&clamped_lin, entry._radius_hint);
            if rb.is_ccd_enabled() != want_ccd {
                rb.enable_ccd(want_ccd);
            }
            if let Some(ang) = angvel_lh
                && is_finite_vec3(ang)
            {
                let clamped_ang = clamp_vec3_magnitude(*ang, MAX_DYNAMIC_ITEM_ANGULAR_SPEED);
                rb.set_angvel(lh_to_rh_axial(&clamped_ang), true);
            }
            entry._low_speed_timer_sec = 0.0;
            rb.wake_up(true);
        }
    }

    pub fn apply_dynamic_item_velocity_delta(
        &mut self,
        item_id: u128,
        delta_linvel_lh: &Vector3<f32>,
        delta_angvel_lh: Option<&Vector3<f32>>,
    ) {
        if !is_finite_vec3(delta_linvel_lh) {
            return;
        }
        if let Some(entry) = self._dynamic_items.get_mut(&item_id)
            && let Some(rb) = self._rigid_body_set.get_mut(entry._body_handle)
        {
            let new_lin = clamp_vec3_magnitude(
                rh_to_lh_polar(rb.linvel()) + *delta_linvel_lh,
                MAX_DYNAMIC_ITEM_LINEAR_SPEED,
            );
            rb.set_linvel(lh_to_rh_polar(&new_lin), true);
            let want_ccd = should_enable_dynamic_item_ccd(&new_lin, entry._radius_hint);
            if rb.is_ccd_enabled() != want_ccd {
                rb.enable_ccd(want_ccd);
            }
            if let Some(delta_ang) = delta_angvel_lh
                && is_finite_vec3(delta_ang)
            {
                let new_ang =
                    clamp_vec3_magnitude(rh_to_lh_axial(rb.angvel()) + *delta_ang, MAX_DYNAMIC_ITEM_ANGULAR_SPEED);
                rb.set_angvel(lh_to_rh_axial(&new_ang), true);
            }
            entry._low_speed_timer_sec = 0.0;
            entry._elapsed_sec = 0.0;
            rb.wake_up(true);
        }
    }

    pub fn get_dynamic_item_state(&self, item_id: u128) -> Option<DynamicItemState> {
        let entry = self._dynamic_items.get(&item_id)?;
        let rb = self._rigid_body_set.get(entry._body_handle)?;
        let pos_lh = rh_to_lh_polar(rb.translation());
        let rot_lh = rh_to_lh_quat(*rb.rotation());
        let linvel_lh = rh_to_lh_polar(rb.linvel());
        let angvel_lh = rh_to_lh_axial(rb.angvel());
        if !is_finite_vec3(&pos_lh) {
            return None;
        }
        Some(DynamicItemState {
            _position: pos_lh,
            _rotation_euler: lh_quat_to_euler(&rot_lh),
            _linear_velocity: clamp_vec3_magnitude(linvel_lh, MAX_DYNAMIC_ITEM_LINEAR_SPEED),
            _angular_velocity: clamp_vec3_magnitude(angvel_lh, MAX_DYNAMIC_ITEM_ANGULAR_SPEED),
            _is_sleeping: rb.is_sleeping()
                || entry._low_speed_timer_sec >= DYNAMIC_ITEM_SLEEP_HOLD_SEC
                || entry._elapsed_sec >= DYNAMIC_ITEM_MAX_ACTIVE_SEC,
            _hit_static_object_ids: entry._last_hit_static_ids.clone(),
            _max_impact_speed: entry._last_max_impact_speed,
        })
    }

    pub fn clear_dynamic_item_hits(&mut self, item_id: u128) {
        if let Some(entry) = self._dynamic_items.get_mut(&item_id) {
            entry._last_hit_static_ids.clear();
            entry._last_max_impact_speed = 0.0;
        }
    }

    pub fn active_ragdoll_count(&self) -> usize {
        self._ragdolls.values().filter(|r| !r._is_frozen).count()
    }

    fn freeze_ragdoll_by_id(&mut self, ragdoll_id: u64) {
        let snapshot = self.build_ragdoll_snapshot_from_id(ragdoll_id, true);
        let Some(entry) = self._ragdolls.get_mut(&ragdoll_id) else {
            return;
        };
        if entry._is_frozen {
            return;
        }
        for jh in entry._joints.drain(..) {
            self._impulse_joint_set.remove(jh, true);
        }
        for bone in &entry._bones {
            self._rigid_body_set.remove(
                bone._body_handle,
                &mut self._island_manager,
                &mut self._collider_set,
                &mut self._impulse_joint_set,
                &mut self._multibody_joint_set,
                &mut self._soft_body_set,
                true,
            );
        }
        entry._bones.clear();
        entry._is_frozen = true;
        entry._frozen_snapshot = snapshot;
        self._broad_phase_dirty = true;
    }

    fn build_ragdoll_snapshot_from_id(&self, ragdoll_id: u64, force_frozen: bool) -> Option<RagdollPoseSnapshot> {
        let entry = self._ragdolls.get(&ragdoll_id)?;
        if entry._is_frozen {
            return entry._frozen_snapshot.clone();
        }
        let mut overrides = Vec::with_capacity(entry._bones.len() + entry._followers.len());
        let mut driver_poses: Vec<Option<(Vector3<f32>, Quaternion<f32>)>> = vec![None; entry._bones.len()];
        let mut root_pos = Vector3::zeros();
        let mut found_root = false;
        let mut bounds_min = Vector3::new(f32::MAX, f32::MAX, f32::MAX);
        let mut bounds_max = Vector3::new(f32::MIN, f32::MIN, f32::MIN);

        for (body_idx, bone) in entry._bones.iter().enumerate() {
            let Some(rb) = self._rigid_body_set.get(bone._body_handle) else {
                continue;
            };
            let (cap_pos_lh, cap_rot_lh) = rh_to_lh_pose(rb.position());
            if !is_finite_vec3(&cap_pos_lh) {
                continue;
            }
            let r_pad = bone._scaled_half_length + bone._scaled_radius;
            bounds_min = bounds_min.inf(&(cap_pos_lh - Vector3::new(r_pad, r_pad, r_pad)));
            bounds_max = bounds_max.sup(&(cap_pos_lh + Vector3::new(r_pad, r_pad, r_pad)));

            let ov = build_bone_override_from_capsule_pose(&bone._spec, &cap_pos_lh, &cap_rot_lh, &bone._bone_scale);
            if let (Some(bp), Some(br)) = (ov._position, ov._rotation) {
                driver_poses[body_idx] = Some((bp, br));
            }
            if bone._spec._bone_name == entry._root_bone_name {
                if let Some(p) = ov._position {
                    root_pos = p;
                    found_root = true;
                }
            }
            overrides.push(ov);
        }

        for follower in &entry._followers {
            let Some(Some((driver_pos, driver_rot))) = driver_poses.get(follower._driver_body_idx) else {
                continue;
            };
            let uq_driver = UnitQuaternion::from_quaternion(driver_rot.normalize());
            let f_pos = *driver_pos + uq_driver * follower._rel_pos_lh;
            let f_rot = (*driver_rot * follower._rel_rot_lh).normalize();
            if !is_finite_vec3(&f_pos) {
                continue;
            }
            bounds_min = bounds_min.inf(&f_pos);
            bounds_max = bounds_max.sup(&f_pos);
            overrides.push(BoneTransformOverride {
                _bone_name: follower._bone_name.clone(),
                _space: BoneOverrideSpace::World,
                _position: Some(f_pos),
                _rotation: Some(f_rot),
                _scale: None,
                _weight: 1.0,
            });
        }

        if overrides.is_empty() {
            return None;
        }
        if !found_root {
            root_pos = overrides[0]._position.unwrap_or(Vector3::zeros());
        }
        if bounds_min.x > bounds_max.x {
            bounds_min = root_pos - Vector3::new(0.5, 0.5, 0.5);
            bounds_max = root_pos + Vector3::new(0.5, 0.5, 0.5);
        }
        Some(RagdollPoseSnapshot {
            _bone_overrides: overrides,
            _root_world_pos: root_pos,
            _bounds_min: bounds_min,
            _bounds_max: bounds_max,
            _is_frozen: force_frozen || entry._is_frozen,
        })
    }

    pub fn spawn_ragdoll(
        &mut self,
        object_world_transform: &nalgebra::Matrix4<f32>,
        skeleton: &SkeletonData,
        bone_model_transforms: &[nalgebra::Matrix4<f32>],
        profile: &RagdollHitboxProfile,
        hit_bone_name: Option<&str>,
        initial_impulse_lh: &Vector3<f32>,
        is_underwater: bool,
    ) -> Option<u64> {
        let empty_vels: HashMap<String, BoneInitialVelocity> = HashMap::new();
        let params = RagdollImpulseParams {
            _hit_bone_name: hit_bone_name.map(str::to_string),
            _impact_delta_v_lh: *initial_impulse_lh,
            ..Default::default()
        };
        self.spawn_ragdoll_with_kinematics(
            object_world_transform,
            skeleton,
            bone_model_transforms,
            profile,
            &empty_vels,
            &params,
            is_underwater,
        )
    }

    pub fn spawn_ragdoll_with_kinematics(
        &mut self,
        object_world_transform: &nalgebra::Matrix4<f32>,
        skeleton: &SkeletonData,
        bone_model_transforms: &[nalgebra::Matrix4<f32>],
        profile: &RagdollHitboxProfile,
        per_bone_velocities: &HashMap<String, BoneInitialVelocity>,
        impulse_params: &RagdollImpulseParams,
        is_underwater: bool,
    ) -> Option<u64> {
        if !profile._enabled || profile._capsules.is_empty() {
            return None;
        }

        // Enforce active ragdoll budget by freezing the oldest active ragdoll
        let active_count = self.active_ragdoll_count();
        if active_count >= MAX_ACTIVE_RAGDOLLS {
            let oldest_id = self._ragdolls.values().filter(|r| !r._is_frozen).min_by_key(|r| r._id).map(|r| r._id);
            if let Some(id) = oldest_id {
                self.freeze_ragdoll_by_id(id);
            }
        }

        let ragdoll_id = self._next_ragdoll_id;
        self._next_ragdoll_id += 1;

        let mut bone_bodies: Vec<RagdollBoneBody> = Vec::with_capacity(profile._capsules.len());
        let mut name_to_body_idx: HashMap<String, usize> = HashMap::new();
        let mut bone_world_origins: Vec<Vector3<f32>> = Vec::with_capacity(profile._capsules.len());

        let (lin_damp, ang_damp, grav_scale) = if is_underwater {
            (
                RAGDOLL_UNDERWATER_DAMPING,
                RAGDOLL_UNDERWATER_DAMPING,
                RAGDOLL_UNDERWATER_GRAVITY_SCALE,
            )
        } else {
            (RAGDOLL_DEFAULT_LINEAR_DAMPING, RAGDOLL_DEFAULT_ANGULAR_DAMPING, 1.0)
        };
        let restitution = impulse_params._restitution_override.unwrap_or(RAGDOLL_DEFAULT_RESTITUTION).clamp(0.0, 0.75);
        let lift_lh = if is_finite_vec3(&impulse_params._lift_offset_lh) {
            impulse_params._lift_offset_lh
        } else {
            Vector3::zeros()
        };

        for spec in &profile._capsules {
            let Some(&bone_idx) = skeleton._bone_index_map.get(&spec._bone_name) else {
                continue;
            };
            let Some(bone_model) = bone_model_transforms.get(bone_idx) else {
                continue;
            };
            let bone_world = object_world_transform * bone_model;
            let (raw_bone_pos_lh, bone_rot_lh, bone_scale) = decompose_lh_matrix(&bone_world);
            if !is_finite_vec3(&raw_bone_pos_lh) {
                continue;
            }
            let bone_pos_lh = raw_bone_pos_lh + lift_lh;
            let uq_bone = UnitQuaternion::from_quaternion(bone_rot_lh.normalize());
            let rel_scale = bone_scale / spec._rest_scale.max(1e-4);
            let scaled_offset = spec._local_offset.component_mul(&rel_scale);
            let raw_cap_pos_lh = raw_bone_pos_lh + uq_bone * scaled_offset;
            let cap_rot_lh = (bone_rot_lh * spec._local_rot).normalize();
            let cap_pos_lh = raw_cap_pos_lh + lift_lh;
            let pose_rh = lh_to_rh_pose(&cap_pos_lh, &cap_rot_lh);

            let rb = RigidBodyBuilder::dynamic()
                .pose(pose_rh)
                .linear_damping(lin_damp)
                .angular_damping(ang_damp)
                .gravity_scale(grav_scale)
                .build();
            let rb_handle = self._rigid_body_set.insert(rb);

            let scale_ratio = compute_capsule_scale_ratio(&bone_scale, spec._rest_scale);
            let scaled_half_len = (spec._half_length * scale_ratio).max(0.03);
            let scaled_radius = (spec._radius * scale_ratio).max(0.04);
            let col = ColliderBuilder::capsule_y(scaled_half_len, scaled_radius)
                .mass(spec._mass.max(0.5))
                .friction(RAGDOLL_DEFAULT_FRICTION)
                .restitution(restitution)
                .collision_groups(make_interaction_groups(
                    COLLISION_LAYER_RAGDOLL,
                    COLLISION_LAYER_DEFAULT | COLLISION_LAYER_PROJECTILE,
                ))
                .build();
            let col_handle = self._collider_set.insert_with_parent(col, rb_handle, &mut self._rigid_body_set);

            let local_idx = bone_bodies.len();
            name_to_body_idx.insert(spec._bone_name.clone(), local_idx);
            bone_world_origins.push(bone_pos_lh);
            bone_bodies.push(RagdollBoneBody {
                _spec: spec.clone(),
                _bone_scale: bone_scale,
                _scaled_half_length: scaled_half_len,
                _scaled_radius: scaled_radius,
                _body_handle: rb_handle,
                _collider_handle: col_handle,
            });
        }

        if bone_bodies.is_empty() {
            return None;
        }

        // Connect parent-child bodies with frame-aligned GenericJoints anchored at the child bone's origin
        // so initial relative rotation in joint space is exactly zero (no Frame-1 snap impulse).
        let mut joints: Vec<ImpulseJointHandle> = Vec::new();
        for i in 0..bone_bodies.len() {
            let Some(ref parent_name) = bone_bodies[i]._spec._parent_bone_name else {
                continue;
            };
            let Some(&parent_idx) = name_to_body_idx.get(parent_name) else {
                continue;
            };
            if parent_idx == i {
                continue;
            }
            let anchor_rh = lh_to_rh_polar(&bone_world_origins[i]);
            let parent_pose = *self._rigid_body_set[bone_bodies[parent_idx]._body_handle].position();
            let child_pose = *self._rigid_body_set[bone_bodies[i]._body_handle].position();
            let joint_world = Pose::from_parts(anchor_rh, child_pose.rotation);
            let frame1 = parent_pose.inv_mul(&joint_world);
            let frame2 = child_pose.inv_mul(&joint_world);

            let swing = bone_bodies[i]._spec._swing_limit_rad;
            let twist = bone_bodies[i]._spec._twist_limit_rad;
            let joint = GenericJointBuilder::new(JointAxesMask::LOCKED_SPHERICAL_AXES)
                .local_frame1(frame1)
                .local_frame2(frame2)
                .contacts_enabled(false)
                .limits(JointAxis::AngX, [-swing, swing])
                .limits(JointAxis::AngY, [-twist, twist])
                .limits(JointAxis::AngZ, [-swing, swing])
                .build();
            let jh = self._impulse_joint_set.insert(
                bone_bodies[parent_idx]._body_handle,
                bone_bodies[i]._body_handle,
                joint,
                true,
            );
            joints.push(jh);
        }

        // Compute ragdoll center of mass and scalar rotational inertia in RH coordinates.
        let mut total_mass = 0.0_f32;
        let mut weighted_pos_rh = Vec3::ZERO;
        for bone in &bone_bodies {
            let m = bone._spec._mass.max(1.0);
            let p = self._rigid_body_set[bone._body_handle].translation();
            total_mass += m;
            weighted_pos_rh += p * m;
        }
        let total_mass = total_mass.max(1.0);
        let com_rh = weighted_pos_rh / total_mass;

        let mut i_com = 0.0_f32;
        for bone in &bone_bodies {
            let m = bone._spec._mass.max(1.0);
            let p = self._rigid_body_set[bone._body_handle].translation();
            let r_sq = (p - com_rh).length_squared();
            let rad = bone._scaled_radius.max(0.04);
            let hlen = bone._scaled_half_length.max(0.03);
            i_com += m * (r_sq + 0.25 * rad * rad + (1.0 / 3.0) * hlen * hlen);
        }
        let i_com = i_com.max(1.0);

        let matched_hit_idx = impulse_params._hit_bone_name.as_deref().and_then(|n| name_to_body_idx.get(n).copied());
        let hit_body_idx =
            matched_hit_idx.or_else(|| name_to_body_idx.get(&profile._root_bone_name).copied()).unwrap_or(0);

        let hit_point_rh = if let Some(pt_lh) = impulse_params._hit_world_point_lh
            && is_finite_vec3(&pt_lh)
        {
            lh_to_rh_polar(&(pt_lh + lift_lh))
        } else if let Some(idx) = matched_hit_idx {
            self._rigid_body_set[bone_bodies[idx]._body_handle].translation()
        } else {
            com_rh
        };

        let mass_scale = if impulse_params._mass_response_exponent > 0.0 && impulse_params._reference_mass_kg > 0.0 {
            (impulse_params._reference_mass_kg / total_mass)
                .powf(impulse_params._mass_response_exponent)
                .clamp(RAGDOLL_MASS_SCALE_MIN, RAGDOLL_MASS_SCALE_MAX)
        } else {
            1.0
        };
        let impact_dv_lh =
            clamp_vec3_magnitude(impulse_params._impact_delta_v_lh * mass_scale, MAX_RAGDOLL_LINEAR_SPEED);
        let impact_dv_rh = lh_to_rh_polar(&impact_dv_lh);
        let lever_rh = hit_point_rh - com_rh;
        let total_j_rh = impact_dv_rh * total_mass;
        let omega_from_hit_rh = lever_rh.cross(total_j_rh) * (RAGDOLL_COM_TORQUE_SCALE / i_com);
        let omega_extra_rh = if is_finite_vec3(&impulse_params._extra_com_angvel_lh) {
            lh_to_rh_axial(&impulse_params._extra_com_angvel_lh)
        } else {
            Vec3::ZERO
        };
        let omega_com_rh = clamp_rh_vec3_magnitude(omega_from_hit_rh + omega_extra_rh, RAGDOLL_MAX_COM_OMEGA);

        let whiplash_ratio = impulse_params._whiplash_ratio.clamp(0.0, 0.5);
        let base_impact_rh = impact_dv_rh * (1.0 - whiplash_ratio * 0.25);

        for bone in &bone_bodies {
            if let Some(rb) = self._rigid_body_set.get_mut(bone._body_handle) {
                let bone_pos_rh = rb.translation();
                let r_i_rh = bone_pos_rh - com_rh;
                let inherited = per_bone_velocities.get(&bone._spec._bone_name).copied().unwrap_or_default();
                let inherited_lin_rh =
                    lh_to_rh_polar(&clamp_vec3_magnitude(inherited._linvel_lh, MAX_RAGDOLL_LINEAR_SPEED));
                let inherited_ang_rh =
                    lh_to_rh_axial(&clamp_vec3_magnitude(inherited._angvel_lh, MAX_RAGDOLL_ANGULAR_SPEED));

                let v_rh = clamp_rh_vec3_magnitude(
                    inherited_lin_rh + base_impact_rh + omega_com_rh.cross(r_i_rh),
                    MAX_RAGDOLL_LINEAR_SPEED,
                );
                let w_rh = clamp_rh_vec3_magnitude(inherited_ang_rh + omega_com_rh, MAX_RAGDOLL_ANGULAR_SPEED);
                rb.set_linvel(v_rh, true);
                rb.set_angvel(w_rh, true);
            }
        }

        // Local whiplash kick on the struck bone without tearing parent-child joints.
        if whiplash_ratio > 0.0
            && impact_dv_rh.length_squared() > 1e-4
            && let Some(hit_bone) = bone_bodies.get(hit_body_idx)
            && let Some(rb) = self._rigid_body_set.get_mut(hit_bone._body_handle)
        {
            let hit_mass = hit_bone._spec._mass.max(1.0);
            let whiplash_dv_rh = clamp_rh_vec3_magnitude(impact_dv_rh * whiplash_ratio, RAGDOLL_MAX_WHIPLASH_DELTA_V);
            rb.apply_impulse_at_point(whiplash_dv_rh * hit_mass, hit_point_rh, true);
            let clamped_lin = clamp_rh_vec3_magnitude(rb.linvel(), MAX_RAGDOLL_LINEAR_SPEED);
            let clamped_ang = clamp_rh_vec3_magnitude(rb.angvel(), MAX_RAGDOLL_ANGULAR_SPEED);
            rb.set_linvel(clamped_lin, true);
            rb.set_angvel(clamped_ang, true);
        }

        let mut followers: Vec<RagdollFollowerBody> = Vec::with_capacity(profile._followers.len());
        for f_spec in &profile._followers {
            let Some(&driver_body_idx) = name_to_body_idx.get(&f_spec._driver_bone_name) else {
                continue;
            };
            let Some(&driver_bone_idx) = skeleton._bone_index_map.get(&f_spec._driver_bone_name) else {
                continue;
            };
            let Some(&follower_bone_idx) = skeleton._bone_index_map.get(&f_spec._bone_name) else {
                continue;
            };
            let (Some(driver_model), Some(follower_model)) = (
                bone_model_transforms.get(driver_bone_idx),
                bone_model_transforms.get(follower_bone_idx),
            ) else {
                continue;
            };
            let (driver_pos, driver_rot, _) = decompose_lh_matrix(&(object_world_transform * driver_model));
            let (follower_pos, follower_rot, _) = decompose_lh_matrix(&(object_world_transform * follower_model));
            if !is_finite_vec3(&driver_pos) || !is_finite_vec3(&follower_pos) {
                continue;
            }
            let uq_driver_inv = UnitQuaternion::from_quaternion(driver_rot.normalize()).inverse();
            let rel_pos_lh = uq_driver_inv * (follower_pos - driver_pos);
            let rel_rot_lh = (*uq_driver_inv.quaternion() * follower_rot.normalize()).normalize();
            followers.push(RagdollFollowerBody {
                _bone_name: f_spec._bone_name.clone(),
                _driver_body_idx: driver_body_idx,
                _rel_pos_lh: rel_pos_lh,
                _rel_rot_lh: rel_rot_lh,
            });
        }

        self._ragdolls.insert(
            ragdoll_id,
            RagdollInstance {
                _id: ragdoll_id,
                _root_bone_name: profile._root_bone_name.clone(),
                _bones: bone_bodies,
                _followers: followers,
                _joints: joints,
                _elapsed_sec: 0.0,
                _low_speed_timer_sec: 0.0,
                _is_frozen: false,
                _is_underwater: is_underwater,
                _frozen_snapshot: None,
            },
        );
        self._broad_phase_dirty = true;
        Some(ragdoll_id)
    }

    pub fn sample_ragdoll_pose(&self, ragdoll_id: u64) -> Option<RagdollPoseSnapshot> {
        self.build_ragdoll_snapshot_from_id(ragdoll_id, false)
    }

    pub fn is_ragdoll_frozen(&self, ragdoll_id: u64) -> bool {
        self._ragdolls.get(&ragdoll_id).is_none_or(|r| r._is_frozen)
    }

    pub fn remove_ragdoll(&mut self, ragdoll_id: u64) {
        let Some(entry) = self._ragdolls.remove(&ragdoll_id) else {
            return;
        };
        for jh in entry._joints {
            self._impulse_joint_set.remove(jh, true);
        }
        for bone in entry._bones {
            self._rigid_body_set.remove(
                bone._body_handle,
                &mut self._island_manager,
                &mut self._collider_set,
                &mut self._impulse_joint_set,
                &mut self._multibody_joint_set,
                &mut self._soft_body_set,
                true,
            );
        }
        self._broad_phase_dirty = true;
    }

    fn flush_broad_phase_if_dirty(&mut self) {
        if !self._broad_phase_dirty {
            return;
        }
        self._collision_pipeline.step(
            self._integration_parameters.prediction_distance(),
            &mut self._island_manager,
            &mut self._broad_phase,
            &mut self._narrow_phase,
            &mut self._rigid_body_set,
            &mut self._collider_set,
            &(),
            &(),
        );
        self._broad_phase_dirty = false;
    }

    /// Mirrors `HeightMapData` into a static Rapier `HeightField`.
    /// Because `HEIGHT_MAP_INVERT_TEXCOORD_Y == true`, row 0 corresponds to `+Z max` (LH) which maps to
    /// `-Z max` (RH min Z), matching `parry3d::shape::HeightField`'s row-major `+Z` axis directly.
    pub fn sync_height_map(&mut self, height_map: &HeightMapData) {
        if !height_map.is_initialized() {
            return;
        }

        if let Some(old_handle) = self._height_field_collider.take() {
            self._collider_set.remove(
                old_handle,
                &mut self._island_manager,
                &mut self._rigid_body_set,
                &mut self._soft_body_set,
                false,
            );
            self._broad_phase_dirty = true;
        }

        if height_map.get_lod_count() == 0 {
            return;
        }
        let (w0, h0) = height_map.get_lod_dimensions(0);
        if w0 < 2 || h0 < 2 {
            return;
        }
        let Some(lod0_heights) = height_map.get_lod_heights(0) else {
            return;
        };

        let src_w = w0 as usize;
        let src_h = h0 as usize;
        let ncols = src_w.min(MAX_HEIGHTFIELD_RESOLUTION as usize).max(2);
        let nrows = src_h.min(MAX_HEIGHTFIELD_RESOLUTION as usize).max(2);
        let bbox = height_map.get_bounding_box();
        let min_y = bbox._min.y;
        let dead_zone = height_map.get_dead_zone();
        let span_x = (bbox._extents.x * 2.0).max(0.01);
        let span_z = (bbox._extents.z * 2.0).max(0.01);

        // Bilinearly resample LOD 0 instead of using higher MAX-height mipmaps so sloped terrain
        // does not puff upward or create stair-step bias against `get_height_bilinear(..., 0)`.
        // Array2 flat_index(i, j) = i + j * nrows (column-major).
        // i = row (0..nrows -> RH Z from -span_z/2 to +span_z/2, matching LH +max.z down to +min.z).
        // j = col (0..ncols -> RH X from -span_x/2 to +span_x/2, matching LH +min.x up to +max.x).
        let mut col_major = vec![0.0_f32; nrows * ncols];
        for i in 0..nrows {
            let fy = (i as f32 / (nrows - 1) as f32) * (src_h - 1) as f32;
            let y0 = (fy.floor() as usize).min(src_h - 1);
            let y1 = (y0 + 1).min(src_h - 1);
            let ty = fy - y0 as f32;
            for j in 0..ncols {
                let rel_h = if ncols == src_w && nrows == src_h {
                    lod0_heights.get(i * src_w + j).copied().unwrap_or(0.0)
                } else {
                    let fx = (j as f32 / (ncols - 1) as f32) * (src_w - 1) as f32;
                    let x0 = (fx.floor() as usize).min(src_w - 1);
                    let x1 = (x0 + 1).min(src_w - 1);
                    let tx = fx - x0 as f32;
                    let h00 = lod0_heights.get(y0 * src_w + x0).copied().unwrap_or(0.0);
                    let h10 = lod0_heights.get(y0 * src_w + x1).copied().unwrap_or(0.0);
                    let h01 = lod0_heights.get(y1 * src_w + x0).copied().unwrap_or(0.0);
                    let h11 = lod0_heights.get(y1 * src_w + x1).copied().unwrap_or(0.0);
                    let h_top = h00 + (h10 - h00) * tx;
                    let h_bot = h01 + (h11 - h01) * tx;
                    h_top + (h_bot - h_top) * ty
                };
                let world_y = dead_zone.max(min_y + rel_h);
                col_major[i + j * nrows] = world_y;
            }
        }

        let heights_array = Array2::new(nrows, ncols, col_major);
        let scale = Vec3::new(span_x, 1.0, span_z);
        let shape = SharedShape::heightfield_with_flags(heights_array, scale, HeightFieldFlags::FIX_INTERNAL_EDGES);
        let center_lh = Vector3::new(bbox._center.x, 0.0, bbox._center.z);
        let pose_rh = Pose::from_translation(lh_to_rh_polar(&center_lh));

        let collider = ColliderBuilder::new(shape)
            .position(pose_rh)
            .friction(0.75)
            .restitution(0.15)
            .collision_groups(crate::physics::collision_shape::make_interaction_groups(
                crate::scene::collision::COLLISION_LAYER_DEFAULT,
                COLLISION_LAYER_ALL,
            ))
            .build();
        let handle = self._collider_set.insert(collider);
        self._height_field_collider = Some(handle);
        self._cached_height_map_bounds = Some(bbox.clone());
        self._broad_phase_dirty = true;
    }

    pub fn register_static_object_collisions(&mut self, object_id: SceneObjectID, collisions: &[CollisionData]) {
        self.unregister_static_object(object_id);
        let mut handles = Vec::with_capacity(collisions.len());
        for col in collisions {
            if let Some((shape, pose_rh, groups)) = build_rapier_shape_from_collision_data(col, None) {
                let collider = ColliderBuilder::new(shape)
                    .position(pose_rh)
                    .friction(0.6)
                    .restitution(0.25)
                    .collision_groups(groups)
                    .build();
                let handle = self._collider_set.insert(collider);
                self._collider_to_scene_object.insert(handle, object_id);
                handles.push(handle);
            }
        }
        if !handles.is_empty() {
            self._static_object_colliders.insert(object_id, handles);
            self._broad_phase_dirty = true;
        }
    }

    pub fn register_static_object(&mut self, object_id: SceneObjectID, collision: &CollisionData) {
        self.register_static_object_collisions(object_id, std::slice::from_ref(collision));
    }

    pub fn unregister_static_object(&mut self, object_id: SceneObjectID) {
        if let Some(handles) = self._static_object_colliders.remove(&object_id) {
            for handle in handles {
                self._collider_to_scene_object.remove(&handle);
                self._collider_set.remove(
                    handle,
                    &mut self._island_manager,
                    &mut self._rigid_body_set,
                    &mut self._soft_body_set,
                    false,
                );
            }
            self._broad_phase_dirty = true;
        }
    }

    pub fn cast_ray(
        &mut self,
        origin_lh: &Vector3<f32>,
        dir_lh: &Vector3<f32>,
        max_toi: f32,
        layer_mask: CollisionMask,
    ) -> Option<PhysicsHit> {
        self.flush_broad_phase_if_dirty();
        let dir_norm = dir_lh.try_normalize(1e-6)?;
        let ray = Ray::new(lh_to_rh_polar(origin_lh), lh_to_rh_polar(&dir_norm));
        let filter = QueryFilter::default().groups(make_query_filter_groups(layer_mask));
        let dispatcher = DefaultQueryDispatcher;
        let query_pipeline =
            self._broad_phase.as_query_pipeline(&dispatcher, &self._rigid_body_set, &self._collider_set, filter);

        let (handle, hit) = query_pipeline.cast_ray_and_get_normal(&ray, max_toi, true)?;
        let hit_pt_rh = ray.point_at(hit.time_of_impact);
        Some(PhysicsHit {
            _scene_object_id: self._collider_to_scene_object.get(&handle).copied(),
            _toi: hit.time_of_impact,
            _world_point: rh_to_lh_polar(hit_pt_rh),
            _world_normal: rh_to_lh_polar(hit.normal),
        })
    }

    pub fn cast_sphere(
        &mut self,
        start_lh: &Vector3<f32>,
        end_lh: &Vector3<f32>,
        radius: f32,
        layer_mask: CollisionMask,
    ) -> Option<PhysicsHit> {
        self.flush_broad_phase_if_dirty();
        let delta_lh = end_lh - start_lh;
        let dist = delta_lh.norm();
        if dist <= 1e-6 {
            return None;
        }
        let shape = SharedShape::ball(radius.max(0.01));
        let shape_pos = Pose::from_translation(lh_to_rh_polar(start_lh));
        let shape_vel = lh_to_rh_polar(&delta_lh);
        let options = ShapeCastOptions {
            max_time_of_impact: 1.0,
            target_distance: 0.0,
            stop_at_penetration: true,
            compute_impact_geometry_on_penetration: true,
        };
        let filter = QueryFilter::default().groups(make_query_filter_groups(layer_mask));
        let dispatcher = DefaultQueryDispatcher;
        let query_pipeline =
            self._broad_phase.as_query_pipeline(&dispatcher, &self._rigid_body_set, &self._collider_set, filter);

        let (handle, hit) = query_pipeline.cast_shape(&shape_pos, shape_vel, shape.as_ref(), options)?;
        Some(PhysicsHit {
            _scene_object_id: self._collider_to_scene_object.get(&handle).copied(),
            _toi: hit.time_of_impact,
            _world_point: rh_to_lh_polar(hit.witness1),
            _world_normal: rh_to_lh_polar(hit.normal1),
        })
    }

    pub fn step(&mut self, fixed_dt: f32, height_map: Option<&HeightMapData>, sea_height: Option<f32>) {
        let has_awake_body = self._rigid_body_set.iter().any(|(_, rb)| rb.is_dynamic() && !rb.is_sleeping());
        let has_active_ragdoll = self._ragdolls.values().any(|r| !r._is_frozen);
        if !has_awake_body && !has_active_ragdoll {
            return;
        }
        let dt = fixed_dt.clamp(1.0 / 240.0, 1.0 / 20.0);

        if has_awake_body {
            self._integration_parameters.dt = dt;

            // Pre-step underwater buoyancy/drag for dynamic items
            let valid_sea = sea_height.filter(|sh| sh.is_finite() && *sh > -1e10);
            for entry in self._dynamic_items.values() {
                if let Some(rb) = self._rigid_body_set.get_mut(entry._body_handle) {
                    if rb.is_sleeping() {
                        continue;
                    }
                    let pos_y = rb.translation().y;
                    if let Some(sh) = valid_sea
                        && pos_y < sh
                    {
                        rb.set_gravity_scale(DYNAMIC_ITEM_WATER_GRAVITY_SCALE, true);
                        let drag = (-DYNAMIC_ITEM_WATER_DRAG * dt).exp();
                        rb.set_linvel(rb.linvel() * drag, true);
                        rb.set_angvel(rb.angvel() * drag, true);
                    } else {
                        rb.set_gravity_scale(1.0, false);
                    }
                }
            }

            if has_active_ragdoll {
                self._integration_parameters.num_solver_iterations = RAGDOLL_SOLVER_ITERATIONS;
                self._integration_parameters.num_internal_pgs_iterations = RAGDOLL_INTERNAL_PGS_ITERATIONS;
            } else {
                self._integration_parameters.num_solver_iterations = ITEM_ONLY_SOLVER_ITERATIONS;
                self._integration_parameters.num_internal_pgs_iterations = ITEM_ONLY_INTERNAL_PGS_ITERATIONS;
            }

            self._physics_pipeline.step(
                self._gravity,
                &self._integration_parameters,
                &mut self._island_manager,
                &mut self._broad_phase,
                &mut self._narrow_phase,
                &mut self._rigid_body_set,
                &mut self._collider_set,
                &mut self._impulse_joint_set,
                &mut self._multibody_joint_set,
                &mut self._soft_body_set,
                &mut self._ccd_solver,
                &(),
                &(),
            );
            self._broad_phase_dirty = false;

            // Post-step dynamic item contact recording, rolling drag, velocity clamp, NaN guard, and HeightMap floor safety
            for entry in self._dynamic_items.values_mut() {
                entry._elapsed_sec += dt;
                let Some(rb) = self._rigid_body_set.get_mut(entry._body_handle) else {
                    continue;
                };
                if rb.is_sleeping() {
                    continue;
                }
                let mut pos_lh = rh_to_lh_polar(rb.translation());
                let mut linvel_lh = rh_to_lh_polar(rb.linvel());
                let mut angvel_lh = rh_to_lh_axial(rb.angvel());

                if !is_finite_vec3(&pos_lh) || !is_finite_vec3(&linvel_lh) || !is_finite_vec3(&angvel_lh) {
                    linvel_lh = Vector3::zeros();
                    angvel_lh = Vector3::zeros();
                    rb.set_linvel(Vec3::ZERO, false);
                    rb.set_angvel(Vec3::ZERO, false);
                } else {
                    let clamped_lin = clamp_vec3_magnitude(linvel_lh, MAX_DYNAMIC_ITEM_LINEAR_SPEED);
                    let clamped_ang = clamp_vec3_magnitude(angvel_lh, MAX_DYNAMIC_ITEM_ANGULAR_SPEED);
                    if clamped_lin != linvel_lh {
                        linvel_lh = clamped_lin;
                        rb.set_linvel(lh_to_rh_polar(&linvel_lh), false);
                    }
                    if clamped_ang != angvel_lh {
                        angvel_lh = clamped_ang;
                        rb.set_angvel(lh_to_rh_axial(&angvel_lh), false);
                    }
                }

                let mut ground_y_opt: Option<f32> = None;
                if let Some(hm) = height_map
                    && hm.is_initialized()
                    && is_finite_vec3(&pos_lh)
                {
                    let ground_y = hm.get_height_bilinear(&pos_lh, 0);
                    ground_y_opt = Some(ground_y);
                    let min_y = ground_y + entry._radius_hint * 0.5;
                    if pos_lh.y < min_y {
                        pos_lh.y = min_y;
                        rb.set_translation(lh_to_rh_polar(&pos_lh), false);
                        if linvel_lh.y < 0.0 {
                            linvel_lh.y = 0.0;
                            rb.set_linvel(lh_to_rh_polar(&linvel_lh), false);
                        }
                    }
                }

                // Record active contact pairs against static scene objects
                let mut has_any_contact = false;
                let impact_speed = linvel_lh.magnitude();
                let col_handle = entry._collider_handle;
                for pair in self._narrow_phase.contact_pairs_with(col_handle) {
                    if !pair.has_any_active_contact() {
                        continue;
                    }
                    has_any_contact = true;
                    let other = if pair.collider1 == col_handle {
                        pair.collider2
                    } else {
                        pair.collider1
                    };
                    if let Some(&scene_id) = self._collider_to_scene_object.get(&other)
                        && !entry._last_hit_static_ids.contains(&scene_id)
                    {
                        entry._last_hit_static_ids.push(scene_id);
                        if impact_speed > entry._last_max_impact_speed {
                            entry._last_max_impact_speed = impact_speed;
                        }
                    }
                }

                // Apply rolling/sliding ground drag only on flat/gentle slopes so spheres settle crisply
                // on grass without stalling on steeper hills.
                let is_grounded = has_any_contact
                    || ground_y_opt
                        .is_some_and(|gy| pos_lh.y <= gy + entry._radius_hint * 1.2 && linvel_lh.y.abs() < 1.2);
                if is_grounded && !rb.is_sleeping() {
                    let is_gentle_slope = if let Some(hm) = height_map
                        && hm.is_initialized()
                    {
                        let eps = 0.35;
                        let hx = hm.get_height_bilinear(&Vector3::new(pos_lh.x + eps, pos_lh.y, pos_lh.z), 0)
                            - hm.get_height_bilinear(&Vector3::new(pos_lh.x - eps, pos_lh.y, pos_lh.z), 0);
                        let hz = hm.get_height_bilinear(&Vector3::new(pos_lh.x, pos_lh.y, pos_lh.z + eps), 0)
                            - hm.get_height_bilinear(&Vector3::new(pos_lh.x, pos_lh.y, pos_lh.z - eps), 0);
                        let normal = Vector3::new(-hx, 2.0 * eps, -hz).normalize();
                        normal.y >= DYNAMIC_ITEM_GENTLE_SLOPE_NORMAL_Y
                    } else {
                        true
                    };
                    if is_gentle_slope {
                        let drag_rate = if entry._is_sphere {
                            DYNAMIC_ITEM_GROUND_ROLL_DRAG_SPHERE
                        } else {
                            DYNAMIC_ITEM_GROUND_SLIDE_DRAG
                        };
                        let factor = (-drag_rate * dt).exp();
                        linvel_lh.x *= factor;
                        linvel_lh.z *= factor;
                        angvel_lh *= factor;

                        let horiz_speed = (linvel_lh.x * linvel_lh.x + linvel_lh.z * linvel_lh.z).sqrt();
                        if horiz_speed < DYNAMIC_ITEM_SLOW_STOP_SPEED && linvel_lh.y.abs() < 0.4 {
                            let new_horiz = (horiz_speed - DYNAMIC_ITEM_SLOW_STOP_DECEL * dt).max(0.0);
                            if horiz_speed > 1e-5 {
                                let scale = new_horiz / horiz_speed;
                                linvel_lh.x *= scale;
                                linvel_lh.z *= scale;
                            } else {
                                linvel_lh.x = 0.0;
                                linvel_lh.z = 0.0;
                            }
                            angvel_lh *= (-DYNAMIC_ITEM_SLOW_SPIN_DRAG * dt).exp();
                        }

                        rb.set_linvel(lh_to_rh_polar(&linvel_lh), false);
                        rb.set_angvel(lh_to_rh_axial(&angvel_lh), false);
                    }
                }

                let want_ccd = should_enable_dynamic_item_ccd(&linvel_lh, entry._radius_hint);
                if rb.is_ccd_enabled() != want_ccd {
                    rb.enable_ccd(want_ccd);
                }
                let speed = linvel_lh.magnitude();
                let tangential_spin_speed = angvel_lh.magnitude() * entry._radius_hint.max(0.08);
                if speed < DYNAMIC_ITEM_SLEEP_LINEAR_SPEED
                    && tangential_spin_speed < DYNAMIC_ITEM_SLEEP_TANGENTIAL_SPEED
                {
                    entry._low_speed_timer_sec += dt;
                } else {
                    entry._low_speed_timer_sec = 0.0;
                }
            }
        }

        if !has_active_ragdoll {
            return;
        }

        // Post-step ragdoll clamping, floor safety, and auto-freeze (always ticks even if all bones fell asleep)
        let mut to_freeze: Vec<u64> = Vec::new();
        for (&ragdoll_id, ragdoll) in self._ragdolls.iter_mut() {
            if ragdoll._is_frozen {
                continue;
            }
            ragdoll._elapsed_sec += dt;
            let mut max_lin = 0.0_f32;
            let mut max_ang = 0.0_f32;
            let mut min_lin_y = 0.0_f32;
            let mut min_ground_clearance = f32::MAX;
            let mut max_floor_lift = 0.0_f32;
            let mut all_bones_sleeping = !ragdoll._bones.is_empty();

            for bone in &ragdoll._bones {
                let Some(rb) = self._rigid_body_set.get_mut(bone._body_handle) else {
                    continue;
                };
                if !rb.is_sleeping() {
                    all_bones_sleeping = false;
                }
                let pos_lh = rh_to_lh_polar(rb.translation());
                let mut lin_lh = rh_to_lh_polar(rb.linvel());
                let mut ang_lh = rh_to_lh_axial(rb.angvel());
                if !is_finite_vec3(&pos_lh) || !is_finite_vec3(&lin_lh) || !is_finite_vec3(&ang_lh) {
                    lin_lh = Vector3::zeros();
                    ang_lh = Vector3::zeros();
                    rb.set_linvel(Vec3::ZERO, false);
                    rb.set_angvel(Vec3::ZERO, false);
                } else {
                    let cl = clamp_vec3_magnitude(lin_lh, MAX_RAGDOLL_LINEAR_SPEED);
                    let ca = clamp_vec3_magnitude(ang_lh, MAX_RAGDOLL_ANGULAR_SPEED);
                    if cl != lin_lh {
                        lin_lh = cl;
                        rb.set_linvel(lh_to_rh_polar(&lin_lh), false);
                    }
                    if ca != ang_lh {
                        ang_lh = ca;
                        rb.set_angvel(lh_to_rh_axial(&ang_lh), false);
                    }
                }

                if let Some(hm) = height_map
                    && hm.is_initialized()
                    && is_finite_vec3(&pos_lh)
                {
                    let ground_y = hm.get_height_bilinear(&pos_lh, 0);
                    min_ground_clearance = min_ground_clearance.min(pos_lh.y - ground_y);
                    let eff_radius = bone._scaled_radius.max(0.05);
                    let emergency_y = ground_y + eff_radius * RAGDOLL_FLOOR_CLAMP_RADIUS_RATIO;
                    if pos_lh.y < emergency_y {
                        let lift_needed = (ground_y + eff_radius) - pos_lh.y;
                        max_floor_lift = max_floor_lift.max(lift_needed);
                        if lin_lh.y < 0.0 {
                            lin_lh.y = if lin_lh.y < RAGDOLL_HIGH_FALL_BOUNCE_THRESHOLD {
                                -lin_lh.y * RAGDOLL_HIGH_FALL_CLAMP_BOUNCE
                            } else {
                                0.0
                            };
                            rb.set_linvel(lh_to_rh_polar(&lin_lh), false);
                        }
                    }
                }

                max_lin = max_lin.max(lin_lh.magnitude());
                max_ang = max_ang.max(ang_lh.magnitude());
                min_lin_y = min_lin_y.min(lin_lh.y);
            }

            // Lift the entire articulated ragdoll uniformly on emergency floor rescue so joints never tear.
            if max_floor_lift > 0.0 {
                let lift_rh = Vec3::new(0.0, max_floor_lift, 0.0);
                for bone in &ragdoll._bones {
                    if let Some(rb) = self._rigid_body_set.get_mut(bone._body_handle) {
                        rb.set_translation(rb.translation() + lift_rh, false);
                    }
                }
            }

            if max_lin < 0.25 && max_ang < 0.4 {
                ragdoll._low_speed_timer_sec += dt;
            } else {
                ragdoll._low_speed_timer_sec = 0.0;
            }
            let is_airborne_cliff_fall = min_lin_y < RAGDOLL_FALLING_EXTENSION_MIN_VY
                && min_ground_clearance.is_finite()
                && min_ground_clearance > 0.5;
            let max_active_sec = if is_airborne_cliff_fall {
                RAGDOLL_EXTENDED_MAX_ACTIVE_TIME_SEC
            } else {
                RAGDOLL_MAX_ACTIVE_TIME_SEC
            };
            if all_bones_sleeping
                || ragdoll._low_speed_timer_sec >= RAGDOLL_SETTLE_TIME_SEC
                || ragdoll._elapsed_sec >= max_active_sec
            {
                to_freeze.push(ragdoll_id);
            }
        }
        for id in to_freeze {
            self.freeze_ragdoll_by_id(id);
        }
    }

    pub fn draw_debug_wireframes(
        &self,
        debug_line_manager: &mut DebugLineManager,
        camera_pos_lh: &Vector3<f32>,
        max_dist: f32,
    ) {
        if !self._debug_draw_enabled {
            return;
        }
        draw_physics_world_wireframes(
            &self._collider_set,
            &self._rigid_body_set,
            debug_line_manager,
            camera_pos_lh,
            max_dist,
        );
    }

    /// Helper for internal tests / dynamic spawning.
    #[allow(dead_code)]
    pub(crate) fn spawn_test_ball(
        &mut self,
        pos_lh: &Vector3<f32>,
        radius: f32,
        vel_lh: &Vector3<f32>,
    ) -> RigidBodyHandle {
        let rb = RigidBodyBuilder::dynamic()
            .translation(lh_to_rh_polar(pos_lh))
            .linvel(lh_to_rh_polar(vel_lh))
            .angvel(lh_to_rh_axial(&Vector3::zeros()))
            .ccd_enabled(true)
            .build();
        let rb_handle = self._rigid_body_set.insert(rb);
        let col = ColliderBuilder::ball(radius).restitution(0.1).friction(0.9).build();
        let _col_handle = self._collider_set.insert_with_parent(col, rb_handle, &mut self._rigid_body_set);
        self._broad_phase_dirty = true;
        rb_handle
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::scene::collision::{COLLISION_LAYER_DEFAULT, CollisionCreateInfo, CollisionType};
    use uuid::Uuid;

    #[test]
    fn test_height_map_sloped_alignment_and_ball_rest() {
        // Asymmetric sloped heightmap: X in [-10, 30], Z in [-20, 40], Y in [-5, 35]
        let mut hm = HeightMapData::default();
        let bbox = BoundingBox::create_bounding_box(&Vector3::new(-10.0, -5.0, -20.0), &Vector3::new(30.0, 35.0, 40.0));
        let width = 32_i32;
        let height = 32_i32;
        let span_y = bbox._extents.y * 2.0; // 40.0
        let mut raw = vec![0.0_f32; (width * height) as usize];
        for row in 0..height {
            for col in 0..width {
                let u = col as f32 / (width - 1) as f32; // X from -10 to 30
                let v = row as f32 / (height - 1) as f32; // Z from +40 down to -20
                let world_x = bbox._min.x + u * 40.0;
                let world_z = bbox._max.z - v * 60.0;
                // Distinct slopes in X and Z so any X/Z flip or transpose fails immediately
                let desired_y = 2.0 + 0.15 * world_x + 0.08 * world_z;
                raw[(row * width + col) as usize] = (desired_y - bbox._min.y) / span_y;
            }
        }
        hm.initialize_height_map_data(&bbox, width, height, &Vec::new(), &raw, -10.0);

        let mut world = PhysicsWorld::create_physics_world();
        world.sync_height_map(&hm);
        assert!(world.has_height_field());

        // Check raycasts at asymmetric points across all quadrants
        let test_pts = [
            Vector3::new(-4.0, 0.0, 32.0),
            Vector3::new(22.0, 0.0, -12.0),
            Vector3::new(15.0, 0.0, 25.0),
            Vector3::new(2.0, 0.0, 10.0),
        ];
        for pt in test_pts {
            let expected_y = hm.get_height_bilinear(&pt, 0);
            let hit = world
                .cast_ray(
                    &Vector3::new(pt.x, 50.0, pt.z),
                    &Vector3::new(0.0, -1.0, 0.0),
                    100.0,
                    COLLISION_LAYER_DEFAULT,
                )
                .expect("raycast should hit heightfield");
            assert!(
                (hit._world_point.y - expected_y).abs() < 0.05,
                "height mismatch at ({}, {}): rapier={} vs hm={}",
                pt.x,
                pt.z,
                hit._world_point.y,
                expected_y
            );
        }

        // Drop a ball and verify it rests cleanly on the sloped surface without tunneling
        let drop_xz = Vector3::new(18.0, 0.0, 28.0);
        let radius = 0.5_f32;
        let expected_ground = hm.get_height_bilinear(&drop_xz, 0);
        let rb = world.spawn_test_ball(
            &Vector3::new(drop_xz.x, expected_ground + 3.0, drop_xz.z),
            radius,
            &Vector3::zeros(),
        );
        for _ in 0..90 {
            world.step(1.0 / 60.0, Some(&hm), None);
        }
        let pos_lh = rh_to_lh_polar(world._rigid_body_set.get(rb).unwrap().translation());
        let ground_under_ball = hm.get_height_bilinear(&pos_lh, 0);
        assert!(
            ((pos_lh.y - radius) - ground_under_ball).abs() < 0.08,
            "ball bottom {} drifted from sloped ground {} at ({}, {})",
            pos_lh.y - radius,
            ground_under_ball,
            pos_lh.x,
            pos_lh.z
        );
    }

    #[test]
    fn test_static_object_raycast_and_spherecast() {
        let mut world = PhysicsWorld::create_physics_world();
        let id = Uuid::new_v4();
        let box_col = CollisionData::create_collision(&CollisionCreateInfo {
            _collision_type: CollisionType::BOX,
            _location: Vector3::new(0.0, 1.0, 8.0),
            _extents: Vector3::new(1.0, 1.0, 1.0),
            ..Default::default()
        });
        world.register_static_object(id, &box_col);

        let hit = world
            .cast_ray(
                &Vector3::new(0.0, 1.0, 0.0),
                &Vector3::new(0.0, 0.0, 1.0),
                20.0,
                COLLISION_LAYER_DEFAULT,
            )
            .expect("ray should hit box");
        assert_eq!(hit._scene_object_id, Some(id));
        assert!((hit._toi - 7.0).abs() < 0.02);
        assert!((hit._world_normal - Vector3::new(0.0, 0.0, -1.0)).norm() < 0.02);

        let s_hit = world
            .cast_sphere(
                &Vector3::new(0.0, 1.0, 0.0),
                &Vector3::new(0.0, 1.0, 10.0),
                0.5,
                COLLISION_LAYER_DEFAULT,
            )
            .expect("spherecast should hit box");
        assert_eq!(s_hit._scene_object_id, Some(id));
        assert!((s_hit._world_point.z - 7.0).abs() < 0.02);
    }

    #[test]
    fn test_compound_tree_trunk_vs_canopy_layer_filtering() {
        use crate::scene::collision::{
            COLLISION_LAYER_PHYSICAL_ALL, COLLISION_LAYER_PROJECTILE, COLLISION_LAYER_RAGDOLL,
        };
        use crate::scene::model::ModelDataInfo;

        // Legacy JSON without _collisions or _rotation still parses cleanly
        let legacy_json = r#"{
            "_mesh": "environments/birch_tree_00",
            "_collision": {"_collision_type": "CYLINDER", "_location": [0.0, 3.0, 0.0], "_extents": [0.6, 3.0, 0.6]}
        }"#;
        let legacy_model: ModelDataInfo = serde_json::from_str(legacy_json).expect("legacy model json");
        assert!(legacy_model._collisions.is_empty());
        assert_eq!(legacy_model._collision._rotation, Vector3::zeros());

        // Compound tree: trunk blocks DEFAULT | PROJECTILE | RAGDOLL; canopy blocks PROJECTILE | RAGDOLL only
        let compound_json = r#"{
            "_mesh": "environments/birch_tree_00",
            "_collision": {"_collision_type": "CYLINDER", "_location": [0.0, 2.0, 10.0], "_extents": [0.5, 2.0, 0.5]},
            "_collisions": [
                {
                    "_collision_type": "CAPSULE",
                    "_location": [0.0, 2.0, 10.0],
                    "_rotation": [0.0, 0.0, 0.0],
                    "_extents": [0.5, 2.0, 0.5],
                    "_collision_layer": 13,
                    "_collision_mask": 4294967295
                },
                {
                    "_collision_type": "SPHERE",
                    "_location": [0.0, 5.0, 10.0],
                    "_rotation": [0.0, 0.0, 0.0],
                    "_extents": [2.5, 2.0, 2.5],
                    "_collision_layer": 12,
                    "_collision_mask": 12
                },
                {
                    "_collision_type": "CAPSULE",
                    "_location": [2.0, 3.8, 10.0],
                    "_rotation": [0.0, 0.0, 0.8],
                    "_extents": [0.35, 1.5, 0.35],
                    "_collision_layer": 12,
                    "_collision_mask": 12
                }
            ]
        }"#;
        let compound_model: ModelDataInfo = serde_json::from_str(compound_json).expect("compound model json");
        assert_eq!(compound_model._collisions.len(), 3);

        let cols: Vec<CollisionData> = compound_model._collisions.iter().map(CollisionData::create_collision).collect();
        let mut world = PhysicsWorld::create_physics_world();
        let tree_id = Uuid::new_v4();
        world.register_static_object_collisions(tree_id, &cols);
        assert_eq!(world.static_collider_count(), 3);

        // Character (DEFAULT) ray hits trunk at y=1.5, but passes straight through canopy at y=5.0
        assert!(
            world
                .cast_ray(
                    &Vector3::new(0.0, 1.5, 0.0),
                    &Vector3::new(0.0, 0.0, 1.0),
                    20.0,
                    COLLISION_LAYER_DEFAULT
                )
                .is_some()
        );
        assert!(
            world
                .cast_ray(
                    &Vector3::new(0.0, 5.0, 0.0),
                    &Vector3::new(0.0, 0.0, 1.0),
                    20.0,
                    COLLISION_LAYER_DEFAULT
                )
                .is_none()
        );
        // Projectile & Ragdoll hit both canopy and angled branch
        assert!(
            world
                .cast_sphere(
                    &Vector3::new(0.0, 5.0, 0.0),
                    &Vector3::new(0.0, 5.0, 15.0),
                    0.2,
                    COLLISION_LAYER_PROJECTILE
                )
                .is_some()
        );
        assert!(
            world
                .cast_sphere(
                    &Vector3::new(2.0, 3.8, 0.0),
                    &Vector3::new(2.0, 3.8, 15.0),
                    0.2,
                    COLLISION_LAYER_RAGDOLL
                )
                .is_some()
        );
        assert_eq!(
            COLLISION_LAYER_PHYSICAL_ALL,
            COLLISION_LAYER_DEFAULT | COLLISION_LAYER_PROJECTILE | COLLISION_LAYER_RAGDOLL
        );
    }

    #[test]
    fn test_dynamic_items_do_not_collide_with_each_other_but_hit_static_floor() {
        use crate::scene::collision::CollisionType;

        let mut world = PhysicsWorld::create_physics_world();
        let floor_id = Uuid::new_v4();
        let floor = CollisionData::create_collision(&CollisionCreateInfo {
            _collision_type: CollisionType::BOX,
            _location: Vector3::new(0.0, -0.5, 0.0),
            _extents: Vector3::new(10.0, 0.5, 10.0),
            ..Default::default()
        });
        world.register_static_object(floor_id, &floor);

        let desc_a = DynamicItemDesc {
            _position: Vector3::new(0.0, 1.0, 0.0),
            _rotation_euler: Vector3::zeros(),
            _linear_velocity: Vector3::new(0.0, 0.0, 0.0),
            _angular_velocity: Vector3::zeros(),
            _shape: DynamicItemShape::Sphere { _radius: 0.25 },
            _restitution: 0.35,
            _friction: 0.7,
            _mass: 1.0,
        };
        let desc_b = DynamicItemDesc {
            _position: Vector3::new(0.0, 1.0, 0.0),
            _linear_velocity: Vector3::new(0.0, 0.0, 0.0),
            ..desc_a.clone()
        };
        world.spawn_dynamic_item(101, &desc_a);
        world.spawn_dynamic_item(102, &desc_b);

        for _ in 0..30 {
            world.step(1.0 / 60.0, None, None);
        }

        let state_a = world.get_dynamic_item_state(101).expect("item A alive");
        let state_b = world.get_dynamic_item_state(102).expect("item B alive");
        // No lateral repulsion between overlapping dropped items
        assert!(
            state_a._position.x.abs() < 1e-3 && state_a._position.z.abs() < 1e-3,
            "item A unexpectedly deflected by item B: {:?}",
            state_a._position
        );
        assert!(
            state_b._position.x.abs() < 1e-3 && state_b._position.z.abs() < 1e-3,
            "item B unexpectedly deflected by item A: {:?}",
            state_b._position
        );
        // Both still collide with the static floor at y = 0.0
        assert!(
            state_a._position.y >= 0.15 && state_a._position.y <= 0.65,
            "item A did not rest on floor: {:?}",
            state_a._position
        );
        assert!(
            state_b._position.y >= 0.15 && state_b._position.y <= 0.65,
            "item B did not rest on floor: {:?}",
            state_b._position
        );
    }

    #[test]
    fn test_dynamic_item_thin_wall_ccd_compound_contact_and_slope_roll() {
        use crate::scene::collision::CollisionType;

        let mut world = PhysicsWorld::create_physics_world();
        let wall_id = Uuid::new_v4();
        let thin_wall = CollisionData::create_collision(&CollisionCreateInfo {
            _collision_type: CollisionType::BOX,
            _location: Vector3::new(0.0, 2.0, 5.0),
            _extents: Vector3::new(5.0, 4.0, 0.08),
            ..Default::default()
        });
        world.register_static_object(wall_id, &thin_wall);

        let item_id = 42_u128;
        world.spawn_dynamic_item(
            item_id,
            &DynamicItemDesc {
                _position: Vector3::new(0.0, 2.0, 2.0),
                _rotation_euler: Vector3::zeros(),
                _linear_velocity: Vector3::new(0.0, 0.0, 32.0),
                _angular_velocity: Vector3::zeros(),
                _shape: DynamicItemShape::Sphere { _radius: 0.2 },
                _restitution: 0.5,
                _friction: 0.5,
                _mass: 1.0,
            },
        );
        let mut saw_wall_hit = false;
        for _ in 0..20 {
            world.step(1.0 / 60.0, None, None);
            if let Some(st) = world.get_dynamic_item_state(item_id) {
                if st._hit_static_object_ids.contains(&wall_id) {
                    saw_wall_hit = true;
                }
                assert!(
                    st._position.z < 5.0,
                    "CCD dynamic item tunneled past thin wall: z={}",
                    st._position.z
                );
            }
        }
        assert!(
            saw_wall_hit,
            "dynamic item should record exact SceneObjectID of hit thin wall"
        );

        // Sloped terrain roll
        let mut hm = HeightMapData::default();
        let bbox = BoundingBox::create_bounding_box(&Vector3::new(-20.0, -5.0, -20.0), &Vector3::new(20.0, 25.0, 20.0));
        let w = 16_i32;
        let h = 16_i32;
        let mut raw = vec![0.0_f32; (w * h) as usize];
        for row in 0..h {
            for col in 0..w {
                let x = bbox._min.x + (col as f32 / (w - 1) as f32) * 40.0;
                let y = 10.0 - 0.35 * x; // slopes downhill toward +X
                raw[(row * w + col) as usize] = (y - bbox._min.y) / 30.0;
            }
        }
        hm.initialize_height_map_data(&bbox, w, h, &Vec::new(), &raw, -10.0);
        world.sync_height_map(&hm);
        let roll_id = 99_u128;
        world.spawn_dynamic_item(
            roll_id,
            &DynamicItemDesc {
                _position: Vector3::new(0.0, 11.0, 0.0),
                _rotation_euler: Vector3::zeros(),
                _linear_velocity: Vector3::zeros(),
                _angular_velocity: Vector3::zeros(),
                _shape: DynamicItemShape::Sphere { _radius: 0.3 },
                _restitution: 0.1,
                _friction: 0.4,
                _mass: 1.0,
            },
        );
        for _ in 0..90 {
            world.step(1.0 / 60.0, Some(&hm), None);
        }
        let rolled = world.get_dynamic_item_state(roll_id).expect("rolling item state");
        assert!(
            rolled._position.x > 1.5,
            "sphere should roll downhill toward +X, got x={}",
            rolled._position.x
        );
    }

    #[test]
    fn test_death_ragdoll_impulse_floor_safety_and_auto_freeze() {
        use crate::physics::ragdoll::build_ragdoll_hitbox_profile;
        use crate::scene::animation::{SkeletonData, SkeletonDataCreateInfo, SkeletonHierarchyTree};

        let names = vec![
            "mixamorig:Hips".to_string(),
            "mixamorig:Spine2".to_string(),
            "mixamorig:Head".to_string(),
            "mixamorig:LeftUpLeg".to_string(),
            "mixamorig:LeftLeg".to_string(),
            "mixamorig:RightUpLeg".to_string(),
            "mixamorig:RightLeg".to_string(),
        ];
        let positions = [
            Vector3::new(0.0, 1.0, 0.0),
            Vector3::new(0.0, 1.4, 0.0),
            Vector3::new(0.0, 1.75, 0.0),
            Vector3::new(-0.18, 0.95, 0.0),
            Vector3::new(-0.18, 0.45, 0.0),
            Vector3::new(0.18, 0.95, 0.0),
            Vector3::new(0.18, 0.45, 0.0),
        ];
        let inv_binds: Vec<nalgebra::Matrix4<f32>> =
            positions.iter().map(|p| nalgebra::Matrix4::new_translation(&(-p))).collect();
        let rest_models: Vec<nalgebra::Matrix4<f32>> =
            positions.iter().map(nalgebra::Matrix4::new_translation).collect();

        let make_leaf = |k: &str| (k.to_string(), SkeletonHierarchyTree::default());
        let l_upleg = SkeletonHierarchyTree {
            _children: HashMap::from([make_leaf("mixamorig:LeftLeg")]),
        };
        let r_upleg = SkeletonHierarchyTree {
            _children: HashMap::from([make_leaf("mixamorig:RightLeg")]),
        };
        let spine2 = SkeletonHierarchyTree {
            _children: HashMap::from([make_leaf("mixamorig:Head")]),
        };
        let hips = SkeletonHierarchyTree {
            _children: HashMap::from([
                ("mixamorig:Spine2".to_string(), spine2),
                ("mixamorig:LeftUpLeg".to_string(), l_upleg),
                ("mixamorig:RightUpLeg".to_string(), r_upleg),
            ]),
        };
        let skel = SkeletonData::create_skeleton_data(
            0,
            &SkeletonDataCreateInfo {
                _name: "mock".to_string(),
                _transform: nalgebra::Matrix4::identity(),
                _hierarchy: SkeletonHierarchyTree {
                    _children: HashMap::from([("mixamorig:Hips".to_string(), hips)]),
                },
                _bone_names: names,
                _inv_bind_matrices: inv_binds,
            },
        );
        let profile = build_ragdoll_hitbox_profile(&skel, "characters/aru");
        assert!(profile._enabled);

        let mut hm = HeightMapData::default();
        let bbox = BoundingBox::create_bounding_box(&Vector3::new(-40.0, -2.0, -40.0), &Vector3::new(40.0, 10.0, 40.0));
        let raw = vec![(0.0 - (-2.0)) / 12.0; 32 * 32]; // flat ground at Y = 0
        hm.initialize_height_map_data(&bbox, 32, 32, &Vec::new(), &raw, -5.0);

        let mut world = PhysicsWorld::create_physics_world();
        world.sync_height_map(&hm);
        let world_tf = nalgebra::Matrix4::new_translation(&Vector3::new(0.0, 0.2, 0.0));
        let rid = world
            .spawn_ragdoll(
                &world_tf,
                &skel,
                &rest_models,
                &profile,
                Some("mixamorig:Head"),
                &Vector3::new(0.0, 4.0, 20.0),
                false,
            )
            .expect("ragdoll should spawn");
        assert_eq!(world.active_ragdoll_count(), 1);

        // Step 180 ticks (3.0s > RAGDOLL_MAX_ACTIVE_TIME_SEC = 2.5s) and verify zero joint separation
        for tick in 0..180 {
            world.step(1.0 / 60.0, Some(&hm), None);
            if let Some(ragdoll) = world._ragdolls.get(&rid)
                && !ragdoll._is_frozen
            {
                for &jh in &ragdoll._joints {
                    if let Some(joint) = world._impulse_joint_set.get(jh) {
                        let p1 = world._rigid_body_set[joint.body1()].position();
                        let p2 = world._rigid_body_set[joint.body2()].position();
                        let a1 = p1.transform_point(joint.data.local_anchor1());
                        let a2 = p2.transform_point(joint.data.local_anchor2());
                        let sep = (a1 - a2).length();
                        assert!(sep < 0.15, "ragdoll joint separated on tick {tick}: sep={sep:.4}m");
                    }
                }
            }
        }
        assert!(world.is_ragdoll_frozen(rid), "ragdoll should auto-freeze by 3.0s");
        assert_eq!(
            world.active_ragdoll_count(),
            0,
            "frozen ragdoll must release active Rapier bodies"
        );

        let snap = world.sample_ragdoll_pose(rid).expect("frozen snapshot remains readable");
        assert!(snap._is_frozen);
        assert!(
            snap._root_world_pos.z > 0.5,
            "ragdoll should have flown forward under +Z impulse"
        );
        assert!(
            snap._root_world_pos.y >= 0.0,
            "ragdoll root must stay above ground plane"
        );
    }

    #[test]
    fn test_height_map_512_average_downsample_matches_lod0_slope() {
        let mut hm = HeightMapData::default();
        let bbox = BoundingBox::create_bounding_box(&Vector3::new(-50.0, -5.0, -50.0), &Vector3::new(50.0, 45.0, 50.0));
        let width = 512_i32;
        let height = 512_i32;
        let span_y = bbox._extents.y * 2.0; // 50.0
        let mut raw = vec![0.0_f32; (width * height) as usize];
        for row in 0..height {
            for col in 0..width {
                let u = col as f32 / (width - 1) as f32;
                let v = row as f32 / (height - 1) as f32;
                let world_x = bbox._min.x + u * 100.0;
                let world_z = bbox._max.z - v * 100.0;
                let desired_y = 5.0 + 0.18 * world_x - 0.12 * world_z;
                raw[(row * width + col) as usize] = (desired_y - bbox._min.y) / span_y;
            }
        }
        hm.initialize_height_map_data(&bbox, width, height, &Vec::new(), &raw, -10.0);

        let mut world = PhysicsWorld::create_physics_world();
        world.sync_height_map(&hm);

        for (x, z) in [(-20.0, -15.0), (0.0, 0.0), (17.5, 22.3), (-33.0, 40.0), (31.0, -28.0)] {
            let expected_y = hm.get_height_bilinear(&Vector3::new(x, 0.0, z), 0);
            let hit = world
                .cast_ray(
                    &Vector3::new(x, 60.0, z),
                    &Vector3::new(0.0, -1.0, 0.0),
                    100.0,
                    COLLISION_LAYER_ALL,
                )
                .expect("ray should hit 512x512 resampled heightfield");
            let diff = (hit._world_point.y - expected_y).abs();
            assert!(
                diff < 0.05,
                "heightfield mismatch at ({x},{z}): hit_y={:.4} expected_y={expected_y:.4} diff={diff:.4}",
                hit._world_point.y
            );
        }
    }

    #[test]
    fn test_coconut_sphere_stops_rolling_quickly_on_flat_and_gentle_slope() {
        let mut hm = HeightMapData::default();
        let bbox = BoundingBox::create_bounding_box(&Vector3::new(-40.0, -5.0, -40.0), &Vector3::new(40.0, 20.0, 40.0));
        let width = 32_i32;
        let height = 32_i32;
        let span_y = bbox._extents.y * 2.0;
        let mut raw = vec![0.0_f32; (width * height) as usize];
        for row in 0..height {
            for col in 0..width {
                let u = col as f32 / (width - 1) as f32;
                let world_x = bbox._min.x + u * 80.0;
                // Gentle 3% slope downward along +X
                let desired_y = 2.0 - 0.03 * world_x;
                raw[(row * width + col) as usize] = (desired_y - bbox._min.y) / span_y;
            }
        }
        hm.initialize_height_map_data(&bbox, width, height, &Vec::new(), &raw, -10.0);

        let mut world = PhysicsWorld::create_physics_world();
        world.sync_height_map(&hm);

        let item_id = 42_u128;
        let start_ground = hm.get_height_bilinear(&Vector3::new(-10.0, 0.0, 0.0), 0);
        let desc = DynamicItemDesc {
            _position: Vector3::new(-10.0, start_ground + 1.2, 0.0),
            _rotation_euler: Vector3::zeros(),
            _linear_velocity: Vector3::new(9.0, 2.5, 0.0),
            _angular_velocity: Vector3::new(0.0, 0.0, -18.0),
            _shape: DynamicItemShape::Sphere { _radius: 0.15 },
            _restitution: 0.35,
            _friction: 0.72,
            _mass: 1.0,
        };
        world.spawn_dynamic_item(item_id, &desc);

        let mut settled_at_sec = None;
        for tick in 1..=300 {
            world.step(1.0 / 60.0, Some(&hm), None);
            let state = world.get_dynamic_item_state(item_id).expect("coconut state exists");
            let ground_y = hm.get_height_bilinear(&state._position, 0);
            assert!(
                state._position.y >= ground_y + 0.05,
                "coconut fell below ground at tick {tick}: y={:.3} ground={ground_y:.3}",
                state._position.y
            );
            if state._is_sleeping {
                settled_at_sec = Some(tick as f32 / 60.0);
                break;
            }
        }
        assert!(
            settled_at_sec.is_some_and(|t| t <= 5.0),
            "thrown coconut must settle within 5.0s on gentle 3% slope, got {settled_at_sec:?}"
        );
    }

    #[test]
    fn test_set_dynamic_item_velocity_deflects_thrown_item() {
        let mut world = PhysicsWorld::create_physics_world();
        let item_id = 77_u128;
        let desc = DynamicItemDesc {
            _position: Vector3::new(0.0, 5.0, 0.0),
            _rotation_euler: Vector3::zeros(),
            _linear_velocity: Vector3::new(0.0, 0.0, 12.0),
            _angular_velocity: Vector3::zeros(),
            _shape: DynamicItemShape::Sphere { _radius: 0.15 },
            _restitution: 0.35,
            _friction: 0.72,
            _mass: 1.0,
        };
        world.spawn_dynamic_item(item_id, &desc);
        world.step(1.0 / 60.0, None, None);

        let deflected_vel = Vector3::new(-2.0, 2.0, -4.0);
        let deflected_ang = Vector3::new(1.0, -2.0, 0.5);
        world.set_dynamic_item_velocity(item_id, &deflected_vel, Some(&deflected_ang));
        world.step(1.0 / 60.0, None, None);

        let state = world.get_dynamic_item_state(item_id).expect("state after deflection");
        assert!(
            state._linear_velocity.z < 0.0,
            "deflected item must stay moving backward along -Z, got {:?}",
            state._linear_velocity
        );
    }

    fn build_mock_humanoid_for_ragdoll_test() -> (SkeletonData, Vec<nalgebra::Matrix4<f32>>, RagdollHitboxProfile) {
        use crate::physics::ragdoll::build_ragdoll_hitbox_profile;
        use crate::scene::animation::{SkeletonDataCreateInfo, SkeletonHierarchyTree};

        let names = vec![
            "mixamorig:Hips".to_string(),
            "mixamorig:Spine2".to_string(),
            "mixamorig:Head".to_string(),
            "mixamorig:LeftUpLeg".to_string(),
            "mixamorig:LeftLeg".to_string(),
            "mixamorig:RightUpLeg".to_string(),
            "mixamorig:RightLeg".to_string(),
        ];
        let positions = [
            Vector3::new(0.0, 1.0, 0.0),
            Vector3::new(0.0, 1.4, 0.0),
            Vector3::new(0.0, 1.75, 0.0),
            Vector3::new(-0.18, 0.95, 0.0),
            Vector3::new(-0.18, 0.45, 0.0),
            Vector3::new(0.18, 0.95, 0.0),
            Vector3::new(0.18, 0.45, 0.0),
        ];
        let inv_binds: Vec<nalgebra::Matrix4<f32>> =
            positions.iter().map(|p| nalgebra::Matrix4::new_translation(&(-p))).collect();
        let rest_models: Vec<nalgebra::Matrix4<f32>> =
            positions.iter().map(nalgebra::Matrix4::new_translation).collect();
        let make_leaf = |k: &str| (k.to_string(), SkeletonHierarchyTree::default());
        let l_upleg = SkeletonHierarchyTree {
            _children: HashMap::from([make_leaf("mixamorig:LeftLeg")]),
        };
        let r_upleg = SkeletonHierarchyTree {
            _children: HashMap::from([make_leaf("mixamorig:RightLeg")]),
        };
        let spine2 = SkeletonHierarchyTree {
            _children: HashMap::from([make_leaf("mixamorig:Head")]),
        };
        let hips = SkeletonHierarchyTree {
            _children: HashMap::from([
                ("mixamorig:Spine2".to_string(), spine2),
                ("mixamorig:LeftUpLeg".to_string(), l_upleg),
                ("mixamorig:RightUpLeg".to_string(), r_upleg),
            ]),
        };
        let skel = SkeletonData::create_skeleton_data(
            0,
            &SkeletonDataCreateInfo {
                _name: "mock".to_string(),
                _transform: nalgebra::Matrix4::identity(),
                _hierarchy: SkeletonHierarchyTree {
                    _children: HashMap::from([("mixamorig:Hips".to_string(), hips)]),
                },
                _bone_names: names,
                _inv_bind_matrices: inv_binds,
            },
        );
        let profile = build_ragdoll_hitbox_profile(&skel, "characters/aru");
        (skel, rest_models, profile)
    }

    #[test]
    fn test_ragdoll_head_vs_leg_hit_produces_opposite_com_pitch_torque() {
        let (skel, rest_models, profile) = build_mock_humanoid_for_ragdoll_test();
        let world_tf = nalgebra::Matrix4::new_translation(&Vector3::new(0.0, 3.0, 0.0));
        let empty_vels: HashMap<String, BoneInitialVelocity> = HashMap::new();

        // Head hit pushing along +Z -> head moves faster +Z than legs (backward pitch)
        let mut world_head = PhysicsWorld::create_physics_world();
        let head_params = RagdollImpulseParams {
            _hit_bone_name: Some("mixamorig:Head".to_string()),
            _hit_world_point_lh: Some(Vector3::new(0.0, 4.85, 0.0)),
            _impact_delta_v_lh: Vector3::new(0.0, 0.0, 8.0),
            ..Default::default()
        };
        let rid_head = world_head
            .spawn_ragdoll_with_kinematics(
                &world_tf,
                &skel,
                &rest_models,
                &profile,
                &empty_vels,
                &head_params,
                false,
            )
            .expect("head ragdoll");
        let head_rag = &world_head._ragdolls[&rid_head];
        let head_vel_z_on_head_hit = head_rag
            ._bones
            .iter()
            .find(|b| b._spec._bone_name == "mixamorig:Head")
            .map(|b| rh_to_lh_polar(world_head._rigid_body_set[b._body_handle].linvel()).z)
            .expect("head bone");
        let leg_vel_z_on_head_hit = head_rag
            ._bones
            .iter()
            .find(|b| b._spec._bone_name == "mixamorig:LeftLeg")
            .map(|b| rh_to_lh_polar(world_head._rigid_body_set[b._body_handle].linvel()).z)
            .expect("leg bone");
        assert!(
            head_vel_z_on_head_hit > leg_vel_z_on_head_hit + 2.0,
            "head hit must accelerate head more than legs along +Z: head={head_vel_z_on_head_hit:.2}, leg={leg_vel_z_on_head_hit:.2}"
        );

        // Leg hit pushing along +Z -> legs move faster +Z than head (forward face-plant pitch)
        let mut world_leg = PhysicsWorld::create_physics_world();
        let leg_params = RagdollImpulseParams {
            _hit_bone_name: Some("mixamorig:LeftLeg".to_string()),
            _hit_world_point_lh: Some(Vector3::new(-0.18, 3.35, 0.0)),
            _impact_delta_v_lh: Vector3::new(0.0, 0.0, 8.0),
            ..Default::default()
        };
        let rid_leg = world_leg
            .spawn_ragdoll_with_kinematics(
                &world_tf,
                &skel,
                &rest_models,
                &profile,
                &empty_vels,
                &leg_params,
                false,
            )
            .expect("leg ragdoll");
        let leg_rag = &world_leg._ragdolls[&rid_leg];
        let head_vel_z_on_leg_hit = leg_rag
            ._bones
            .iter()
            .find(|b| b._spec._bone_name == "mixamorig:Head")
            .map(|b| rh_to_lh_polar(world_leg._rigid_body_set[b._body_handle].linvel()).z)
            .expect("head bone");
        let leg_vel_z_on_leg_hit = leg_rag
            ._bones
            .iter()
            .find(|b| b._spec._bone_name == "mixamorig:LeftLeg")
            .map(|b| rh_to_lh_polar(world_leg._rigid_body_set[b._body_handle].linvel()).z)
            .expect("leg bone");
        assert!(
            leg_vel_z_on_leg_hit > head_vel_z_on_leg_hit + 2.0,
            "leg hit must accelerate legs more than head along +Z: leg={leg_vel_z_on_leg_hit:.2}, head={head_vel_z_on_leg_hit:.2}"
        );

        // Verify joint integrity stays intact under CoM torque + whiplash
        for tick in 0..60 {
            world_head.step(1.0 / 60.0, None, None);
            if let Some(r) = world_head._ragdolls.get(&rid_head)
                && !r._is_frozen
            {
                for &jh in &r._joints {
                    if let Some(joint) = world_head._impulse_joint_set.get(jh) {
                        let p1 = world_head._rigid_body_set[joint.body1()].position();
                        let p2 = world_head._rigid_body_set[joint.body2()].position();
                        let sep = (p1.transform_point(joint.data.local_anchor1())
                            - p2.transform_point(joint.data.local_anchor2()))
                        .length();
                        assert!(sep < 0.15, "headshot joint tear at tick {tick}: sep={sep:.4}m");
                    }
                }
            }
        }
    }

    #[test]
    fn test_ragdoll_inherits_running_bone_velocity_plus_lateral_impact() {
        let (skel, rest_models, profile) = build_mock_humanoid_for_ragdoll_test();
        let mut world = PhysicsWorld::create_physics_world();
        let world_tf = nalgebra::Matrix4::new_translation(&Vector3::new(0.0, 2.5, 0.0));

        let mut per_bone_vels: HashMap<String, BoneInitialVelocity> = HashMap::new();
        for cap in &profile._capsules {
            per_bone_vels.insert(
                cap._bone_name.clone(),
                BoneInitialVelocity {
                    _linvel_lh: Vector3::new(0.0, 0.0, 6.0),
                    _angvel_lh: Vector3::zeros(),
                },
            );
        }
        let params = RagdollImpulseParams {
            _hit_bone_name: Some("mixamorig:Spine2".to_string()),
            _impact_delta_v_lh: Vector3::new(7.0, 1.5, 0.0),
            ..Default::default()
        };
        let rid = world
            .spawn_ragdoll_with_kinematics(&world_tf, &skel, &rest_models, &profile, &per_bone_vels, &params, false)
            .expect("running ragdoll");

        for tick in 0..45 {
            world.step(1.0 / 60.0, None, None);
            if let Some(r) = world._ragdolls.get(&rid)
                && !r._is_frozen
            {
                for &jh in &r._joints {
                    if let Some(joint) = world._impulse_joint_set.get(jh) {
                        let p1 = world._rigid_body_set[joint.body1()].position();
                        let p2 = world._rigid_body_set[joint.body2()].position();
                        let sep = (p1.transform_point(joint.data.local_anchor1())
                            - p2.transform_point(joint.data.local_anchor2()))
                        .length();
                        assert!(sep < 0.15, "run+hit joint tear at tick {tick}: sep={sep:.4}m");
                    }
                }
            }
        }
        let snap = world.sample_ragdoll_pose(rid).expect("ragdoll snapshot");
        assert!(
            snap._root_world_pos.x > 2.5 && snap._root_world_pos.z > 2.5,
            "running +Z and lateral +X impact must combine diagonally, got {:?}",
            snap._root_world_pos
        );
    }

    #[test]
    fn test_ragdoll_mass_scaling_heavy_vs_light_travel_distance() {
        let (skel, rest_models, mut light_profile) = build_mock_humanoid_for_ragdoll_test();
        let mut heavy_profile = light_profile.clone();
        light_profile.apply_total_mass_kg(70.0);
        heavy_profile.apply_total_mass_kg(1200.0);

        let world_tf = nalgebra::Matrix4::new_translation(&Vector3::new(0.0, 1.0, 0.0));
        let empty_vels: HashMap<String, BoneInitialVelocity> = HashMap::new();
        let params = RagdollImpulseParams {
            _hit_bone_name: Some("mixamorig:Spine2".to_string()),
            _impact_delta_v_lh: Vector3::new(0.0, 1.0, 6.5),
            ..Default::default()
        };

        let mut hm = HeightMapData::default();
        let bbox = BoundingBox::create_bounding_box(&Vector3::new(-40.0, -2.0, -40.0), &Vector3::new(40.0, 10.0, 40.0));
        let raw = vec![(0.0 - (-2.0)) / 12.0; 32 * 32];
        hm.initialize_height_map_data(&bbox, 32, 32, &Vec::new(), &raw, -5.0);

        let mut world_light = PhysicsWorld::create_physics_world();
        world_light.sync_height_map(&hm);
        let rid_light = world_light
            .spawn_ragdoll_with_kinematics(
                &world_tf,
                &skel,
                &rest_models,
                &light_profile,
                &empty_vels,
                &params,
                false,
            )
            .expect("light ragdoll");

        let mut world_heavy = PhysicsWorld::create_physics_world();
        world_heavy.sync_height_map(&hm);
        let rid_heavy = world_heavy
            .spawn_ragdoll_with_kinematics(
                &world_tf,
                &skel,
                &rest_models,
                &heavy_profile,
                &empty_vels,
                &params,
                false,
            )
            .expect("heavy ragdoll");

        for tick in 0..120 {
            world_light.step(1.0 / 60.0, Some(&hm), None);
            world_heavy.step(1.0 / 60.0, Some(&hm), None);
            for (label, w, rid) in [("light", &world_light, rid_light), ("heavy", &world_heavy, rid_heavy)] {
                if let Some(r) = w._ragdolls.get(&rid)
                    && !r._is_frozen
                {
                    for &jh in &r._joints {
                        if let Some(joint) = w._impulse_joint_set.get(jh) {
                            let p1 = w._rigid_body_set[joint.body1()].position();
                            let p2 = w._rigid_body_set[joint.body2()].position();
                            let sep = (p1.transform_point(joint.data.local_anchor1())
                                - p2.transform_point(joint.data.local_anchor2()))
                            .length();
                            assert!(sep < 0.15, "{label} joint tear on tick {tick}: sep={sep:.4}m");
                        }
                    }
                }
            }
        }

        let light_pos = world_light.sample_ragdoll_pose(rid_light).expect("light snap")._root_world_pos;
        let heavy_pos = world_heavy.sample_ragdoll_pose(rid_heavy).expect("heavy snap")._root_world_pos;
        let light_dist = (light_pos.x * light_pos.x + light_pos.z * light_pos.z).sqrt();
        let heavy_dist = (heavy_pos.x * heavy_pos.x + heavy_pos.z * heavy_pos.z).sqrt();
        assert!(
            heavy_dist < light_dist * 0.35,
            "1200kg ragdoll must travel <0.35x of 70kg ragdoll: light={light_dist:.2}m heavy={heavy_dist:.2}m"
        );
    }

    #[test]
    fn test_ragdoll_follower_bone_stays_locked_to_driver_during_tumble() {
        use crate::physics::ragdoll::build_ragdoll_hitbox_profile;
        use crate::scene::animation::{SkeletonDataCreateInfo, SkeletonHierarchyTree};
        use nalgebra::Matrix4;

        let names = vec![
            "root".to_string(),
            "BackFoot.L".to_string(),
            "Body".to_string(),
            "Head".to_string(),
            "Tail1".to_string(),
            "BackLeg.L".to_string(),
            "BackLowLeg.L".to_string(),
            "BackLowLeg.L_end".to_string(),
        ];
        let positions = [
            Vector3::new(0.0, 0.0, 0.0),
            Vector3::new(0.4, 0.02, -0.8),
            Vector3::new(0.0, 1.8, 0.0),
            Vector3::new(0.0, 1.5, 1.2),
            Vector3::new(0.0, 1.3, -1.0),
            Vector3::new(0.4, 1.1, -0.6),
            Vector3::new(0.4, 0.5, -0.6),
            Vector3::new(0.4, 0.03, -0.8),
        ];
        let inv_binds: Vec<Matrix4<f32>> = positions.iter().map(|p| Matrix4::new_translation(&(-p))).collect();
        let rest_models: Vec<Matrix4<f32>> = positions.iter().map(Matrix4::new_translation).collect();
        let make_leaf = |k: &str| (k.to_string(), SkeletonHierarchyTree::default());
        let back_low_leg = SkeletonHierarchyTree {
            _children: HashMap::from([make_leaf("BackLowLeg.L_end")]),
        };
        let back_leg = SkeletonHierarchyTree {
            _children: HashMap::from([("BackLowLeg.L".to_string(), back_low_leg)]),
        };
        let body = SkeletonHierarchyTree {
            _children: HashMap::from([
                make_leaf("Head"),
                make_leaf("Tail1"),
                ("BackLeg.L".to_string(), back_leg),
            ]),
        };
        let root = SkeletonHierarchyTree {
            _children: HashMap::from([make_leaf("BackFoot.L"), ("Body".to_string(), body)]),
        };
        let info = SkeletonDataCreateInfo {
            _name: "quadruped".to_string(),
            _transform: Matrix4::identity(),
            _hierarchy: SkeletonHierarchyTree {
                _children: HashMap::from([("root".to_string(), root)]),
            },
            _bone_names: names,
            _inv_bind_matrices: inv_binds,
        };
        let skel = SkeletonData::create_skeleton_data(0, &info);
        let profile = build_ragdoll_hitbox_profile(&skel, "characters/triceratops");
        let expected_dist = (positions[1] - positions[6]).norm();

        let mut hm = HeightMapData::default();
        let bbox = BoundingBox::create_bounding_box(&Vector3::new(-40.0, -2.0, -40.0), &Vector3::new(40.0, 10.0, 40.0));
        let raw = vec![(0.0 - (-2.0)) / 12.0; 32 * 32];
        hm.initialize_height_map_data(&bbox, 32, 32, &Vec::new(), &raw, -5.0);

        let mut world = PhysicsWorld::create_physics_world();
        world.sync_height_map(&hm);
        let params = RagdollImpulseParams {
            _impact_delta_v_lh: Vector3::new(6.0, 1.5, 0.0),
            ..Default::default()
        };
        let rid = world
            .spawn_ragdoll_with_kinematics(
                &Matrix4::identity(),
                &skel,
                &rest_models,
                &profile,
                &HashMap::new(),
                &params,
                false,
            )
            .expect("quadruped ragdoll");

        for tick in 0..160 {
            world.step(1.0 / 60.0, Some(&hm), None);
            let snap = world.sample_ragdoll_pose(rid).expect("snapshot");
            let driver_pos = snap
                ._bone_overrides
                .iter()
                .find(|o| o._bone_name == "BackLowLeg.L")
                .and_then(|o| o._position)
                .expect("driver override");
            let foot_pos = snap
                ._bone_overrides
                .iter()
                .find(|o| o._bone_name == "BackFoot.L")
                .and_then(|o| o._position)
                .expect("foot follower override");
            let dist = (foot_pos - driver_pos).norm();
            assert!(
                (dist - expected_dist).abs() < 1e-3,
                "tick {tick}: BackFoot.L drifted from BackLowLeg.L: dist={dist:.5}m expected={expected_dist:.5}m"
            );
        }
    }

    #[test]
    fn test_adaptive_solver_iterations_switch_with_active_ragdoll() {
        let mut world = PhysicsWorld::create_physics_world();
        assert_eq!(
            world._integration_parameters.num_solver_iterations,
            ITEM_ONLY_SOLVER_ITERATIONS
        );
        assert_eq!(
            world._integration_parameters.num_internal_pgs_iterations,
            ITEM_ONLY_INTERNAL_PGS_ITERATIONS
        );

        let item_id = 101_u128;
        world.spawn_dynamic_item(
            item_id,
            &DynamicItemDesc {
                _position: Vector3::new(0.0, 2.0, 0.0),
                _rotation_euler: Vector3::zeros(),
                _linear_velocity: Vector3::zeros(),
                _angular_velocity: Vector3::zeros(),
                _shape: DynamicItemShape::Sphere { _radius: 0.2 },
                _restitution: 0.1,
                _friction: 0.7,
                _mass: 1.0,
            },
        );
        world.step(1.0 / 60.0, None, None);
        assert_eq!(
            world._integration_parameters.num_solver_iterations,
            ITEM_ONLY_SOLVER_ITERATIONS
        );
        assert_eq!(
            world._integration_parameters.num_internal_pgs_iterations,
            ITEM_ONLY_INTERNAL_PGS_ITERATIONS
        );

        let (skel, rest_models, profile) = build_mock_humanoid_for_ragdoll_test();
        let rid = world
            .spawn_ragdoll(
                &nalgebra::Matrix4::new_translation(&Vector3::new(0.0, 2.0, 0.0)),
                &skel,
                &rest_models,
                &profile,
                None,
                &Vector3::new(0.0, 0.0, 2.0),
                false,
            )
            .expect("ragdoll should spawn");
        world.step(1.0 / 60.0, None, None);
        assert_eq!(
            world._integration_parameters.num_solver_iterations,
            RAGDOLL_SOLVER_ITERATIONS
        );
        assert_eq!(
            world._integration_parameters.num_internal_pgs_iterations,
            RAGDOLL_INTERNAL_PGS_ITERATIONS
        );

        world.freeze_ragdoll_by_id(rid);
        world.step(1.0 / 60.0, None, None);
        assert_eq!(
            world._integration_parameters.num_solver_iterations,
            ITEM_ONLY_SOLVER_ITERATIONS
        );
        assert_eq!(
            world._integration_parameters.num_internal_pgs_iterations,
            ITEM_ONLY_INTERNAL_PGS_ITERATIONS
        );
    }

    #[test]
    fn test_dynamic_item_speed_gated_ccd_toggles_with_speed() {
        let mut world = PhysicsWorld::create_physics_world();
        let fast_id = 201_u128;
        let slow_id = 202_u128;

        world.spawn_dynamic_item(
            fast_id,
            &DynamicItemDesc {
                _position: Vector3::new(0.0, 5.0, 0.0),
                _rotation_euler: Vector3::zeros(),
                _linear_velocity: Vector3::new(0.0, 0.0, 20.0),
                _angular_velocity: Vector3::zeros(),
                _shape: DynamicItemShape::Sphere { _radius: 0.15 },
                _restitution: 0.2,
                _friction: 0.5,
                _mass: 1.0,
            },
        );
        world.spawn_dynamic_item(
            slow_id,
            &DynamicItemDesc {
                _position: Vector3::new(5.0, 5.0, 0.0),
                _rotation_euler: Vector3::zeros(),
                _linear_velocity: Vector3::new(0.0, 0.0, 0.5),
                _angular_velocity: Vector3::zeros(),
                _shape: DynamicItemShape::Sphere { _radius: 0.15 },
                _restitution: 0.2,
                _friction: 0.5,
                _mass: 1.0,
            },
        );

        let fast_rb = world._dynamic_items[&fast_id]._body_handle;
        let slow_rb = world._dynamic_items[&slow_id]._body_handle;
        assert!(
            world._rigid_body_set[fast_rb].is_ccd_enabled(),
            "fast thrown item must enable CCD"
        );
        assert!(
            !world._rigid_body_set[slow_rb].is_ccd_enabled(),
            "slow dropped item must disable CCD"
        );

        world.set_dynamic_item_velocity(fast_id, &Vector3::new(0.0, 0.0, 0.5), None);
        assert!(
            !world._rigid_body_set[fast_rb].is_ccd_enabled(),
            "slowed item must disable CCD"
        );

        world.apply_dynamic_item_velocity_delta(slow_id, &Vector3::new(0.0, 0.0, 12.0), None);
        assert!(
            world._rigid_body_set[slow_rb].is_ccd_enabled(),
            "accelerated item must re-enable CCD"
        );
    }

    #[test]
    fn test_sleeping_ragdoll_still_auto_freezes_when_no_bodies_awake() {
        let (skel, rest_models, profile) = build_mock_humanoid_for_ragdoll_test();
        let mut world = PhysicsWorld::create_physics_world();
        let rid = world
            .spawn_ragdoll(
                &nalgebra::Matrix4::new_translation(&Vector3::new(0.0, 1.0, 0.0)),
                &skel,
                &rest_models,
                &profile,
                None,
                &Vector3::zeros(),
                false,
            )
            .expect("ragdoll should spawn");
        assert_eq!(world.active_ragdoll_count(), 1);

        let handles: Vec<RigidBodyHandle> = world._ragdolls[&rid]._bones.iter().map(|b| b._body_handle).collect();
        for h in handles {
            if let Some(rb) = world._rigid_body_set.get_mut(h) {
                rb.sleep();
            }
        }

        world.step(1.0 / 60.0, None, None);
        assert!(
            world.is_ragdoll_frozen(rid),
            "sleeping ragdoll must auto-freeze even when no dynamic bodies are awake"
        );
        assert_eq!(world.active_ragdoll_count(), 0);
    }
}
