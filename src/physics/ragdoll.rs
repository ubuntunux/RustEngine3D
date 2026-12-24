use nalgebra::{Matrix4, Quaternion, UnitQuaternion, Vector3};
use rapier3d::parry::query::{ShapeCastOptions, cast_shapes};
use rapier3d::prelude::{Ball, Capsule, Pose, Vec3};

use crate::physics::coord::{
    compose_lh_matrix, decompose_lh_matrix, is_finite_vec3, lh_to_rh_polar, lh_to_rh_pose, rh_to_lh_polar,
};
use crate::scene::animation::{BoneOverrideSpace, BoneTransformOverride, SkeletonData};
use crate::utilities::system::ptr_as_ref;

pub const MAX_RAGDOLL_CAPSULES: usize = 12;
pub const DEFAULT_CHARACTER_REFERENCE_MASS_KG: f32 = 70.0;
const REFERENCE_CREATURE_DIAG_M: f32 = 3.2;
const MIN_RAGDOLL_TOTAL_MASS_KG: f32 = 10.0;
const MAX_RAGDOLL_TOTAL_MASS_KG: f32 = 5000.0;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum HitZone {
    Head,
    Torso,
    Limb,
    Tail,
}

#[derive(Clone, Debug)]
pub struct BoneCapsuleSpec {
    pub _bone_name: String,
    pub _parent_bone_name: Option<String>,
    pub _local_offset: Vector3<f32>,
    pub _local_rot: Quaternion<f32>,
    pub _half_length: f32,
    pub _radius: f32,
    pub _rest_scale: f32,
    pub _mass: f32,
    pub _hit_zone: HitZone,
    pub _swing_limit_rad: f32,
    pub _twist_limit_rad: f32,
}

#[derive(Clone, Debug)]
pub struct RagdollFollowerSpec {
    pub _bone_name: String,
    pub _driver_bone_name: String,
}

#[derive(Clone, Debug, Default)]
pub struct RagdollHitboxProfile {
    pub _root_bone_name: String,
    pub _capsules: Vec<BoneCapsuleSpec>,
    pub _followers: Vec<RagdollFollowerSpec>,
    pub _total_mass_kg: f32,
    pub _enabled: bool,
}

impl RagdollHitboxProfile {
    /// Scales every bone capsule mass uniformly so the total equals `target_mass_kg`,
    /// preserving safe parent-child mass ratios for joint stability.
    pub fn apply_total_mass_kg(&mut self, target_mass_kg: f32) {
        if self._capsules.is_empty() || !target_mass_kg.is_finite() || target_mass_kg <= 0.0 {
            return;
        }
        let target = target_mass_kg.clamp(MIN_RAGDOLL_TOTAL_MASS_KG, MAX_RAGDOLL_TOTAL_MASS_KG);
        let current_sum: f32 = self._capsules.iter().map(|c| c._mass.max(0.5)).sum::<f32>().max(1.0);
        let scale = target / current_sum;
        for cap in &mut self._capsules {
            cap._mass = (cap._mass.max(0.5) * scale).max(0.5);
        }
        self._total_mass_kg = self._capsules.iter().map(|c| c._mass).sum();
    }
}

#[derive(Clone, Debug)]
pub struct BoneHitResult {
    pub _bone_index: usize,
    pub _bone_name: String,
    pub _hit_zone: HitZone,
    pub _toi: f32,
    pub _world_hit_point: Vector3<f32>,
    pub _world_hit_normal: Vector3<f32>,
}

#[derive(Clone, Copy, Debug, Default)]
pub struct BoneInitialVelocity {
    pub _linvel_lh: Vector3<f32>,
    pub _angvel_lh: Vector3<f32>,
}

#[derive(Clone, Debug)]
pub struct RagdollImpulseParams {
    pub _hit_bone_name: Option<String>,
    pub _hit_world_point_lh: Option<Vector3<f32>>,
    pub _impact_delta_v_lh: Vector3<f32>,
    pub _extra_com_angvel_lh: Vector3<f32>,
    pub _whiplash_ratio: f32,
    pub _reference_mass_kg: f32,
    pub _mass_response_exponent: f32,
    pub _restitution_override: Option<f32>,
    pub _lift_offset_lh: Vector3<f32>,
}

impl Default for RagdollImpulseParams {
    fn default() -> Self {
        Self {
            _hit_bone_name: None,
            _hit_world_point_lh: None,
            _impact_delta_v_lh: Vector3::zeros(),
            _extra_com_angvel_lh: Vector3::zeros(),
            _whiplash_ratio: 0.25,
            _reference_mass_kg: DEFAULT_CHARACTER_REFERENCE_MASS_KG,
            _mass_response_exponent: 0.65,
            _restitution_override: None,
            _lift_offset_lh: Vector3::zeros(),
        }
    }
}

#[derive(Clone, Debug, Default)]
pub struct RagdollPoseSnapshot {
    pub _bone_overrides: Vec<BoneTransformOverride>,
    pub _root_world_pos: Vector3<f32>,
    pub _bounds_min: Vector3<f32>,
    pub _bounds_max: Vector3<f32>,
    pub _is_frozen: bool,
}

/// Computes rest-pose model matrices for all bones in `skeleton`.
pub fn compute_skeleton_rest_models(skeleton: &SkeletonData) -> Vec<Matrix4<f32>> {
    skeleton._bones.iter().map(|b| b._inv_bind_matrix.try_inverse().unwrap_or_else(Matrix4::identity)).collect()
}

fn infer_hit_zone(name_lower: &str) -> HitZone {
    if name_lower.contains("head") || name_lower.contains("jaw") || name_lower.contains("skull") {
        HitZone::Head
    } else if name_lower.contains("tail") {
        HitZone::Tail
    } else if name_lower.contains("hip")
        || name_lower.contains("pelvis")
        || name_lower.contains("spine")
        || name_lower.contains("chest")
        || name_lower.contains("torso")
        || name_lower.contains("neck")
        || name_lower.contains("body")
        || name_lower.contains("root")
    {
        HitZone::Torso
    } else {
        HitZone::Limb
    }
}

fn rotation_from_y_to(dir: &Vector3<f32>) -> Quaternion<f32> {
    let Some(unit_dir) = dir.try_normalize(1e-5) else {
        return Quaternion::new(1.0, 0.0, 0.0, 0.0);
    };
    let y = Vector3::y();
    let dot = y.dot(&unit_dir).clamp(-1.0, 1.0);
    if dot > 0.9999 {
        return Quaternion::new(1.0, 0.0, 0.0, 0.0);
    }
    if dot < -0.9999 {
        return *UnitQuaternion::from_axis_angle(&Vector3::x_axis(), std::f32::consts::PI).quaternion();
    }
    *UnitQuaternion::rotation_between(&y, &unit_dir).unwrap_or_else(UnitQuaternion::identity).quaternion()
}

fn make_capsule_spec_from_segment(
    bone_name: &str,
    parent_bone_name: Option<String>,
    bone_rest_model: &Matrix4<f32>,
    seg_end_model: &Vector3<f32>,
    radius: f32,
    mass: f32,
    hit_zone: HitZone,
    swing_limit_rad: f32,
    twist_limit_rad: f32,
) -> BoneCapsuleSpec {
    let (bone_pos, bone_rot, bone_scale) = decompose_lh_matrix(bone_rest_model);
    let rest_scale = ((bone_scale.x.abs() + bone_scale.y.abs() + bone_scale.z.abs()) / 3.0).max(1e-4);
    let uq_bone_inv = UnitQuaternion::from_quaternion(bone_rot.normalize()).inverse();
    let seg_vec_model = *seg_end_model - bone_pos;
    let seg_len = seg_vec_model.norm();
    let r = radius.clamp(0.05, 0.85);
    let half_len = (seg_len * 0.5 - r * 0.35).clamp(0.04, 1.5);
    let mid_model = bone_pos + seg_vec_model * 0.5;
    let local_offset = uq_bone_inv * (mid_model - bone_pos);
    let seg_dir_local = uq_bone_inv * seg_vec_model;
    let local_rot = if seg_len > 0.03 {
        rotation_from_y_to(&seg_dir_local)
    } else {
        Quaternion::new(1.0, 0.0, 0.0, 0.0)
    };

    BoneCapsuleSpec {
        _bone_name: bone_name.to_string(),
        _parent_bone_name: parent_bone_name,
        _local_offset: local_offset,
        _local_rot: local_rot,
        _half_length: half_len,
        _radius: r,
        _rest_scale: rest_scale,
        _mass: mass.max(0.5),
        _hit_zone: hit_zone,
        _swing_limit_rad: swing_limit_rad.clamp(0.15, 1.6),
        _twist_limit_rad: twist_limit_rad.clamp(0.1, 1.1),
    }
}

fn find_first_child_model_pos(skeleton: &SkeletonData, rest_models: &[Matrix4<f32>], bone_idx: usize) -> Vector3<f32> {
    let bone = &skeleton._bones[bone_idx];
    let bone_pos = Vector3::new(
        rest_models[bone_idx][(0, 3)],
        rest_models[bone_idx][(1, 3)],
        rest_models[bone_idx][(2, 3)],
    );
    for &child_ptr in &bone._children {
        if child_ptr.is_null() {
            continue;
        }
        let child_idx = ptr_as_ref(child_ptr)._index;
        if let Some(cm) = rest_models.get(child_idx) {
            let child_pos = Vector3::new(cm[(0, 3)], cm[(1, 3)], cm[(2, 3)]);
            if (child_pos - bone_pos).norm() > 0.04 {
                return child_pos;
            }
        }
    }
    bone_pos + Vector3::new(0.0, 0.25, 0.0)
}

fn build_humanoid_mixamo_profile(skeleton: &SkeletonData, rest_models: &[Matrix4<f32>]) -> RagdollHitboxProfile {
    let h_scale = skeleton._rest_root_height.clamp(0.4, 2.5);
    let defs: [(&str, Option<&str>, Option<&str>, f32, f32, HitZone, f32, f32); 11] = [
        (
            "mixamorig:Hips",
            None,
            Some("mixamorig:Spine1"),
            0.16,
            18.0,
            HitZone::Torso,
            0.8,
            0.5,
        ),
        (
            "mixamorig:Spine2",
            Some("mixamorig:Hips"),
            Some("mixamorig:Neck"),
            0.17,
            16.0,
            HitZone::Torso,
            0.65,
            0.4,
        ),
        (
            "mixamorig:Head",
            Some("mixamorig:Spine2"),
            None,
            0.13,
            6.0,
            HitZone::Head,
            0.7,
            0.55,
        ),
        (
            "mixamorig:LeftArm",
            Some("mixamorig:Spine2"),
            Some("mixamorig:LeftForeArm"),
            0.075,
            4.0,
            HitZone::Limb,
            1.3,
            0.6,
        ),
        (
            "mixamorig:LeftForeArm",
            Some("mixamorig:LeftArm"),
            Some("mixamorig:LeftHand"),
            0.06,
            2.5,
            HitZone::Limb,
            1.2,
            0.35,
        ),
        (
            "mixamorig:RightArm",
            Some("mixamorig:Spine2"),
            Some("mixamorig:RightForeArm"),
            0.075,
            4.0,
            HitZone::Limb,
            1.3,
            0.6,
        ),
        (
            "mixamorig:RightForeArm",
            Some("mixamorig:RightArm"),
            Some("mixamorig:RightHand"),
            0.06,
            2.5,
            HitZone::Limb,
            1.2,
            0.35,
        ),
        (
            "mixamorig:LeftUpLeg",
            Some("mixamorig:Hips"),
            Some("mixamorig:LeftLeg"),
            0.10,
            9.0,
            HitZone::Limb,
            1.0,
            0.35,
        ),
        (
            "mixamorig:LeftLeg",
            Some("mixamorig:LeftUpLeg"),
            Some("mixamorig:LeftFoot"),
            0.08,
            6.0,
            HitZone::Limb,
            1.1,
            0.25,
        ),
        (
            "mixamorig:RightUpLeg",
            Some("mixamorig:Hips"),
            Some("mixamorig:RightLeg"),
            0.10,
            9.0,
            HitZone::Limb,
            1.0,
            0.35,
        ),
        (
            "mixamorig:RightLeg",
            Some("mixamorig:RightUpLeg"),
            Some("mixamorig:RightFoot"),
            0.08,
            6.0,
            HitZone::Limb,
            1.1,
            0.25,
        ),
    ];

    let mut capsules = Vec::with_capacity(defs.len());
    for (name, parent, end_opt, radius_base, mass, zone, swing, twist) in defs {
        let Some(&idx) = skeleton._bone_index_map.get(name) else {
            continue;
        };
        let end_pos = if let Some(end_name) = end_opt
            && let Some(&end_idx) = skeleton._bone_index_map.get(end_name)
        {
            let m = &rest_models[end_idx];
            Vector3::new(m[(0, 3)], m[(1, 3)], m[(2, 3)])
        } else if zone == HitZone::Head {
            let m = &rest_models[idx];
            Vector3::new(m[(0, 3)], m[(1, 3)] + 0.22 * h_scale, m[(2, 3)])
        } else {
            find_first_child_model_pos(skeleton, rest_models, idx)
        };
        let valid_parent = parent.filter(|p| skeleton._bone_index_map.contains_key(*p)).map(str::to_string);
        capsules.push(make_capsule_spec_from_segment(
            name,
            valid_parent,
            &rest_models[idx],
            &end_pos,
            radius_base * 0.78 * h_scale,
            mass,
            zone,
            swing,
            twist,
        ));
    }

    let mut profile = RagdollHitboxProfile {
        _root_bone_name: "mixamorig:Hips".to_string(),
        _enabled: !capsules.is_empty(),
        _total_mass_kg: 0.0,
        _capsules: capsules,
        _followers: Vec::new(),
    };
    let estimated_mass = (DEFAULT_CHARACTER_REFERENCE_MASS_KG * (h_scale / 0.95).powf(2.4)).clamp(25.0, 220.0);
    profile.apply_total_mass_kg(estimated_mass);
    profile
}

fn is_non_organic_model(model_name: &str) -> bool {
    let lower = model_name.to_lowercase();
    lower.contains("ufo") || lower.contains("fishing_rod")
}

/// Builds a shared `RagdollHitboxProfile` used by both bone-capsule hit detection and death ragdolls.
/// Supports the canonical Mixamo 11-capsule humanoid preset and an automatic hierarchy builder for creatures.
pub fn build_ragdoll_hitbox_profile(skeleton: &SkeletonData, model_name: &str) -> RagdollHitboxProfile {
    if is_non_organic_model(model_name) || skeleton._bones.len() < 3 {
        return RagdollHitboxProfile::default();
    }
    let rest_models = compute_skeleton_rest_models(skeleton);
    if skeleton._bone_index_map.contains_key("mixamorig:Hips")
        && skeleton._bone_index_map.contains_key("mixamorig:Head")
    {
        return build_humanoid_mixamo_profile(skeleton, &rest_models);
    }

    // Generic auto-builder for dinosaurs, quadrupeds, spiders, and third-party rigs.
    let mut min_pt = Vector3::new(f32::MAX, f32::MAX, f32::MAX);
    let mut max_pt = Vector3::new(f32::MIN, f32::MIN, f32::MIN);
    for m in &rest_models {
        let p = Vector3::new(m[(0, 3)], m[(1, 3)], m[(2, 3)]);
        if is_finite_vec3(&p) {
            min_pt = min_pt.inf(&p);
            max_pt = max_pt.sup(&p);
        }
    }
    let diag = (max_pt - min_pt).norm().clamp(0.4, 20.0);
    let y_span = (max_pt.y - min_pt.y).max(0.0);
    let base_radius = (diag * 0.08).clamp(0.08, 0.75);

    let mut scored: Vec<(i32, u32, usize)> = Vec::new();
    for bone in &skeleton._bones {
        let lower = bone._name.to_lowercase();
        if lower.contains("finger")
            || lower.contains("toe")
            || lower.contains("eye")
            || lower.contains("thumb")
            || lower.contains("end")
            || lower.contains("nub")
        {
            continue;
        }
        let end_pos = find_first_child_model_pos(skeleton, &rest_models, bone._index);
        let bone_pos = Vector3::new(
            rest_models[bone._index][(0, 3)],
            rest_models[bone._index][(1, 3)],
            rest_models[bone._index][(2, 3)],
        );
        // Skip ground-level non-anatomical armature origin bones whose direct torso/hip child sits well above them.
        if bone._depth == 0 && y_span > 0.25 && bone_pos.y <= min_pt.y + y_span * 0.12 {
            let has_elevated_body_child = bone._children.iter().any(|&child_ptr| {
                if child_ptr.is_null() {
                    return false;
                }
                let child = ptr_as_ref(child_ptr);
                let cl = child._name.to_lowercase();
                let is_body_name = cl.contains("body")
                    || cl.contains("torso")
                    || cl.contains("spine")
                    || cl.contains("pelvis")
                    || cl.contains("hip");
                if !is_body_name {
                    return false;
                }
                rest_models.get(child._index).is_some_and(|cm| (cm[(1, 3)] - bone_pos.y) > y_span * 0.25)
            });
            if has_elevated_body_child {
                continue;
            }
        }
        let seg_len = (end_pos - bone_pos).norm();
        let semantic_bonus = if lower.contains("hip") || lower.contains("pelvis") || lower.contains("root") {
            100
        } else if lower.contains("head") || lower.contains("skull") {
            90
        } else if lower.contains("spine") || lower.contains("chest") || lower.contains("body") {
            80
        } else if lower.contains("neck") || lower.contains("tail") {
            60
        } else if lower.contains("thigh") || lower.contains("upleg") || lower.contains("leg") || lower.contains("arm") {
            50
        } else {
            10
        };
        let len_score = (seg_len * 40.0) as i32;
        scored.push((semantic_bonus + len_score, bone._depth, bone._index));
    }

    scored.sort_by(|a, b| b.0.cmp(&a.0).then_with(|| a.1.cmp(&b.1)));
    scored.truncate(MAX_RAGDOLL_CAPSULES);
    // Re-sort by hierarchy depth so parents always come before children.
    scored.sort_by_key(|&(_, depth, idx)| (depth, idx));

    if scored.is_empty() {
        return RagdollHitboxProfile::default();
    }

    let selected: std::collections::HashSet<usize> = scored.iter().map(|&(_, _, idx)| idx).collect();
    let min_depth = scored.iter().map(|&(_, depth, _)| depth).min().unwrap_or(0);
    let root_idx = scored
        .iter()
        .filter(|&&(_, depth, _)| depth == min_depth)
        .max_by_key(|&&(score, _, _)| score)
        .map(|&(_, _, idx)| idx)
        .unwrap_or(scored[0].2);
    let root_name = skeleton._bones[root_idx]._name.clone();

    let mut capsules = Vec::with_capacity(scored.len());
    for &(_, _, idx) in &scored {
        let bone = &skeleton._bones[idx];
        // Find nearest selected ancestor so the joint tree stays fully connected.
        let mut parent_name = None;
        let mut cur_parent = bone._parent;
        while !cur_parent.is_null() {
            let p_ref = ptr_as_ref(cur_parent);
            if selected.contains(&p_ref._index) {
                parent_name = Some(p_ref._name.clone());
                break;
            }
            cur_parent = p_ref._parent;
        }
        // Drop disconnected IK targets (e.g. ground foot bones whose armature root was skipped).
        if idx != root_idx && parent_name.is_none() {
            continue;
        }
        let zone = infer_hit_zone(&bone._name.to_lowercase());
        let r = match zone {
            HitZone::Torso => base_radius * 1.15,
            HitZone::Head => base_radius * 0.9,
            HitZone::Tail => base_radius * 0.55,
            HitZone::Limb => base_radius * 0.65,
        };
        let mass = match zone {
            HitZone::Torso => 18.0,
            HitZone::Head => 8.0,
            HitZone::Tail => 5.0,
            HitZone::Limb => 7.0,
        };
        let (swing_limit, twist_limit) = match zone {
            HitZone::Torso => (0.45, 0.25),
            HitZone::Head => (0.55, 0.30),
            HitZone::Limb => (0.75, 0.35),
            HitZone::Tail => (0.65, 0.35),
        };
        let end_pos = find_first_child_model_pos(skeleton, &rest_models, idx);
        capsules.push(make_capsule_spec_from_segment(
            &bone._name,
            parent_name,
            &rest_models[idx],
            &end_pos,
            r,
            mass,
            zone,
            swing_limit,
            twist_limit,
        ));
    }

    // Bind skipped armature ancestors (e.g. ground `root`) and detached sibling IK branches
    // (e.g. `*Foot.*` under `root`) rigidly to their nearest simulated descendant bone so
    // skinned vertices never tear back toward the upright object transform.
    let mut followers: Vec<RagdollFollowerSpec> = Vec::new();
    let simulated_set: std::collections::HashSet<usize> =
        capsules.iter().filter_map(|c| skeleton._bone_index_map.get(&c._bone_name).copied()).collect();
    let mut root_ancestors: std::collections::HashSet<usize> = std::collections::HashSet::new();
    let mut cur_anc = skeleton._bones[root_idx]._parent;
    while !cur_anc.is_null() {
        let anc_ref = ptr_as_ref(cur_anc);
        root_ancestors.insert(anc_ref._index);
        cur_anc = anc_ref._parent;
    }
    if !root_ancestors.is_empty() {
        let mut root_descendants: std::collections::HashSet<usize> = std::collections::HashSet::new();
        root_descendants.insert(root_idx);
        for bone in &skeleton._bones {
            let mut cur = bone._parent;
            while !cur.is_null() {
                let p_ref = ptr_as_ref(cur);
                if p_ref._index == root_idx {
                    root_descendants.insert(bone._index);
                    break;
                }
                cur = p_ref._parent;
            }
        }
        let mut anc_list: Vec<usize> = root_ancestors.iter().copied().collect();
        anc_list.sort_unstable();
        for anc_idx in anc_list {
            followers.push(RagdollFollowerSpec {
                _bone_name: skeleton._bones[anc_idx]._name.clone(),
                _driver_bone_name: root_name.clone(),
            });
        }
        for bone in &skeleton._bones {
            if root_descendants.contains(&bone._index) || root_ancestors.contains(&bone._index) {
                continue;
            }
            let is_top_detached = bone._parent.is_null() || root_ancestors.contains(&ptr_as_ref(bone._parent)._index);
            if !is_top_detached {
                continue;
            }
            let b_pos = Vector3::new(
                rest_models[bone._index][(0, 3)],
                rest_models[bone._index][(1, 3)],
                rest_models[bone._index][(2, 3)],
            );
            let mut nearest_desc_idx = root_idx;
            let mut best_dist_sq = f32::MAX;
            for &d_idx in &root_descendants {
                let dm = &rest_models[d_idx];
                let d_pos = Vector3::new(dm[(0, 3)], dm[(1, 3)], dm[(2, 3)]);
                let dist_sq = (d_pos - b_pos).norm_squared();
                if dist_sq < best_dist_sq {
                    best_dist_sq = dist_sq;
                    nearest_desc_idx = d_idx;
                }
            }
            let mut driver_idx = nearest_desc_idx;
            while !simulated_set.contains(&driver_idx) {
                let p = skeleton._bones[driver_idx]._parent;
                if p.is_null() {
                    driver_idx = root_idx;
                    break;
                }
                driver_idx = ptr_as_ref(p)._index;
            }
            followers.push(RagdollFollowerSpec {
                _bone_name: bone._name.clone(),
                _driver_bone_name: skeleton._bones[driver_idx]._name.clone(),
            });
        }
    }

    let mut profile = RagdollHitboxProfile {
        _root_bone_name: root_name,
        _enabled: !capsules.is_empty(),
        _total_mass_kg: 0.0,
        _capsules: capsules,
        _followers: followers,
    };
    let size_ratio = (diag / REFERENCE_CREATURE_DIAG_M).clamp(0.35, 8.0);
    let estimated_mass = (DEFAULT_CHARACTER_REFERENCE_MASS_KG * size_ratio.powf(2.2))
        .clamp(MIN_RAGDOLL_TOTAL_MASS_KG, MAX_RAGDOLL_TOTAL_MASS_KG);
    profile.apply_total_mass_kg(estimated_mass);
    profile
}

/// Computes the uniform capsule scale ratio relative to the bone's rest scale.
pub fn compute_capsule_scale_ratio(bone_scale: &Vector3<f32>, rest_scale: f32) -> f32 {
    let avg_scale = ((bone_scale.x.abs() + bone_scale.y.abs() + bone_scale.z.abs()) / 3.0).max(1e-4);
    (avg_scale / rest_scale.max(1e-4)).clamp(0.05, 10.0)
}

/// Computes `(capsule_world_pos_lh, capsule_world_rot_lh, bone_scale)` from a bone matrix in one decomposition.
pub fn compute_capsule_pose_from_bone_matrix_lh(
    bone_matrix: &Matrix4<f32>,
    spec: &BoneCapsuleSpec,
) -> (Vector3<f32>, Quaternion<f32>, Vector3<f32>) {
    let (bone_pos, bone_rot, bone_scale) = decompose_lh_matrix(bone_matrix);
    let uq_bone = UnitQuaternion::from_quaternion(bone_rot.normalize());
    let rel_scale = bone_scale / spec._rest_scale.max(1e-4);
    let scaled_offset = spec._local_offset.component_mul(&rel_scale);
    let cap_pos = bone_pos + uq_bone * scaled_offset;
    let cap_rot = (bone_rot * spec._local_rot).normalize();
    (cap_pos, cap_rot, bone_scale)
}

/// Computes `(capsule_world_pos_lh, capsule_world_rot_lh)` for a given `BoneCapsuleSpec`.
pub fn compute_capsule_world_pose_lh(
    object_world_transform: &Matrix4<f32>,
    bone_model_transform: &Matrix4<f32>,
    spec: &BoneCapsuleSpec,
) -> (Vector3<f32>, Quaternion<f32>) {
    let bone_world = object_world_transform * bone_model_transform;
    let (cap_pos, cap_rot, _) = compute_capsule_pose_from_bone_matrix_lh(&bone_world, spec);
    (cap_pos, cap_rot)
}

/// Reconstructs the LH bone world `BoneTransformOverride` from a simulated capsule world pose.
pub fn build_bone_override_from_capsule_pose(
    spec: &BoneCapsuleSpec,
    cap_pos_lh: &Vector3<f32>,
    cap_rot_lh: &Quaternion<f32>,
    bone_scale: &Vector3<f32>,
) -> BoneTransformOverride {
    let uq_local_inv = UnitQuaternion::from_quaternion(spec._local_rot.normalize()).inverse();
    let bone_rot = (*cap_rot_lh * uq_local_inv.quaternion()).normalize();
    let uq_bone = UnitQuaternion::from_quaternion(bone_rot);
    let rel_scale = bone_scale / spec._rest_scale.max(1e-4);
    let scaled_offset = spec._local_offset.component_mul(&rel_scale);
    let bone_pos = *cap_pos_lh - uq_bone * scaled_offset;
    BoneTransformOverride {
        _bone_name: spec._bone_name.clone(),
        _space: BoneOverrideSpace::World,
        _position: Some(bone_pos),
        _rotation: Some(bone_rot),
        _scale: None,
        _weight: 1.0,
    }
}

/// Narrowphase swept sphere cast against a character's animated bone capsules.
pub fn cast_sphere_against_bone_capsules(
    object_world_transform: &Matrix4<f32>,
    skeleton: &SkeletonData,
    bone_model_transforms: &[Matrix4<f32>],
    profile: &RagdollHitboxProfile,
    start_world_lh: &Vector3<f32>,
    end_world_lh: &Vector3<f32>,
    sphere_radius: f32,
) -> Option<BoneHitResult> {
    if !profile._enabled || profile._capsules.is_empty() {
        return None;
    }
    let delta_lh = end_world_lh - start_world_lh;
    if delta_lh.norm_squared() <= 1e-8 {
        return None;
    }

    let ball = Ball::new(sphere_radius.max(0.02));
    let ball_pos_rh = Pose::from_translation(lh_to_rh_polar(start_world_lh));
    let ball_vel_rh = lh_to_rh_polar(&delta_lh);
    let options = ShapeCastOptions {
        max_time_of_impact: 1.0,
        target_distance: 0.0,
        stop_at_penetration: true,
        compute_impact_geometry_on_penetration: true,
    };

    let mut best: Option<BoneHitResult> = None;
    for spec in &profile._capsules {
        let Some(&bone_idx) = skeleton._bone_index_map.get(&spec._bone_name) else {
            continue;
        };
        let Some(bone_model) = bone_model_transforms.get(bone_idx) else {
            continue;
        };
        let bone_world = object_world_transform * bone_model;
        let (cap_pos_lh, cap_rot_lh, bone_scale) = compute_capsule_pose_from_bone_matrix_lh(&bone_world, spec);
        let scale_ratio = compute_capsule_scale_ratio(&bone_scale, spec._rest_scale);
        let cap_pose_rh = lh_to_rh_pose(&cap_pos_lh, &cap_rot_lh);
        let cap_shape = Capsule::new_y(
            (spec._half_length * scale_ratio).max(0.02),
            (spec._radius * scale_ratio).max(0.04),
        );

        if let Ok(Some(hit)) = cast_shapes(
            &ball_pos_rh,
            ball_vel_rh,
            &ball,
            &cap_pose_rh,
            Vec3::ZERO,
            &cap_shape,
            options,
        ) {
            if best.as_ref().is_none_or(|b| hit.time_of_impact < b._toi) {
                let hit_pt_lh = rh_to_lh_polar(hit.witness2);
                let normal_lh = rh_to_lh_polar(-hit.normal2);
                best = Some(BoneHitResult {
                    _bone_index: bone_idx,
                    _bone_name: spec._bone_name.clone(),
                    _hit_zone: spec._hit_zone,
                    _toi: hit.time_of_impact,
                    _world_hit_point: if is_finite_vec3(&hit_pt_lh) {
                        hit_pt_lh
                    } else {
                        *start_world_lh
                    },
                    _world_hit_normal: if is_finite_vec3(&normal_lh) {
                        normal_lh
                    } else {
                        Vector3::y()
                    },
                });
            }
        }
    }
    best
}

pub fn compose_capsule_world_matrix(cap_pos_lh: &Vector3<f32>, cap_rot_lh: &Quaternion<f32>) -> Matrix4<f32> {
    compose_lh_matrix(cap_pos_lh, cap_rot_lh, &Vector3::new(1.0, 1.0, 1.0))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::scene::animation::{SkeletonDataCreateInfo, SkeletonHierarchyTree};
    use std::collections::HashMap;

    fn make_mock_humanoid() -> (SkeletonData, Vec<Matrix4<f32>>) {
        let names = vec![
            "mixamorig:Hips".to_string(),
            "mixamorig:Spine2".to_string(),
            "mixamorig:Head".to_string(),
            "mixamorig:LeftUpLeg".to_string(),
            "mixamorig:LeftLeg".to_string(),
            "mixamorig:LeftFoot".to_string(),
            "mixamorig:RightUpLeg".to_string(),
            "mixamorig:RightLeg".to_string(),
            "mixamorig:RightFoot".to_string(),
        ];
        let positions = [
            Vector3::new(0.0, 1.0, 0.0),    // Hips
            Vector3::new(0.0, 1.4, 0.0),    // Spine2
            Vector3::new(0.0, 1.75, 0.0),   // Head
            Vector3::new(-0.22, 0.95, 0.0), // L UpLeg (wide stance so gap at x=0 is empty!)
            Vector3::new(-0.22, 0.50, 0.0), // L Leg
            Vector3::new(-0.22, 0.05, 0.0), // L Foot
            Vector3::new(0.22, 0.95, 0.0),  // R UpLeg
            Vector3::new(0.22, 0.50, 0.0),  // R Leg
            Vector3::new(0.22, 0.05, 0.0),  // R Foot
        ];
        let inv_binds: Vec<Matrix4<f32>> = positions.iter().map(|p| Matrix4::new_translation(&(-p))).collect();
        let rest_models: Vec<Matrix4<f32>> = positions.iter().map(Matrix4::new_translation).collect();

        let make_leaf = |k: &str| (k.to_string(), SkeletonHierarchyTree::default());
        let l_leg = SkeletonHierarchyTree {
            _children: HashMap::from([make_leaf("mixamorig:LeftFoot")]),
        };
        let l_upleg = SkeletonHierarchyTree {
            _children: HashMap::from([("mixamorig:LeftLeg".to_string(), l_leg)]),
        };
        let r_leg = SkeletonHierarchyTree {
            _children: HashMap::from([make_leaf("mixamorig:RightFoot")]),
        };
        let r_upleg = SkeletonHierarchyTree {
            _children: HashMap::from([("mixamorig:RightLeg".to_string(), r_leg)]),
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
        let info = SkeletonDataCreateInfo {
            _name: "humanoid".to_string(),
            _transform: Matrix4::identity(),
            _hierarchy: SkeletonHierarchyTree {
                _children: HashMap::from([("mixamorig:Hips".to_string(), hips)]),
            },
            _bone_names: names,
            _inv_bind_matrices: inv_binds,
        };
        (SkeletonData::create_skeleton_data(0, &info), rest_models)
    }

    #[test]
    fn test_bone_capsule_headshot_torso_and_leg_gap_miss() {
        let (skel, rest_models) = make_mock_humanoid();
        let profile = build_ragdoll_hitbox_profile(&skel, "characters/aru");
        assert!(profile._enabled);
        assert!(profile._capsules.len() >= 6);

        let world_tf = Matrix4::new_translation(&Vector3::new(0.0, 0.0, 10.0));

        // 1. Headshot hits HitZone::Head
        let head_hit = cast_sphere_against_bone_capsules(
            &world_tf,
            &skel,
            &rest_models,
            &profile,
            &Vector3::new(0.0, 1.85, 5.0),
            &Vector3::new(0.0, 1.85, 15.0),
            0.08,
        )
        .expect("should hit head capsule");
        assert_eq!(head_hit._hit_zone, HitZone::Head);
        assert_eq!(head_hit._bone_name, "mixamorig:Head");

        // 2. Torso hit hits HitZone::Torso
        let torso_hit = cast_sphere_against_bone_capsules(
            &world_tf,
            &skel,
            &rest_models,
            &profile,
            &Vector3::new(0.0, 1.5, 5.0),
            &Vector3::new(0.0, 1.5, 15.0),
            0.1,
        )
        .expect("should hit torso capsule");
        assert_eq!(torso_hit._hit_zone, HitZone::Torso);

        // 3. Shot straight through the empty gap between legs at x=0, y=0.35 MUST MISS
        let gap_hit = cast_sphere_against_bone_capsules(
            &world_tf,
            &skel,
            &rest_models,
            &profile,
            &Vector3::new(0.0, 0.35, 5.0),
            &Vector3::new(0.0, 0.35, 15.0),
            0.05,
        );
        assert!(
            gap_hit.is_none(),
            "shot through empty space between legs should miss, got {gap_hit:?}"
        );
    }

    #[test]
    fn test_non_organic_rig_excluded_and_pose_round_trip() {
        let (skel, rest_models) = make_mock_humanoid();
        assert!(!build_ragdoll_hitbox_profile(&skel, "characters/ufo")._enabled);
        assert!(!build_ragdoll_hitbox_profile(&skel, "items/fishing_rod")._enabled);

        let profile = build_ragdoll_hitbox_profile(&skel, "characters/koa");
        let world_tf = Matrix4::new_translation(&Vector3::new(2.0, 1.0, -3.0));
        let spec = &profile._capsules[0];
        let bone_idx = skel._bone_index_map[&spec._bone_name];
        let orig_bone_world = world_tf * rest_models[bone_idx];
        let (orig_pos, orig_rot, _) = decompose_lh_matrix(&orig_bone_world);

        let (cap_pos, cap_rot) = compute_capsule_world_pose_lh(&world_tf, &rest_models[bone_idx], spec);
        let ov = build_bone_override_from_capsule_pose(spec, &cap_pos, &cap_rot, &Vector3::new(1.0, 1.0, 1.0));
        let rec_pos = ov._position.unwrap();
        let rec_rot = ov._rotation.unwrap();
        assert!((rec_pos - orig_pos).norm() < 1e-4);
        assert!((rec_rot.dot(&orig_rot).abs() - 1.0).abs() < 1e-4);
    }

    #[test]
    fn test_capsule_pose_round_trip_with_rest_and_model_scales() {
        let (skel, rest_models) = make_mock_humanoid();
        let profile = build_ragdoll_hitbox_profile(&skel, "characters/velociraptor");
        let base_spec = &profile._capsules[0];
        let bone_idx = skel._bone_index_map[&base_spec._bone_name];

        for (rest_scale, model_scale) in [(0.01_f32, 1.0_f32), (1.0_f32, 0.2_f32)] {
            let mut spec = base_spec.clone();
            spec._rest_scale = rest_scale;
            spec._local_offset = Vector3::new(0.12, 0.34, -0.08);
            let bone_model = Matrix4::new_translation(&Vector3::new(0.2, 0.9, 0.1))
                * Matrix4::new_nonuniform_scaling(&Vector3::new(rest_scale, rest_scale, rest_scale));
            let world_tf = Matrix4::new_translation(&Vector3::new(3.0, 1.5, -2.0))
                * Matrix4::new_nonuniform_scaling(&Vector3::new(model_scale, model_scale, model_scale));
            let orig_bone_world = world_tf * bone_model;
            let (orig_pos, orig_rot, bone_scale) = decompose_lh_matrix(&orig_bone_world);

            let (cap_pos, cap_rot) = compute_capsule_world_pose_lh(&world_tf, &bone_model, &spec);
            let expected_offset = spec._local_offset * model_scale;
            let uq_orig = UnitQuaternion::from_quaternion(orig_rot.normalize());
            let expected_cap_pos = orig_pos + uq_orig * expected_offset;
            assert!((cap_pos - expected_cap_pos).norm() < 1e-4);

            let ov = build_bone_override_from_capsule_pose(&spec, &cap_pos, &cap_rot, &bone_scale);
            let rec_pos = ov._position.unwrap();
            let rec_rot = ov._rotation.unwrap();
            assert!((rec_pos - orig_pos).norm() < 1e-4);
            assert!((rec_rot.dot(&orig_rot).abs() - 1.0).abs() < 1e-4);
        }
        let _ = rest_models[bone_idx];
    }

    #[test]
    fn test_ground_origin_root_skipped_for_elevated_body_rig() {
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
            Vector3::new(0.0, 0.0, 0.0),   // root (ground origin)
            Vector3::new(0.4, 0.02, -0.8), // BackFoot.L (IK foot target under root)
            Vector3::new(0.0, 1.8, 0.0),   // Body (elevated anatomical torso)
            Vector3::new(0.0, 1.5, 1.2),   // Head
            Vector3::new(0.0, 1.3, -1.0),  // Tail1
            Vector3::new(0.4, 1.1, -0.6),  // BackLeg.L
            Vector3::new(0.4, 0.5, -0.6),  // BackLowLeg.L
            Vector3::new(0.4, 0.03, -0.8), // BackLowLeg.L_end
        ];
        let inv_binds: Vec<Matrix4<f32>> = positions.iter().map(|p| Matrix4::new_translation(&(-p))).collect();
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
        assert!(profile._enabled);
        assert_eq!(profile._root_bone_name, "Body");
        assert!(profile._capsules.iter().all(|c| c._bone_name != "root"));
        assert!(profile._capsules.iter().all(|c| c._bone_name != "BackFoot.L"));
        for cap in profile._capsules.iter().skip(1) {
            assert!(
                cap._parent_bone_name.is_some(),
                "capsule '{}' should be connected to an ancestor",
                cap._bone_name
            );
        }
        assert!(
            profile._followers.iter().any(|f| f._bone_name == "root" && f._driver_bone_name == "Body"),
            "ground root should follow Body, got {:?}",
            profile._followers
        );
        assert!(
            profile._followers.iter().any(|f| f._bone_name == "BackFoot.L" && f._driver_bone_name == "BackLowLeg.L"),
            "BackFoot.L should follow BackLowLeg.L, got {:?}",
            profile._followers
        );
    }
}
