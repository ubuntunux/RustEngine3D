use std::collections::HashMap;
use std::rc::Rc;

use nalgebra::{Matrix4, Quaternion, Vector3};
use serde::{Deserialize, Serialize};

use crate::scene::mesh::MeshData;
use crate::scene::transform_object::{SimpleTransform, TransformObjectData};

use crate::constants;
use crate::scene::render_object::AnimationLayer;
use crate::scene::socket::Socket;
use crate::utilities::system::{RcRefCell, ptr_as_ref};
use nalgebra_glm as glm;

pub const INVALID_BONE_INDEX: usize = usize::MAX;

#[derive(Clone, Debug)]
pub struct BoneData {
    pub _name: String,
    pub _transform: TransformObjectData,
    pub _inv_bind_matrix: Matrix4<f32>,
    pub _parent: *mut BoneData,
    pub _children: Vec<*mut BoneData>,
    pub _index: usize,
    pub _depth: u32,
}

#[derive(Clone, Debug)]
pub struct SkeletonData {
    pub _name: String,
    pub _index: usize,
    pub _transform: Matrix4<f32>,
    pub _bone_names: Vec<String>,
    pub _bone_index_map: HashMap<String, usize>,
    pub _bones: Vec<BoneData>,
    pub _hierarchy: Vec<*mut BoneData>,
    pub _rest_local_transforms: Vec<SimpleTransform>,
    pub _rest_root_height: f32,
}

#[derive(Clone, Debug)]
pub struct AnimationRetargetMap {
    pub _target_to_source: Vec<Option<usize>>,
    pub _rest_delta_rotations: Vec<Quaternion<f32>>,
    pub _is_identity: bool,
    pub _root_translation_scale: f32,
}

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
#[serde(default)]
pub struct AnimationNodeCreateInfo {
    pub _name: String,
    pub _combined_inv_bind_matrix: bool,
    pub _target: String,
    pub _times: Vec<f32>,
    pub _locations: Vec<Vector3<f32>>,
    pub _rotations: Vec<Quaternion<f32>>,
    pub _scales: Vec<Vector3<f32>>,
    pub _interpolations: Vec<String>,
    pub _in_tangents: Vec<Vec<f32>>,
    pub _out_tangents: Vec<Vec<f32>>,
}

#[derive(Clone, Debug)]
pub struct AnimationNodeData {
    pub _name: String,
    pub _combined_inv_bind_matrix: bool,
    pub _target: String,
    pub _frame_times: Vec<f32>,
    pub _locations: Vec<Vector3<f32>>,
    pub _rotations: Vec<Quaternion<f32>>,
    pub _scales: Vec<Vector3<f32>>,
    pub _interpolations: Vec<String>,
    pub _in_tangents: Vec<Vec<f32>>,
    pub _out_tangents: Vec<Vec<f32>>,
    pub _bone: *const BoneData,
    pub _frame_count: usize,
}

#[derive(Clone, Debug)]
pub struct AnimationData {
    pub _name: String,
    pub _index: usize,
    pub _skeleton: *const SkeletonData,
    pub _frame_count: usize,
    pub _frame_times: Vec<f32>,
    pub _animation_length: f32,
    pub _nodes: Vec<AnimationNodeData>, // order by bone index
    pub _root_node: *const AnimationNodeData,
}

#[derive(Serialize, Deserialize, Clone, Debug, Default, PartialEq)]
#[serde(default)]
pub struct AnimationLayerData {
    pub _bone_blend_map: HashMap<String, f32>,
}

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
#[serde(default)]
pub struct SkeletonHierarchyTree {
    pub _children: HashMap<String, SkeletonHierarchyTree>,
}

#[derive(Serialize, Deserialize, Clone, Debug, Default, PartialEq)]
#[serde(default)]
pub struct SkeletonDataCreateInfo {
    pub _name: String,
    pub _transform: Matrix4<f32>,
    pub _hierarchy: SkeletonHierarchyTree,     // bone names map as hierarchy
    pub _bone_names: Vec<String>,              // bone name list ordered by index
    pub _inv_bind_matrices: Vec<Matrix4<f32>>, // inverse matrix of bone
}

#[derive(Clone, Debug)]
pub struct BoneAimOverride {
    pub _bone_name: String,
    pub _target_world_pos: Vector3<f32>,
    pub _local_forward: Vector3<f32>,
    pub _weight: f32,
    pub _max_yaw_rad: f32,
    pub _max_pitch_rad: f32,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum BoneOverrideSpace {
    World,
    Model,
    LocalAdditive,
}

#[derive(Clone, Debug)]
pub struct BoneTransformOverride {
    pub _bone_name: String,
    pub _space: BoneOverrideSpace,
    pub _position: Option<Vector3<f32>>,
    pub _rotation: Option<Quaternion<f32>>,
    pub _scale: Option<Vector3<f32>>,
    pub _weight: f32,
}

#[derive(Serialize, Deserialize, Debug, Clone, Default)]
#[serde(default)]
pub struct AnimationBuffer {
    pub _prev_animation_buffer: Vec<Matrix4<f32>>,
    pub _animation_buffer: Vec<Matrix4<f32>>,
    #[serde(skip)]
    pub _bone_model_transforms: Vec<Matrix4<f32>>,
}

#[derive(Clone, Debug)]
pub struct AnimationPlayInfo {
    pub _animation_layer: AnimationLayer,
    pub _is_animation_reset: bool,
    pub _is_animation_start: bool,
    pub _is_animation_end: bool,
    pub _animation_loop: bool,
    pub _animation_blend_ratio: f32,
    pub _animation_blend_time: f32,
    pub _animation_fade_out_ratio: f32,
    pub _animation_fade_out_time: f32,
    pub _animation_elapsed_time: f32,
    pub _animation_speed: f32,
    pub _prev_animation_frame: f32,
    pub _animation_frame: f32,
    pub _prev_animation_play_time: f32,
    pub _animation_play_time: f32,
    pub _animation_end_time: Option<f32>,
    pub _animation_transforms: Vec<SimpleTransform>,
    pub _last_animation_transforms: Vec<SimpleTransform>,
    pub _animation_index: usize,
    pub _animation_mesh: Option<RcRefCell<MeshData>>,
    pub _animation_layers: *const AnimationLayerData,
    pub _target_skeleton: *const SkeletonData,
    pub _retarget: Option<Rc<AnimationRetargetMap>>,
}

#[derive(Serialize, Deserialize, Debug, Clone, Default)]
#[serde(default)]
pub struct AnimationPlayInfoSaveData {
    pub _animation_layer: AnimationLayer,
    pub _is_animation_reset: bool,
    pub _is_animation_start: bool,
    pub _is_animation_end: bool,
    pub _animation_loop: bool,
    pub _animation_blend_ratio: f32,
    pub _animation_blend_time: f32,
    pub _animation_fade_out_ratio: f32,
    pub _animation_fade_out_time: f32,
    pub _animation_elapsed_time: f32,
    pub _animation_speed: f32,
    pub _prev_animation_frame: f32,
    pub _animation_frame: f32,
    pub _prev_animation_play_time: f32,
    pub _animation_play_time: f32,
    pub _animation_end_time: Option<f32>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub _animation_transforms: Vec<SimpleTransform>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub _last_animation_transforms: Vec<SimpleTransform>,
    pub _animation_index: usize,
}

#[derive(Clone, Debug)]
pub struct AnimationPlayArgs {
    pub _animation_speed: f32,
    pub _animation_loop: bool,
    pub _animation_start_time: f32,
    pub _animation_end_time: Option<f32>,
    pub _animation_blend_time: f32,
    pub _animation_fade_out_time: f32,
    pub _force_animation_setting: bool,
    pub _reset_animation_time: bool,
    pub _animation_layers: *const AnimationLayerData,
}

// Implementations
impl Default for AnimationNodeCreateInfo {
    fn default() -> AnimationNodeCreateInfo {
        AnimationNodeCreateInfo {
            _name: String::new(),
            _combined_inv_bind_matrix: constants::COMBINED_INVERSE_BIND_MATRIX,
            _target: String::new(),
            _times: Vec::new(),
            _locations: Vec::new(),
            _rotations: Vec::new(),
            _scales: Vec::new(),
            _interpolations: Vec::new(),
            _in_tangents: Vec::new(),
            _out_tangents: Vec::new(),
        }
    }
}

impl Default for SkeletonHierarchyTree {
    fn default() -> SkeletonHierarchyTree {
        SkeletonHierarchyTree {
            _children: HashMap::new(),
        }
    }
}

impl BoneData {
    pub fn create_bone(name: &String, index: usize, depth: u32, inv_bind_matrix: &Matrix4<f32>) -> BoneData {
        BoneData {
            _name: name.clone(),
            _transform: TransformObjectData::create_transform_object_data(),
            _inv_bind_matrix: inv_bind_matrix.clone() as Matrix4<f32>,
            _parent: std::ptr::null_mut(),
            _children: Vec::new(),
            _index: index,
            _depth: depth,
        }
    }

    pub fn set_parent(&mut self, parent_bone: *mut BoneData) {
        self._parent = parent_bone;
    }

    pub fn add_child(&mut self, child_bone: *mut BoneData) {
        unsafe {
            (*child_bone).set_parent(self);
            self._children.push(child_bone)
        }
    }
}

impl SkeletonData {
    pub fn create_skeleton_data(index: usize, skeleton_data_create_info: &SkeletonDataCreateInfo) -> SkeletonData {
        let mut skeleton_data = SkeletonData {
            _name: skeleton_data_create_info._name.clone(),
            _index: index,
            _transform: skeleton_data_create_info._transform.clone_owned(),
            _bone_names: skeleton_data_create_info._bone_names.clone(),
            _bone_index_map: HashMap::new(),
            _bones: skeleton_data_create_info
                ._bone_names
                .iter()
                .enumerate()
                .map(|(bone_index, bone_name)| BoneData::create_bone(bone_name, bone_index, 0, &Matrix4::identity()))
                .collect(),
            _hierarchy: Vec::new(),
            _rest_local_transforms: Vec::new(),
            _rest_root_height: 1.0,
        };

        for (bone_index, bone_name) in skeleton_data_create_info._bone_names.iter().enumerate() {
            skeleton_data._bone_index_map.insert(bone_name.clone(), bone_index);
        }

        skeleton_data.build_bone(
            &skeleton_data_create_info._hierarchy,
            &skeleton_data_create_info._inv_bind_matrices,
            std::ptr::null_mut(),
            0,
        );
        skeleton_data.compute_rest_local_transforms();
        skeleton_data
    }

    pub fn compute_rest_local_transforms(&mut self) {
        let bone_count = self._bones.len();
        let rest_models: Vec<Matrix4<f32>> =
            self._bones.iter().map(|b| b._inv_bind_matrix.try_inverse().unwrap_or_else(Matrix4::identity)).collect();
        let inv_skel_transform = self._transform.try_inverse().unwrap_or_else(Matrix4::identity);

        self._rest_local_transforms = Vec::with_capacity(bone_count);
        let mut root_height: Option<f32> = None;

        for (i, bone) in self._bones.iter().enumerate() {
            let local_mat = if bone._parent.is_null() {
                if root_height.is_none() {
                    let h = rest_models[i][(1, 3)];
                    root_height = Some(if h > 1e-4 { h } else { 1.0 });
                }
                inv_skel_transform * rest_models[i]
            } else {
                let parent_idx = ptr_as_ref(bone._parent)._index;
                let inv_parent_model = rest_models[parent_idx].try_inverse().unwrap_or_else(Matrix4::identity);
                inv_parent_model * rest_models[i]
            };
            self._rest_local_transforms.push(animation_transform_from_matrix(&local_mat));
        }

        self._rest_root_height = root_height.unwrap_or(1.0);
    }

    pub fn build_bone(
        &mut self,
        hierarchy: &SkeletonHierarchyTree,
        inv_bind_matrices: &Vec<Matrix4<f32>>,
        parent_bone: *mut BoneData,
        depth: u32,
    ) {
        for (bone_name, child_hierarchy) in hierarchy._children.iter() {
            if let Some(index) = self._bone_names.iter().position(|key| key == bone_name) {
                self._bones[index] = BoneData::create_bone(bone_name, index, depth, &inv_bind_matrices[index]);
                let bone: *mut BoneData = &mut self._bones[index];
                if parent_bone.is_null() {
                    // add root
                    self._hierarchy.push(bone);
                } else {
                    unsafe {
                        (*parent_bone).add_child(bone);
                    }
                }
                // recursive build bone
                self.build_bone(child_hierarchy, inv_bind_matrices, bone, depth + 1);
            }
        }
    }
}

impl AnimationData {
    pub fn create_animation_data(
        name: &String,
        index: usize,
        skeleton: *const SkeletonData,
        animation_node_create_infos: &Vec<AnimationNodeCreateInfo>,
    ) -> AnimationData {
        let mut animation_data = AnimationData {
            _name: name.clone(),
            _index: index,
            _skeleton: skeleton,
            _frame_count: 0,
            _frame_times: Vec::new(),
            _animation_length: 0.0,
            _nodes: Vec::new(), // order by bone index
            _root_node: std::ptr::null(),
        };

        unsafe {
            for (i, animation_node_create_info) in animation_node_create_infos.iter().enumerate() {
                let animation_node = AnimationNodeData::create_animation_node_data(
                    &(&*animation_data._skeleton)._bones[i],
                    animation_node_create_info,
                );
                let frame_count = animation_node._frame_times.len();
                if animation_data._frame_count < frame_count {
                    animation_data._frame_count = frame_count;
                    animation_data._frame_times = animation_node._frame_times.clone();
                }
                animation_data._nodes.push(animation_node);
            }
        }

        if false == animation_data._nodes.is_empty() {
            animation_data._root_node = &animation_data._nodes[0];
        }

        for frame_time in animation_data._frame_times.iter() {
            animation_data._animation_length = animation_data._animation_length.max(*frame_time);
        }

        animation_data
    }

    pub fn get_bone_count(&self) -> usize {
        self._nodes.len()
    }

    pub fn get_time_to_frame(&self, current_frame: f32, current_time: f32) -> f32 {
        if 1 < self._frame_count {
            let last_index = self._frame_count - 1;
            if current_time <= self._frame_times[0] {
                return 0.0;
            }
            if self._frame_times[last_index] <= current_time {
                return last_index as f32;
            }

            let mut frame = (current_frame as usize) % last_index;
            let mut iterations = 0;
            while iterations < last_index {
                if self._frame_times[frame] <= current_time && current_time <= self._frame_times[frame + 1] {
                    break;
                }
                frame = (frame + 1) % last_index;
                iterations += 1;
            }

            let frame_time = self._frame_times[frame];
            let next_frame_time = self._frame_times[frame + 1];
            let delta = next_frame_time - frame_time;
            let ratio = if delta > 0.0 {
                (current_time - frame_time) / delta
            } else {
                0.0
            };
            return frame as f32 + ratio;
        }
        0.0
    }
}

impl AnimationNodeData {
    pub fn create_animation_node_data(
        bone: *const BoneData,
        animation_node_create_info: &AnimationNodeCreateInfo,
    ) -> AnimationNodeData {
        AnimationNodeData {
            _name: animation_node_create_info._name.clone(),
            _combined_inv_bind_matrix: animation_node_create_info._combined_inv_bind_matrix,
            _target: animation_node_create_info._target.clone(), // bone name
            _frame_times: animation_node_create_info._times.clone(),
            _locations: animation_node_create_info._locations.clone(),
            _rotations: animation_node_create_info._rotations.clone(),
            _scales: animation_node_create_info._scales.clone(),
            _interpolations: animation_node_create_info._interpolations.clone(),
            _in_tangents: animation_node_create_info._in_tangents.clone(),
            _out_tangents: animation_node_create_info._out_tangents.clone(),
            _bone: bone,
            _frame_count: animation_node_create_info._times.len(),
        }
    }

    pub fn calc_animation_transform(&self, frame: f32) -> SimpleTransform {
        if (frame as usize) < self._frame_count {
            let rate = frame.fract();
            let frame: usize = (frame as usize) % self._frame_count;
            let next_frame: usize = (frame + 1) % self._frame_count;
            if frame < self._frame_count {
                return SimpleTransform {
                    _position: glm::lerp(&self._locations[frame], &self._locations[next_frame], rate),
                    _rotation: glm::quat_slerp(&self._rotations[frame], &self._rotations[next_frame], rate),
                    _scale: glm::lerp(&self._scales[frame], &self._scales[next_frame], rate),
                };
            }
        }
        SimpleTransform::default()
    }
}

pub fn compute_clamped_bone_aim_delta_quaternion(
    desired_dir_local: &Vector3<f32>,
    local_forward: &Vector3<f32>,
    weight: f32,
    max_yaw_rad: f32,
    max_pitch_rad: f32,
) -> Quaternion<f32> {
    let w = weight.clamp(0.0, 1.0);
    if w <= 1e-5 {
        return Quaternion::new(1.0, 0.0, 0.0, 0.0);
    }
    let dir_norm = desired_dir_local.norm();
    if dir_norm <= 1e-6 {
        return Quaternion::new(1.0, 0.0, 0.0, 0.0);
    }
    let d = desired_dir_local / dir_norm;
    let fwd_sign = if local_forward.z < 0.0 { -1.0_f32 } else { 1.0_f32 };
    let fwd_comp = d.z * fwd_sign;
    let horiz = (d.x * d.x + fwd_comp * fwd_comp).sqrt();

    let raw_yaw = (fwd_sign * d.x).atan2(fwd_comp);
    let raw_pitch = (-fwd_sign * d.y).atan2(horiz.max(1e-6));

    // Smoothly attenuate bone aim in the back hemisphere so targets crossing behind the head
    // never snap across the atan2 ±π branch cut.
    const BACK_FADE_START_RAD: f32 = 95.0_f32.to_radians();
    const BACK_FADE_END_RAD: f32 = 135.0_f32.to_radians();
    let abs_yaw = raw_yaw.abs();
    let back_fade = if abs_yaw <= BACK_FADE_START_RAD {
        1.0
    } else if abs_yaw >= BACK_FADE_END_RAD {
        0.0
    } else {
        let t = (BACK_FADE_END_RAD - abs_yaw) / (BACK_FADE_END_RAD - BACK_FADE_START_RAD);
        t * t * (3.0 - 2.0 * t)
    };
    let eff_w = w * back_fade;
    if eff_w <= 1e-5 {
        return Quaternion::new(1.0, 0.0, 0.0, 0.0);
    }

    let yaw = raw_yaw.clamp(-max_yaw_rad.abs(), max_yaw_rad.abs()) * eff_w;
    let pitch = raw_pitch.clamp(-max_pitch_rad.abs(), max_pitch_rad.abs()) * eff_w;

    let q_yaw = nalgebra::UnitQuaternion::from_axis_angle(&Vector3::y_axis(), yaw);
    let q_pitch = nalgebra::UnitQuaternion::from_axis_angle(&Vector3::x_axis(), pitch);
    (q_yaw * q_pitch).into_inner()
}

fn normalize_quat(q: Quaternion<f32>) -> Quaternion<f32> {
    if q.norm_squared() > 1e-12 {
        q.normalize()
    } else {
        Quaternion::new(1.0, 0.0, 0.0, 0.0)
    }
}

impl AnimationRetargetMap {
    pub fn build(target: &SkeletonData, source: &SkeletonData) -> Self {
        let target_to_source: Vec<Option<usize>> =
            target._bone_names.iter().map(|name| source._bone_index_map.get(name).copied()).collect();

        let root_translation_scale = (target._rest_root_height / source._rest_root_height.max(1e-4)).clamp(0.25, 4.0);

        let same_order = target._bone_names == source._bone_names
            && target._rest_local_transforms.len() == target._bone_names.len()
            && source._rest_local_transforms.len() == source._bone_names.len();

        let is_identity = same_order
            && target._rest_local_transforms.iter().zip(source._rest_local_transforms.iter()).all(|(t_tf, s_tf)| {
                let pos_diff = (t_tf._position - s_tf._position).norm();
                let qt = normalize_quat(t_tf._rotation);
                let qs = normalize_quat(s_tf._rotation);
                let rot_diff = (qt - qs).norm().min((qt + qs).norm());
                pos_diff <= 1e-4 && rot_diff <= 1e-4
            });

        let rest_delta_rotations: Vec<Quaternion<f32>> = target_to_source
            .iter()
            .enumerate()
            .map(|(t, src_opt)| {
                if let Some(s) = src_opt
                    && let (Some(t_tf), Some(s_tf)) = (
                        target._rest_local_transforms.get(t),
                        source._rest_local_transforms.get(*s),
                    )
                {
                    let qt_rest = normalize_quat(t_tf._rotation);
                    let qs_rest_inv = normalize_quat(s_tf._rotation).conjugate();
                    normalize_quat(qt_rest * qs_rest_inv)
                } else {
                    Quaternion::new(1.0, 0.0, 0.0, 0.0)
                }
            })
            .collect();

        Self {
            _target_to_source: target_to_source,
            _rest_delta_rotations: rest_delta_rotations,
            _is_identity: is_identity,
            _root_translation_scale: root_translation_scale,
        }
    }
}

impl AnimationBuffer {
    pub fn create_animation_buffer(bone_count: usize) -> AnimationBuffer {
        AnimationBuffer {
            _animation_buffer: vec![Matrix4::identity(); bone_count],
            _prev_animation_buffer: vec![Matrix4::identity(); bone_count],
            _bone_model_transforms: vec![Matrix4::identity(); bone_count],
        }
    }

    pub fn swap_animation_buffer(&mut self) {
        std::mem::swap(&mut self._prev_animation_buffer, &mut self._animation_buffer);
    }

    pub fn update_animation_buffer(
        &mut self,
        animation_play_info: &AnimationPlayInfo,
        sockets: &mut HashMap<String, RcRefCell<Socket>>,
    ) {
        if !animation_play_info.is_valid() {
            return;
        }
        if self._bone_model_transforms.len() != self._animation_buffer.len() {
            self._bone_model_transforms.resize(self._animation_buffer.len(), Matrix4::identity());
        }
        let animation_transforms: &Vec<SimpleTransform> = &animation_play_info._animation_transforms;
        let animation_data_list: &Vec<AnimationData> =
            &animation_play_info._animation_mesh.as_ref().unwrap().borrow()._animation_data_list;
        let animation_data: &AnimationData = &animation_data_list[animation_play_info._animation_index];
        let skeleton = ptr_as_ref(animation_play_info.effective_skeleton(animation_data._skeleton));
        for bone_data in skeleton._hierarchy.iter() {
            let bone = ptr_as_ref(*bone_data);
            let bone_index: usize = bone._index;
            let transform = skeleton._transform * animation_transforms[bone_index].to_matrix();
            self._bone_model_transforms[bone_index] = transform;
            self._animation_buffer[bone_index] = if constants::COMBINED_INVERSE_BIND_MATRIX {
                animation_transforms[bone_index].to_matrix()
            } else {
                transform * bone._inv_bind_matrix
            };
            self.update_hierarchical_animation_transform(*bone_data, &transform, animation_transforms, sockets);

            // update sockets
            for (_socket_name, socket) in sockets.iter_mut() {
                let mut socket_borrowed = socket.borrow_mut();
                let socket_bone_index = socket_borrowed._socket_data.borrow()._parent_bone_index;
                if socket_bone_index == bone_index {
                    socket_borrowed._transform = transform.clone();
                }
            }
        }
    }

    pub fn update_hierarchical_animation_transform(
        &mut self,
        parent_bone: *const BoneData,
        parent_matrix: *const Matrix4<f32>,
        animation_transforms: &[SimpleTransform],
        sockets: &mut HashMap<String, RcRefCell<Socket>>,
    ) {
        for bone_data in ptr_as_ref(parent_bone)._children.iter() {
            let bone = ptr_as_ref(*bone_data);
            let bone_index: usize = bone._index;
            let transform = ptr_as_ref(parent_matrix) * animation_transforms[bone_index].to_matrix();
            self._bone_model_transforms[bone_index] = transform;
            self._animation_buffer[bone_index] = if constants::COMBINED_INVERSE_BIND_MATRIX {
                animation_transforms[bone_index].to_matrix()
            } else {
                transform * bone._inv_bind_matrix
            };
            self.update_hierarchical_animation_transform(*bone_data, &transform, animation_transforms, sockets);

            // update sockets
            for (_socket_name, socket) in sockets.iter_mut() {
                let mut socket_borrowed = socket.borrow_mut();
                let socket_bone_index = socket_borrowed._socket_data.borrow()._parent_bone_index;
                if socket_bone_index == bone_index {
                    socket_borrowed._transform = transform.clone();
                }
            }
        }
    }

    pub fn apply_bone_overrides(
        &mut self,
        animation_play_info: &AnimationPlayInfo,
        object_world_transform: &Matrix4<f32>,
        aim_overrides: &[BoneAimOverride],
        transform_overrides: &[BoneTransformOverride],
        sockets: &mut HashMap<String, RcRefCell<Socket>>,
    ) {
        if (aim_overrides.is_empty() && transform_overrides.is_empty()) || !animation_play_info.is_valid() {
            return;
        }
        // Share one scratch pose across aim + transform overrides so ancestor transform overrides
        // preserve descendant aim rotations while `_animation_transforms` remains pure keyframe data.
        let mut working_transforms = animation_play_info._animation_transforms.clone();
        if !aim_overrides.is_empty() {
            self.apply_bone_aim_overrides_with_working(
                animation_play_info,
                object_world_transform,
                aim_overrides,
                &mut working_transforms,
                sockets,
            );
        }
        if !transform_overrides.is_empty() {
            self.apply_bone_transform_overrides_with_working(
                animation_play_info,
                object_world_transform,
                transform_overrides,
                &mut working_transforms,
                sockets,
            );
        }
    }

    pub fn apply_bone_aim_overrides(
        &mut self,
        animation_play_info: &mut AnimationPlayInfo,
        object_world_transform: &Matrix4<f32>,
        overrides: &[BoneAimOverride],
        sockets: &mut HashMap<String, RcRefCell<Socket>>,
    ) {
        if overrides.is_empty() || !animation_play_info.is_valid() {
            return;
        }
        let mut working_transforms = animation_play_info._animation_transforms.clone();
        self.apply_bone_aim_overrides_with_working(
            animation_play_info,
            object_world_transform,
            overrides,
            &mut working_transforms,
            sockets,
        );
    }

    fn apply_bone_aim_overrides_with_working(
        &mut self,
        animation_play_info: &AnimationPlayInfo,
        object_world_transform: &Matrix4<f32>,
        overrides: &[BoneAimOverride],
        working_transforms: &mut [SimpleTransform],
        sockets: &mut HashMap<String, RcRefCell<Socket>>,
    ) {
        let Some(anim_mesh_rc) = animation_play_info._animation_mesh.as_ref() else {
            return;
        };
        let anim_mesh = anim_mesh_rc.borrow();
        let Some(animation_data) = anim_mesh._animation_data_list.get(animation_play_info._animation_index) else {
            return;
        };
        let skeleton = ptr_as_ref(animation_play_info.effective_skeleton(animation_data._skeleton));
        if self._bone_model_transforms.len() != self._animation_buffer.len() {
            return;
        }

        // Resolve parent bones before child bones so child world transforms include parent aim bends.
        let mut ordered: Vec<(u32, usize, usize)> = overrides
            .iter()
            .enumerate()
            .filter_map(|(ov_idx, ov)| {
                if ov._weight <= 1e-4 {
                    return None;
                }
                let &bone_idx = skeleton._bone_index_map.get(&ov._bone_name)?;
                let depth = skeleton._bones.get(bone_idx)?._depth;
                Some((depth, bone_idx, ov_idx))
            })
            .collect();
        ordered.sort_by_key(|&(depth, _, _)| depth);

        for (_, bone_index, ov_idx) in ordered {
            if bone_index >= self._bone_model_transforms.len() || bone_index >= working_transforms.len() {
                continue;
            }
            let ov = &overrides[ov_idx];
            let bone_world = object_world_transform * self._bone_model_transforms[bone_index];
            let bone_pos = Vector3::new(bone_world[(0, 3)], bone_world[(1, 3)], bone_world[(2, 3)]);
            let to_target = ov._target_world_pos - bone_pos;
            if to_target.norm_squared() <= 1e-6 {
                continue;
            }
            let x_col = bone_world.fixed_view::<3, 1>(0, 0).into_owned();
            let y_col = bone_world.fixed_view::<3, 1>(0, 1).into_owned();
            let z_col = bone_world.fixed_view::<3, 1>(0, 2).into_owned();
            if x_col.norm_squared() <= 1e-8 || y_col.norm_squared() <= 1e-8 || z_col.norm_squared() <= 1e-8 {
                continue;
            }
            let x_axis = x_col.normalize();
            let y_axis = y_col.normalize();
            let z_axis = z_col.normalize();
            let d_world = to_target.normalize();
            let d_local = Vector3::new(d_world.dot(&x_axis), d_world.dot(&y_axis), d_world.dot(&z_axis));

            let q_delta = compute_clamped_bone_aim_delta_quaternion(
                &d_local,
                &ov._local_forward,
                ov._weight,
                ov._max_yaw_rad,
                ov._max_pitch_rad,
            );

            let local_tf = &mut working_transforms[bone_index];
            let updated_q = local_tf._rotation * q_delta;
            if updated_q.norm_squared() > 1e-8 {
                local_tf._rotation = updated_q.normalize();
            }

            let bone_data = &skeleton._bones[bone_index];
            let parent_model = if bone_data._parent.is_null() {
                skeleton._transform
            } else {
                let parent_idx = ptr_as_ref(bone_data._parent)._index;
                self._bone_model_transforms[parent_idx]
            };
            let local_mat = working_transforms[bone_index].to_matrix();
            let new_model = parent_model * local_mat;
            self._bone_model_transforms[bone_index] = new_model;
            self._animation_buffer[bone_index] = if constants::COMBINED_INVERSE_BIND_MATRIX {
                local_mat
            } else {
                new_model * bone_data._inv_bind_matrix
            };

            for (_socket_name, socket) in sockets.iter_mut() {
                let mut socket_borrowed = socket.borrow_mut();
                let socket_bone_index = socket_borrowed._socket_data.borrow()._parent_bone_index;
                if socket_bone_index == bone_index {
                    socket_borrowed._transform = new_model;
                }
            }

            self.update_hierarchical_animation_transform(
                bone_data as *const BoneData,
                &new_model,
                working_transforms,
                sockets,
            );
        }
    }

    pub fn apply_bone_transform_overrides(
        &mut self,
        animation_play_info: &AnimationPlayInfo,
        object_world_transform: &Matrix4<f32>,
        overrides: &[BoneTransformOverride],
        sockets: &mut HashMap<String, RcRefCell<Socket>>,
    ) {
        if overrides.is_empty() || !animation_play_info.is_valid() {
            return;
        }
        let mut working_transforms = animation_play_info._animation_transforms.clone();
        self.apply_bone_transform_overrides_with_working(
            animation_play_info,
            object_world_transform,
            overrides,
            &mut working_transforms,
            sockets,
        );
    }

    fn apply_bone_transform_overrides_with_working(
        &mut self,
        animation_play_info: &AnimationPlayInfo,
        object_world_transform: &Matrix4<f32>,
        overrides: &[BoneTransformOverride],
        working_transforms: &mut [SimpleTransform],
        sockets: &mut HashMap<String, RcRefCell<Socket>>,
    ) {
        let Some(anim_mesh_rc) = animation_play_info._animation_mesh.as_ref() else {
            return;
        };
        let anim_mesh = anim_mesh_rc.borrow();
        let Some(animation_data) = anim_mesh._animation_data_list.get(animation_play_info._animation_index) else {
            return;
        };
        let skeleton = ptr_as_ref(animation_play_info.effective_skeleton(animation_data._skeleton));
        if self._bone_model_transforms.len() != self._animation_buffer.len() {
            return;
        }

        // Resolve parent bones before child bones so child transforms observe updated parents.
        let mut ordered: Vec<(u32, usize, usize)> = overrides
            .iter()
            .enumerate()
            .filter_map(|(ov_idx, ov)| {
                if ov._weight <= 1e-4 {
                    return None;
                }
                let &bone_idx = skeleton._bone_index_map.get(&ov._bone_name)?;
                let depth = skeleton._bones.get(bone_idx)?._depth;
                Some((depth, bone_idx, ov_idx))
            })
            .collect();
        ordered.sort_by_key(|&(depth, _, _)| depth);

        let inv_object_world = object_world_transform.try_inverse();

        for (_, bone_index, ov_idx) in ordered {
            if bone_index >= self._bone_model_transforms.len() || bone_index >= working_transforms.len() {
                continue;
            }
            let ov = &overrides[ov_idx];
            let weight = ov._weight.clamp(0.0, 1.0);
            let bone_data = &skeleton._bones[bone_index];
            let parent_model = if bone_data._parent.is_null() {
                skeleton._transform
            } else {
                let parent_idx = ptr_as_ref(bone_data._parent)._index;
                self._bone_model_transforms[parent_idx]
            };

            let (new_model, local_mat) = match ov._space {
                BoneOverrideSpace::LocalAdditive => {
                    let local_tf = &mut working_transforms[bone_index];
                    if let Some(dp) = ov._position {
                        local_tf._position += dp * weight;
                    }
                    if let Some(dq) = ov._rotation {
                        let q_norm = if dq.norm_squared() > 1e-8 {
                            dq.normalize()
                        } else {
                            Quaternion::new(1.0, 0.0, 0.0, 0.0)
                        };
                        let q_blend = glm::quat_slerp(&Quaternion::new(1.0, 0.0, 0.0, 0.0), &q_norm, weight);
                        let updated_q = local_tf._rotation * q_blend;
                        if updated_q.norm_squared() > 1e-8 {
                            local_tf._rotation = updated_q.normalize();
                        }
                    }
                    if let Some(ds) = ov._scale {
                        let target_scale = local_tf._scale.component_mul(&ds);
                        local_tf._scale = glm::lerp(&local_tf._scale, &target_scale, weight);
                    }
                    let lm = local_tf.to_matrix();
                    (parent_model * lm, lm)
                }
                BoneOverrideSpace::Model => {
                    let cur_model = self._bone_model_transforms[bone_index];
                    let nm = blend_matrix_override(&cur_model, ov._position, ov._rotation, ov._scale, weight);
                    let lm = parent_model.try_inverse().map(|inv| inv * nm).unwrap_or(nm);
                    working_transforms[bone_index] = animation_transform_from_matrix(&lm);
                    (nm, lm)
                }
                BoneOverrideSpace::World => {
                    let Some(inv_world) = inv_object_world else {
                        continue;
                    };
                    let cur_world = object_world_transform * self._bone_model_transforms[bone_index];
                    let target_world = blend_matrix_override(&cur_world, ov._position, ov._rotation, ov._scale, weight);
                    let nm = inv_world * target_world;
                    let lm = parent_model.try_inverse().map(|inv| inv * nm).unwrap_or(nm);
                    working_transforms[bone_index] = animation_transform_from_matrix(&lm);
                    (nm, lm)
                }
            };

            self._bone_model_transforms[bone_index] = new_model;
            self._animation_buffer[bone_index] = if constants::COMBINED_INVERSE_BIND_MATRIX {
                local_mat
            } else {
                new_model * bone_data._inv_bind_matrix
            };

            for (_socket_name, socket) in sockets.iter_mut() {
                let mut socket_borrowed = socket.borrow_mut();
                let socket_bone_index = socket_borrowed._socket_data.borrow()._parent_bone_index;
                if socket_bone_index == bone_index {
                    socket_borrowed._transform = new_model;
                }
            }

            self.update_hierarchical_animation_transform(
                bone_data as *const BoneData,
                &new_model,
                working_transforms,
                sockets,
            );
        }
    }
}

fn animation_transform_from_matrix(m: &Matrix4<f32>) -> SimpleTransform {
    use crate::utilities::math;
    SimpleTransform {
        _position: math::extract_location(m),
        _rotation: math::extract_quaternion(m),
        _scale: math::extract_scale(m),
    }
}

fn blend_matrix_override(
    current: &Matrix4<f32>,
    target_pos: Option<Vector3<f32>>,
    target_rot: Option<Quaternion<f32>>,
    target_scale: Option<Vector3<f32>>,
    weight: f32,
) -> Matrix4<f32> {
    use crate::utilities::math;
    let cur_pos = math::extract_location(current);
    let cur_scale = math::extract_scale(current);
    let cur_rot = math::extract_quaternion(current);

    let pos = match target_pos {
        Some(tp) => glm::lerp(&cur_pos, &tp, weight),
        None => cur_pos,
    };
    let rot = match target_rot {
        Some(tr) => {
            let tr_norm = if tr.norm_squared() > 1e-8 {
                tr.normalize()
            } else {
                cur_rot
            };
            let blended = glm::quat_slerp(&cur_rot, &tr_norm, weight);
            if blended.norm_squared() > 1e-8 {
                blended.normalize()
            } else {
                cur_rot
            }
        }
        None => cur_rot,
    };
    let scale = match target_scale {
        Some(ts) => glm::lerp(&cur_scale, &ts, weight),
        None => cur_scale,
    };

    math::combinate_matrix(&pos, &math::quaternion_to_matrix(&rot), &scale)
}

impl Default for AnimationPlayInfo {
    fn default() -> AnimationPlayInfo {
        AnimationPlayInfo {
            _animation_layer: AnimationLayer::BaseLayer,
            _animation_loop: true,
            _animation_blend_ratio: 0.0,
            _animation_blend_time: 0.1,
            _animation_fade_out_ratio: 1.0,
            _animation_fade_out_time: 0.0,
            _animation_elapsed_time: 0.0,
            _animation_speed: 1.0,
            _prev_animation_frame: 0.0,
            _animation_frame: 0.0,
            _prev_animation_play_time: 0.0,
            _animation_play_time: 0.0,
            _animation_end_time: None,
            _is_animation_reset: false,
            _is_animation_start: false,
            _is_animation_end: false,
            _animation_transforms: Vec::new(),
            _last_animation_transforms: Vec::new(),
            _animation_index: 0,
            _animation_mesh: None,
            _animation_layers: std::ptr::null(),
            _target_skeleton: std::ptr::null(),
            _retarget: None,
        }
    }
}

impl AnimationPlayInfo {
    pub fn create_animation_play_info(
        animation_layer: AnimationLayer,
        mesh_data: Option<RcRefCell<MeshData>>,
        target_skeleton: *const SkeletonData,
        bone_count: usize,
    ) -> AnimationPlayInfo {
        AnimationPlayInfo {
            _animation_layer: animation_layer,
            _animation_transforms: vec![SimpleTransform::default(); bone_count],
            _last_animation_transforms: vec![SimpleTransform::default(); bone_count],
            _animation_mesh: mesh_data,
            _target_skeleton: target_skeleton,
            ..Default::default()
        }
    }

    pub fn effective_skeleton(&self, fallback: *const SkeletonData) -> *const SkeletonData {
        if !self._target_skeleton.is_null() {
            self._target_skeleton
        } else {
            fallback
        }
    }

    pub fn evaluate_into(&mut self) {
        let Some(anim_mesh_rc) = self._animation_mesh.as_ref() else {
            return;
        };
        let anim_mesh = anim_mesh_rc.borrow();
        let Some(animation_data) = anim_mesh._animation_data_list.get(self._animation_index) else {
            return;
        };

        if let Some(retarget) = self._retarget.as_ref()
            && !self._target_skeleton.is_null()
        {
            let target_skel = ptr_as_ref(self._target_skeleton);
            let source_skel = ptr_as_ref(animation_data._skeleton);
            for t in 0..target_skel._bones.len() {
                let t_rest = target_skel._rest_local_transforms.get(t).cloned().unwrap_or_default();
                let out_tf = if let Some(Some(s)) = retarget._target_to_source.get(t).copied() {
                    if let Some(bone_node) = animation_data._nodes.get(s) {
                        let s_anim = bone_node.calc_animation_transform(self._animation_frame);
                        let s_rest = source_skel._rest_local_transforms.get(s).cloned().unwrap_or_default();
                        let qs_anim = normalize_quat(s_anim._rotation);
                        let rest_delta = retarget
                            ._rest_delta_rotations
                            .get(t)
                            .copied()
                            .unwrap_or_else(|| Quaternion::new(1.0, 0.0, 0.0, 0.0));
                        let rot = normalize_quat(rest_delta * qs_anim);
                        let pos = if target_skel._bones[t]._parent.is_null() {
                            t_rest._position + (s_anim._position - s_rest._position) * retarget._root_translation_scale
                        } else {
                            t_rest._position
                        };
                        SimpleTransform {
                            _position: pos,
                            _rotation: rot,
                            _scale: s_anim._scale,
                        }
                    } else {
                        t_rest
                    }
                } else {
                    t_rest
                };
                if t < self._animation_transforms.len() {
                    self._animation_transforms[t] = out_tf;
                }
            }
        } else {
            for bone_node in animation_data._nodes.iter() {
                let bone_index = ptr_as_ref(bone_node._bone)._index;
                if bone_index < self._animation_transforms.len() {
                    self._animation_transforms[bone_index] = bone_node.calc_animation_transform(self._animation_frame);
                }
            }
        }
    }

    pub fn is_valid(&self) -> bool {
        self._animation_mesh.is_some()
    }

    pub fn get_animation_length(&self) -> f32 {
        if self._animation_mesh.is_none() {
            return 0.0;
        }

        let animation_data_list: &Vec<AnimationData> =
            &self._animation_mesh.as_ref().unwrap().borrow()._animation_data_list;
        animation_data_list[self._animation_index]._animation_length
    }

    pub fn get_animation_frame_count(&self) -> usize {
        let animation_data_list: &Vec<AnimationData> =
            &self._animation_mesh.as_ref().unwrap().borrow()._animation_data_list;
        animation_data_list[self._animation_index]._frame_count
    }

    pub fn check_animation_event_time(&self, event_time: f32) -> bool {
        if self._prev_animation_play_time <= event_time && event_time < self._animation_play_time {
            return true;
        } else if self._is_animation_end && self._animation_play_time <= event_time {
            // unreachable event time
            return true;
        }
        false
    }

    pub fn update_animation_frame_time(&mut self, delta_time: f32) -> bool {
        let anim_delta_time: f32 = self._animation_speed * delta_time;
        self._prev_animation_frame = self._animation_frame;
        self._prev_animation_play_time = self._animation_play_time;

        if self._is_animation_reset {
            self._is_animation_reset = false;
            self._is_animation_start = true;
        } else {
            self._is_animation_start = false;
        }

        let animation_data_list: &Vec<AnimationData> =
            &self._animation_mesh.as_ref().unwrap().borrow()._animation_data_list;
        let animation_data = &animation_data_list[self._animation_index];

        // update animation time
        if 1 < animation_data._frame_count {
            self._animation_play_time += anim_delta_time;
            let mut animation_end_time = animation_data._animation_length;
            if let Some(custom_end_time) = self._animation_end_time {
                if custom_end_time < animation_end_time {
                    animation_end_time = custom_end_time;
                }
            }

            if self._animation_loop {
                if animation_end_time < self._animation_play_time {
                    self._animation_play_time = self._animation_play_time % animation_end_time;
                }
            } else {
                if animation_end_time <= self._animation_play_time {
                    self._animation_play_time = animation_end_time;
                    self._is_animation_end = true;
                }
            }

            self._animation_frame = animation_data.get_time_to_frame(self._animation_frame, self._animation_play_time);

            if 0.0 == self._animation_blend_time {
                self._animation_blend_ratio = 1.0;
            } else {
                self._animation_blend_ratio = 1f32.min(self._animation_elapsed_time / self._animation_blend_time);
            }

            if self._animation_loop || 0.0 == self._animation_fade_out_time {
                self._animation_fade_out_ratio = 1.0;
            } else {
                self._animation_fade_out_ratio = 1f32
                    .min(0f32.max((animation_end_time - self._animation_play_time) / self._animation_fade_out_time));
            }
        } else {
            self._animation_frame = 0.0;
        }
        self._animation_elapsed_time += anim_delta_time;

        // update animation buffers
        if self._prev_animation_frame != self._animation_frame {
            return true;
        }

        false
    }

    pub fn combine_additive_animation(&mut self, additive_animation_play_info: &AnimationPlayInfo) {
        if !self.is_valid() || !additive_animation_play_info.is_valid() {
            return;
        }
        let mesh_data = self._animation_mesh.as_ref().unwrap().borrow();
        let fallback_skel = &mesh_data._skeleton_data_list[self._animation_index] as *const SkeletonData;
        let skeleton_data = ptr_as_ref(self.effective_skeleton(fallback_skel));
        let is_empty_layer = additive_animation_play_info._animation_layers.is_null()
            || ptr_as_ref(additive_animation_play_info._animation_layers)._bone_blend_map.is_empty();

        if is_empty_layer {
            for (bone_index, additive_animation_transform) in
                additive_animation_play_info._animation_transforms.iter().enumerate()
            {
                if bone_index < self._animation_transforms.len() {
                    self._animation_transforms[bone_index] = self._animation_transforms[bone_index].lerp(
                        additive_animation_transform,
                        additive_animation_play_info._animation_fade_out_ratio,
                    );
                }
            }
        } else {
            for (bone_name, blend_ratio) in
                ptr_as_ref(additive_animation_play_info._animation_layers)._bone_blend_map.iter()
            {
                if 0.0 < *blend_ratio {
                    if let Some(bone_index) = skeleton_data._bone_index_map.get(bone_name) {
                        if *bone_index < additive_animation_play_info._animation_transforms.len()
                            && *bone_index < self._animation_transforms.len()
                        {
                            let additive_animation_transform =
                                &additive_animation_play_info._animation_transforms[*bone_index];
                            self._animation_transforms[*bone_index] = self._animation_transforms[*bone_index].lerp(
                                additive_animation_transform,
                                *blend_ratio * additive_animation_play_info._animation_fade_out_ratio,
                            );
                        }
                    }
                }
            }
        }
    }

    pub fn rebuild_retarget_map(&mut self) {
        self._retarget = if let (Some(target_skel), Some(anim_mesh_rc)) =
            (unsafe { self._target_skeleton.as_ref() }, self._animation_mesh.as_ref())
        {
            let anim_mesh = anim_mesh_rc.borrow();
            if let Some(source_skel) = anim_mesh._skeleton_data_list.get(self._animation_index) {
                let map = AnimationRetargetMap::build(target_skel, source_skel);
                if map._is_identity { None } else { Some(Rc::new(map)) }
            } else {
                None
            }
        } else {
            None
        };
    }

    pub fn set_animation_play_info(
        &mut self,
        animation_mesh: &RcRefCell<MeshData>,
        animation_args: &AnimationPlayArgs,
        enable_blend_animatioin: bool,
    ) {
        self._animation_mesh = Some(animation_mesh.clone());
        self.rebuild_retarget_map();
        self._animation_speed = animation_args._animation_speed;
        self._animation_loop = animation_args._animation_loop;
        self._animation_blend_time = if enable_blend_animatioin {
            animation_args._animation_blend_time
        } else {
            0.0
        };
        self._animation_fade_out_time = animation_args._animation_fade_out_time;
        self._animation_end_time = animation_args._animation_end_time;
        self._animation_layers = animation_args._animation_layers.clone();
        if animation_args._reset_animation_time {
            self._is_animation_reset = true;
            self._is_animation_start = true;
            self._is_animation_end = false;
            self._animation_elapsed_time = 0.0;
            self._prev_animation_play_time = animation_args._animation_start_time;
            self._animation_play_time = animation_args._animation_start_time;
            self._prev_animation_frame = 0.0;
            self._animation_frame = 0.0;
        }
    }

    pub fn get_animation_play_info_save_data(&self) -> AnimationPlayInfoSaveData {
        AnimationPlayInfoSaveData {
            _animation_layer: self._animation_layer,
            _is_animation_reset: self._is_animation_reset,
            _is_animation_start: self._is_animation_start,
            _is_animation_end: self._is_animation_end,
            _animation_loop: self._animation_loop,
            _animation_blend_ratio: self._animation_blend_ratio,
            _animation_blend_time: self._animation_blend_time,
            _animation_fade_out_ratio: self._animation_fade_out_ratio,
            _animation_fade_out_time: self._animation_fade_out_time,
            _animation_elapsed_time: self._animation_elapsed_time,
            _animation_speed: self._animation_speed,
            _prev_animation_frame: self._prev_animation_frame,
            _animation_frame: self._animation_frame,
            _prev_animation_play_time: self._prev_animation_play_time,
            _animation_play_time: self._animation_play_time,
            _animation_end_time: self._animation_end_time,
            _animation_transforms: Vec::new(),
            _last_animation_transforms: Vec::new(),
            _animation_index: self._animation_index,
        }
    }

    pub fn load_animation_play_info_save_data(&mut self, save_data: &AnimationPlayInfoSaveData) {
        self._animation_layer = save_data._animation_layer;
        self._is_animation_reset = save_data._is_animation_reset;
        self._is_animation_start = save_data._is_animation_start;
        self._is_animation_end = save_data._is_animation_end;
        self._animation_loop = save_data._animation_loop;
        self._animation_blend_ratio = save_data._animation_blend_ratio;
        self._animation_blend_time = save_data._animation_blend_time;
        self._animation_fade_out_ratio = save_data._animation_fade_out_ratio;
        self._animation_fade_out_time = save_data._animation_fade_out_time;
        self._animation_elapsed_time = save_data._animation_elapsed_time;
        self._animation_speed = save_data._animation_speed;
        self._prev_animation_frame = save_data._prev_animation_frame;
        self._animation_frame = save_data._animation_frame;
        self._prev_animation_play_time = save_data._prev_animation_play_time;
        self._animation_play_time = save_data._animation_play_time;
        self._animation_end_time = save_data._animation_end_time;
        if !save_data._animation_transforms.is_empty() {
            self._animation_transforms.clone_from(&save_data._animation_transforms);
        }
        if !save_data._last_animation_transforms.is_empty() {
            self._last_animation_transforms.clone_from(&save_data._last_animation_transforms);
        }
        self._animation_index = save_data._animation_index;
    }
}

impl Default for AnimationPlayArgs {
    fn default() -> AnimationPlayArgs {
        AnimationPlayArgs {
            _animation_speed: 1.0,
            _animation_loop: true,
            _animation_start_time: 0.0,
            _animation_end_time: None,
            _animation_blend_time: 0.1,
            _animation_fade_out_time: 0.0,
            _force_animation_setting: false,
            _reset_animation_time: true,
            _animation_layers: std::ptr::null(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::utilities::math;
    use nalgebra::Vector4;

    #[test]
    fn test_compute_clamped_bone_aim_delta_quaternion_neg_z_forward() {
        let fwd = Vector3::new(0.0, 0.0, -1.0);
        let apply = |q: &Quaternion<f32>, v: &Vector3<f32>| -> Vector3<f32> {
            let m = math::quaternion_to_matrix(q);
            let r = m * Vector4::new(v.x, v.y, v.z, 0.0);
            Vector3::new(r.x, r.y, r.z)
        };

        // Pitch down + yaw right in local space (e.g., tall Aru looking down and slightly right at Koa).
        let target_dir = Vector3::new(0.32, -0.45, -0.83).normalize();
        let q = compute_clamped_bone_aim_delta_quaternion(&target_dir, &fwd, 1.0, 1.2, 1.2);
        let aimed = apply(&q, &fwd);
        assert!(
            (aimed - target_dir).norm() < 1e-4,
            "expected aimed {aimed:?} to match {target_dir:?}"
        );

        // Pitch up + yaw left (e.g., Koa looking up at Aru).
        let target_up = Vector3::new(-0.25, 0.50, -0.82).normalize();
        let q_up = compute_clamped_bone_aim_delta_quaternion(&target_up, &fwd, 1.0, 1.2, 1.2);
        let aimed_up = apply(&q_up, &fwd);
        assert!(
            (aimed_up - target_up).norm() < 1e-4,
            "expected aimed {aimed_up:?} to match {target_up:?}"
        );

        // Clamping caps extreme angles.
        let extreme = Vector3::new(0.95, -0.30, -0.05).normalize();
        let max_yaw = 0.4_f32;
        let q_clamped = compute_clamped_bone_aim_delta_quaternion(&extreme, &fwd, 1.0, max_yaw, 0.35);
        let aimed_clamped = apply(&q_clamped, &fwd);
        let yaw_actual = aimed_clamped.x.atan2(-aimed_clamped.z).abs();
        assert!(
            yaw_actual <= max_yaw + 1e-3,
            "yaw {yaw_actual} exceeded limit {max_yaw}"
        );

        // Zero weight returns identity.
        let q_zero = compute_clamped_bone_aim_delta_quaternion(&target_dir, &fwd, 0.0, 1.2, 1.2);
        let aimed_zero = apply(&q_zero, &fwd);
        assert!((aimed_zero - fwd).norm() < 1e-5);
    }

    #[test]
    fn test_compute_clamped_bone_aim_delta_quaternion_no_behind_flip() {
        let fwd = Vector3::new(0.0, 0.0, -1.0);
        let apply = |q: &Quaternion<f32>, v: &Vector3<f32>| -> Vector3<f32> {
            let m = math::quaternion_to_matrix(q);
            let r = m * Vector4::new(v.x, v.y, v.z, 0.0);
            Vector3::new(r.x, r.y, r.z)
        };

        // Targets on opposite sides of the rear ±180° branch cut must both smoothly yield neutral forward.
        let behind_right = Vector3::new(0.01, 0.0, 0.999).normalize();
        let behind_left = Vector3::new(-0.01, 0.0, 0.999).normalize();
        let q_r = compute_clamped_bone_aim_delta_quaternion(&behind_right, &fwd, 1.0, 0.8, 0.5);
        let q_l = compute_clamped_bone_aim_delta_quaternion(&behind_left, &fwd, 1.0, 0.8, 0.5);
        assert!((apply(&q_r, &fwd) - fwd).norm() < 1e-5);
        assert!((apply(&q_l, &fwd) - fwd).norm() < 1e-5);

        // Monotonic smooth fade from 95° down to 0° at 135°.
        let mut prev_yaw = f32::INFINITY;
        for deg in [95.0_f32, 105.0, 115.0, 125.0, 135.0] {
            let rad = deg.to_radians();
            let dir = Vector3::new(rad.sin(), 0.0, -rad.cos());
            let q = compute_clamped_bone_aim_delta_quaternion(&dir, &fwd, 1.0, 0.8, 0.5);
            let aimed = apply(&q, &fwd);
            let yaw = aimed.x.atan2(-aimed.z).abs();
            assert!(
                yaw <= prev_yaw + 1e-4,
                "expected monotonic fade at {deg}°: yaw={yaw} > prev={prev_yaw}"
            );
            prev_yaw = yaw;
        }
        assert!(prev_yaw < 1e-4, "expected zero yaw at 135°, got {prev_yaw}");
    }

    #[test]
    fn test_blend_matrix_override_world_and_partial_weight() {
        let current = math::make_srt_transform(
            &Vector3::new(1.0, 2.0, 3.0),
            &Vector3::zeros(),
            &Vector3::new(0.6, 0.6, 0.6),
        );
        let target_pos = Vector3::new(5.0, 0.0, 7.0);
        let full = blend_matrix_override(&current, Some(target_pos), None, None, 1.0);
        assert!((math::extract_location(&full) - target_pos).norm() < 1e-4);
        assert!((math::extract_scale(&full) - Vector3::new(0.6, 0.6, 0.6)).norm() < 1e-4);

        let half = blend_matrix_override(&current, Some(target_pos), None, Some(Vector3::new(1.0, 1.0, 1.0)), 0.5);
        assert!((math::extract_location(&half) - Vector3::new(3.0, 1.0, 5.0)).norm() < 1e-4);
        assert!((math::extract_scale(&half) - Vector3::new(0.8, 0.8, 0.8)).norm() < 1e-4);
    }

    #[test]
    fn test_apply_bone_overrides_preserves_child_aim_when_ancestor_transform_overridden() {
        use crate::scene::bounding_box::BoundingBox;
        use crate::scene::mesh::MeshData;
        use crate::utilities::system::newRcRefCell;

        // Build a 2-bone hierarchy: Spine (0, depth 0) -> Head (1, depth 1) at +1Y
        let spine_bone = BoneData::create_bone(&String::from("Spine"), 0, 0, &Matrix4::identity());
        let head_bone = BoneData::create_bone(&String::from("Head"), 1, 1, &Matrix4::identity());
        let skeleton = SkeletonData {
            _name: String::from("test_skel"),
            _index: 0,
            _transform: Matrix4::identity(),
            _bone_names: vec![String::from("Spine"), String::from("Head")],
            _bone_index_map: HashMap::from([(String::from("Spine"), 0), (String::from("Head"), 1)]),
            _bones: vec![spine_bone, head_bone],
            _hierarchy: Vec::new(),
            _rest_local_transforms: Vec::new(),
            _rest_root_height: 1.0,
        };
        let mesh_rc = newRcRefCell(MeshData {
            _name: String::from("test_skel_mesh"),
            _bound_box: BoundingBox::default(),
            _skeleton_data_list: vec![skeleton],
            _animation_data_list: Vec::new(),
            _geometry_data_list: Vec::new(),
        });

        // Wire stable bone pointers inside the heap-allocated MeshData
        {
            let mut mesh_mut = mesh_rc.borrow_mut();
            let skel = &mut mesh_mut._skeleton_data_list[0];
            let spine_ptr = &mut skel._bones[0] as *mut BoneData;
            let head_ptr = &mut skel._bones[1] as *mut BoneData;
            unsafe {
                (*spine_ptr).add_child(head_ptr);
            }
            skel._hierarchy.push(spine_ptr);

            let skel_const = skel as *const SkeletonData;
            let nodes = vec![
                AnimationNodeData {
                    _name: String::from("Spine"),
                    _combined_inv_bind_matrix: false,
                    _target: String::from("Spine"),
                    _frame_times: vec![0.0],
                    _locations: vec![Vector3::zeros()],
                    _rotations: vec![Quaternion::new(1.0, 0.0, 0.0, 0.0)],
                    _scales: vec![Vector3::new(1.0, 1.0, 1.0)],
                    _interpolations: vec![String::from("LINEAR")],
                    _in_tangents: Vec::new(),
                    _out_tangents: Vec::new(),
                    _bone: spine_ptr as *const BoneData,
                    _frame_count: 1,
                },
                AnimationNodeData {
                    _name: String::from("Head"),
                    _combined_inv_bind_matrix: false,
                    _target: String::from("Head"),
                    _frame_times: vec![0.0],
                    _locations: vec![Vector3::new(0.0, 1.0, 0.0)],
                    _rotations: vec![Quaternion::new(1.0, 0.0, 0.0, 0.0)],
                    _scales: vec![Vector3::new(1.0, 1.0, 1.0)],
                    _interpolations: vec![String::from("LINEAR")],
                    _in_tangents: Vec::new(),
                    _out_tangents: Vec::new(),
                    _bone: head_ptr as *const BoneData,
                    _frame_count: 1,
                },
            ];
            let mut anim = AnimationData {
                _name: String::from("idle"),
                _index: 0,
                _skeleton: skel_const,
                _frame_count: 1,
                _frame_times: vec![0.0],
                _animation_length: 1.0,
                _nodes: nodes,
                _root_node: std::ptr::null(),
            };
            anim._root_node = &anim._nodes[0] as *const AnimationNodeData;
            mesh_mut._animation_data_list.push(anim);
        }

        let mut play_info = AnimationPlayInfo::default();
        play_info._animation_mesh = Some(mesh_rc.clone());
        play_info._animation_index = 0;
        play_info._animation_transforms = vec![
            SimpleTransform {
                _position: Vector3::zeros(),
                _rotation: Quaternion::new(1.0, 0.0, 0.0, 0.0),
                _scale: Vector3::new(1.0, 1.0, 1.0),
            },
            SimpleTransform {
                _position: Vector3::new(0.0, 1.0, 0.0),
                _rotation: Quaternion::new(1.0, 0.0, 0.0, 0.0),
                _scale: Vector3::new(1.0, 1.0, 1.0),
            },
        ];

        let mut anim_buf = AnimationBuffer::create_animation_buffer(2);
        let mut sockets: HashMap<String, RcRefCell<Socket>> = HashMap::new();
        anim_buf.update_animation_buffer(&play_info, &mut sockets);

        // Aim Head toward +X (right) while lifting ancestor Spine by +0.5Y
        let aim_overrides = vec![BoneAimOverride {
            _bone_name: String::from("Head"),
            _target_world_pos: Vector3::new(5.0, 1.0, 0.0),
            _local_forward: Vector3::new(0.0, 0.0, -1.0),
            _weight: 1.0,
            _max_yaw_rad: 1.4,
            _max_pitch_rad: 0.8,
        }];
        let transform_overrides = vec![BoneTransformOverride {
            _bone_name: String::from("Spine"),
            _space: BoneOverrideSpace::LocalAdditive,
            _position: Some(Vector3::new(0.0, 0.5, 0.0)),
            _rotation: None,
            _scale: None,
            _weight: 1.0,
        }];

        anim_buf.apply_bone_overrides(
            &play_info,
            &Matrix4::identity(),
            &aim_overrides,
            &transform_overrides,
            &mut sockets,
        );

        let head_model = anim_buf._bone_model_transforms[1];
        // Ancestor Spine +0.5Y translation must propagate to Head (1.0 + 0.5 = 1.5)
        assert!(
            (head_model[(1, 3)] - 1.5).abs() < 1e-4,
            "expected Head Y=1.5, got {}",
            head_model[(1, 3)]
        );
        // Child Head aim rotation toward +X must NOT be wiped out by Spine transform override
        let head_fwd = (head_model.fixed_view::<3, 3>(0, 0) * Vector3::new(0.0, 0.0, -1.0)).normalize();
        assert!(
            head_fwd.x > 0.85,
            "Head aim toward +X was wiped out by ancestor transform override: head_fwd={:?}",
            head_fwd
        );
    }

    fn build_synthetic_3bone_mesh(
        names: [&str; 3],
        hip_height: f32,
        spine_len: f32,
        head_len: f32,
        spine_rot_z_rad: f32,
    ) -> RcRefCell<MeshData> {
        use crate::scene::bounding_box::BoundingBox;
        use crate::utilities::system::newRcRefCell;

        let m_root = Matrix4::new_translation(&Vector3::new(0.0, hip_height, 0.0));
        let r_spine = Matrix4::from_axis_angle(&Vector3::z_axis(), spine_rot_z_rad);
        let m_spine = m_root * Matrix4::new_translation(&Vector3::new(0.0, spine_len, 0.0)) * r_spine;
        let m_head = m_spine * Matrix4::new_translation(&Vector3::new(0.0, head_len, 0.0));

        let mut hierarchy = SkeletonHierarchyTree::default();
        let mut spine_tree = SkeletonHierarchyTree::default();
        let head_tree = SkeletonHierarchyTree::default();
        spine_tree._children.insert(String::from(names[2]), head_tree);
        let mut root_tree = SkeletonHierarchyTree::default();
        root_tree._children.insert(String::from(names[1]), spine_tree);
        hierarchy._children.insert(String::from(names[0]), root_tree);

        let skel_info = SkeletonDataCreateInfo {
            _name: String::from("Armature"),
            _transform: Matrix4::identity(),
            _hierarchy: hierarchy,
            _bone_names: names.iter().map(|s| String::from(*s)).collect(),
            _inv_bind_matrices: vec![
                m_root.try_inverse().unwrap(),
                m_spine.try_inverse().unwrap(),
                m_head.try_inverse().unwrap(),
            ],
        };
        let skel = SkeletonData::create_skeleton_data(0, &skel_info);
        newRcRefCell(MeshData {
            _name: String::from("synthetic"),
            _bound_box: BoundingBox::default(),
            _skeleton_data_list: vec![skel],
            _animation_data_list: Vec::new(),
            _geometry_data_list: Vec::new(),
        })
    }

    #[test]
    fn test_retarget_identity_map_detection() {
        let a = build_synthetic_3bone_mesh(["Hips", "Spine", "Head"], 1.0, 0.5, 0.4, 0.0);
        let b = build_synthetic_3bone_mesh(["Hips", "Spine", "Head"], 1.0, 0.5, 0.4, 0.0);
        let c = build_synthetic_3bone_mesh(["Hips", "Spine", "Head"], 0.6, 0.3, 0.25, 0.0);

        let map_ab =
            AnimationRetargetMap::build(&a.borrow()._skeleton_data_list[0], &b.borrow()._skeleton_data_list[0]);
        assert!(map_ab._is_identity);
        assert_eq!(map_ab._rest_delta_rotations.len(), 3);
        assert!((map_ab._root_translation_scale - 1.0).abs() < 1e-4);

        let map_ac =
            AnimationRetargetMap::build(&c.borrow()._skeleton_data_list[0], &a.borrow()._skeleton_data_list[0]);
        assert!(!map_ac._is_identity);
        assert_eq!(map_ac._rest_delta_rotations.len(), 3);
        assert!((map_ac._root_translation_scale - 0.6).abs() < 1e-4);
    }

    #[test]
    fn test_retarget_ibm_to_rest_local_round_trip() {
        let m = build_synthetic_3bone_mesh(["Hips", "Spine", "Head"], 1.2, 0.55, 0.35, 0.35);
        let skel = &m.borrow()._skeleton_data_list[0];
        assert!((skel._rest_root_height - 1.2).abs() < 1e-4);
        assert!((skel._rest_local_transforms[0]._position - Vector3::new(0.0, 1.2, 0.0)).norm() < 1e-4);
        assert!((skel._rest_local_transforms[1]._position - Vector3::new(0.0, 0.55, 0.0)).norm() < 1e-4);
        assert!((skel._rest_local_transforms[2]._position - Vector3::new(0.0, 0.35, 0.0)).norm() < 1e-4);

        let reconstructed_spine =
            skel._rest_local_transforms[0].to_matrix() * skel._rest_local_transforms[1].to_matrix();
        let expected_spine = skel._bones[1]._inv_bind_matrix.try_inverse().unwrap();
        assert!((reconstructed_spine - expected_spine).norm() < 1e-4);
    }

    #[test]
    fn test_retarget_equal_rest_rotations_preserve_target_bone_lengths() {
        let target_rc = build_synthetic_3bone_mesh(["Hips", "Spine", "Head"], 0.5, 0.25, 0.20, 0.0);
        let donor_rc = build_synthetic_3bone_mesh(["Hips", "Spine", "Head"], 1.0, 0.50, 0.40, 0.0);

        let rot_y = nalgebra::UnitQuaternion::from_axis_angle(&Vector3::y_axis(), 0.5).into_inner();
        {
            let mut donor_mut = donor_rc.borrow_mut();
            let skel_ptr = &donor_mut._skeleton_data_list[0] as *const SkeletonData;
            let nodes = vec![
                AnimationNodeData {
                    _name: String::from("Hips"),
                    _combined_inv_bind_matrix: false,
                    _target: String::from("Hips"),
                    _frame_times: vec![0.0],
                    _locations: vec![Vector3::new(0.0, 1.2, 0.0)],
                    _rotations: vec![Quaternion::new(1.0, 0.0, 0.0, 0.0)],
                    _scales: vec![Vector3::new(1.0, 1.0, 1.0)],
                    _interpolations: vec![String::from("LINEAR")],
                    _in_tangents: Vec::new(),
                    _out_tangents: Vec::new(),
                    _bone: &donor_mut._skeleton_data_list[0]._bones[0],
                    _frame_count: 1,
                },
                AnimationNodeData {
                    _name: String::from("Spine"),
                    _combined_inv_bind_matrix: false,
                    _target: String::from("Spine"),
                    _frame_times: vec![0.0],
                    _locations: vec![Vector3::new(0.0, 0.50, 0.0)],
                    _rotations: vec![rot_y],
                    _scales: vec![Vector3::new(1.0, 1.0, 1.0)],
                    _interpolations: vec![String::from("LINEAR")],
                    _in_tangents: Vec::new(),
                    _out_tangents: Vec::new(),
                    _bone: &donor_mut._skeleton_data_list[0]._bones[1],
                    _frame_count: 1,
                },
                AnimationNodeData {
                    _name: String::from("Head"),
                    _combined_inv_bind_matrix: false,
                    _target: String::from("Head"),
                    _frame_times: vec![0.0],
                    _locations: vec![Vector3::new(0.0, 0.40, 0.0)],
                    _rotations: vec![Quaternion::new(1.0, 0.0, 0.0, 0.0)],
                    _scales: vec![Vector3::new(1.0, 1.0, 1.0)],
                    _interpolations: vec![String::from("LINEAR")],
                    _in_tangents: Vec::new(),
                    _out_tangents: Vec::new(),
                    _bone: &donor_mut._skeleton_data_list[0]._bones[2],
                    _frame_count: 1,
                },
            ];
            donor_mut._animation_data_list.push(AnimationData {
                _name: String::from("walk"),
                _index: 0,
                _skeleton: skel_ptr,
                _frame_count: 1,
                _frame_times: vec![0.0],
                _animation_length: 1.0,
                _nodes: nodes,
                _root_node: std::ptr::null(),
            });
        }

        let target_skel_ptr = &target_rc.borrow()._skeleton_data_list[0] as *const SkeletonData;
        let mut play_info =
            AnimationPlayInfo::create_animation_play_info(AnimationLayer::BaseLayer, None, target_skel_ptr, 3);
        play_info.set_animation_play_info(&donor_rc, &AnimationPlayArgs::default(), false);
        assert!(play_info._retarget.is_some());

        play_info.evaluate_into();

        // Root translation delta (+0.2Y on 1.0m donor) scales by 0.5 -> 0.5 + 0.1 = 0.6
        assert!((play_info._animation_transforms[0]._position - Vector3::new(0.0, 0.6, 0.0)).norm() < 1e-4);
        // Non-root bones keep target's own rest bone lengths (0.25 and 0.20), not donor's (0.50 and 0.40)
        assert!((play_info._animation_transforms[1]._position - Vector3::new(0.0, 0.25, 0.0)).norm() < 1e-4);
        assert!((play_info._animation_transforms[2]._position - Vector3::new(0.0, 0.20, 0.0)).norm() < 1e-4);
        // Rotation is copied accurately
        let r_diff = (play_info._animation_transforms[1]._rotation - rot_y)
            .norm()
            .min((play_info._animation_transforms[1]._rotation + rot_y).norm());
        assert!(r_diff < 1e-4);
    }

    #[test]
    fn test_retarget_reordered_and_missing_source_bones() {
        let target_rc = build_synthetic_3bone_mesh(["Hips", "Spine", "Head"], 0.8, 0.4, 0.3, 0.0);
        let donor_rc = build_synthetic_3bone_mesh(["Head", "Hips", "ExtraBone"], 1.0, 0.5, 0.4, 0.0);

        let rot_head = nalgebra::UnitQuaternion::from_axis_angle(&Vector3::x_axis(), 0.4).into_inner();
        {
            let mut donor_mut = donor_rc.borrow_mut();
            let skel_ptr = &donor_mut._skeleton_data_list[0] as *const SkeletonData;
            let nodes = vec![
                AnimationNodeData {
                    _name: String::from("Head"),
                    _combined_inv_bind_matrix: false,
                    _target: String::from("Head"),
                    _frame_times: vec![0.0],
                    _locations: vec![Vector3::new(0.0, 0.5, 0.0)],
                    _rotations: vec![rot_head],
                    _scales: vec![Vector3::new(1.0, 1.0, 1.0)],
                    _interpolations: vec![String::from("LINEAR")],
                    _in_tangents: Vec::new(),
                    _out_tangents: Vec::new(),
                    _bone: &donor_mut._skeleton_data_list[0]._bones[0],
                    _frame_count: 1,
                },
                AnimationNodeData {
                    _name: String::from("Hips"),
                    _combined_inv_bind_matrix: false,
                    _target: String::from("Hips"),
                    _frame_times: vec![0.0],
                    _locations: vec![Vector3::new(0.0, 1.0, 0.0)],
                    _rotations: vec![Quaternion::new(1.0, 0.0, 0.0, 0.0)],
                    _scales: vec![Vector3::new(1.0, 1.0, 1.0)],
                    _interpolations: vec![String::from("LINEAR")],
                    _in_tangents: Vec::new(),
                    _out_tangents: Vec::new(),
                    _bone: &donor_mut._skeleton_data_list[0]._bones[1],
                    _frame_count: 1,
                },
                AnimationNodeData {
                    _name: String::from("ExtraBone"),
                    _combined_inv_bind_matrix: false,
                    _target: String::from("ExtraBone"),
                    _frame_times: vec![0.0],
                    _locations: vec![Vector3::new(0.0, 0.4, 0.0)],
                    _rotations: vec![Quaternion::new(1.0, 0.0, 0.0, 0.0)],
                    _scales: vec![Vector3::new(1.0, 1.0, 1.0)],
                    _interpolations: vec![String::from("LINEAR")],
                    _in_tangents: Vec::new(),
                    _out_tangents: Vec::new(),
                    _bone: &donor_mut._skeleton_data_list[0]._bones[2],
                    _frame_count: 1,
                },
            ];
            donor_mut._animation_data_list.push(AnimationData {
                _name: String::from("partial"),
                _index: 0,
                _skeleton: skel_ptr,
                _frame_count: 1,
                _frame_times: vec![0.0],
                _animation_length: 1.0,
                _nodes: nodes,
                _root_node: std::ptr::null(),
            });
        }

        let target_skel_ptr = &target_rc.borrow()._skeleton_data_list[0] as *const SkeletonData;
        let mut play_info =
            AnimationPlayInfo::create_animation_play_info(AnimationLayer::BaseLayer, None, target_skel_ptr, 3);
        play_info.set_animation_play_info(&donor_rc, &AnimationPlayArgs::default(), false);
        let retarget = play_info._retarget.as_ref().expect("retarget map expected");
        assert_eq!(retarget._target_to_source, vec![Some(1), None, Some(0)]);
        assert_eq!(retarget._rest_delta_rotations.len(), 3);

        play_info.evaluate_into();

        // Missing "Spine" (index 1) stays at its target rest local transform
        let spine_rest = &target_rc.borrow()._skeleton_data_list[0]._rest_local_transforms[1];
        assert!((play_info._animation_transforms[1]._position - spine_rest._position).norm() < 1e-4);
        assert!((play_info._animation_transforms[1]._rotation - spine_rest._rotation).norm() < 1e-4);
        // Reordered "Head" (target 2 <- source 0) receives rot_head while keeping target rest length 0.3
        assert!((play_info._animation_transforms[2]._position - Vector3::new(0.0, 0.3, 0.0)).norm() < 1e-4);
        let head_diff = (play_info._animation_transforms[2]._rotation - rot_head)
            .norm()
            .min((play_info._animation_transforms[2]._rotation + rot_head).norm());
        assert!(head_diff < 1e-4);
    }

    #[test]
    fn test_retarget_root_translation_scaled_by_height_ratio() {
        let target_rc = build_synthetic_3bone_mesh(["Hips", "Spine", "Head"], 1.5, 0.75, 0.6, 0.0);
        let donor_rc = build_synthetic_3bone_mesh(["Hips", "Spine", "Head"], 1.0, 0.50, 0.4, 0.0);

        {
            let mut donor_mut = donor_rc.borrow_mut();
            let skel_ptr = &donor_mut._skeleton_data_list[0] as *const SkeletonData;
            let nodes = vec![
                AnimationNodeData {
                    _name: String::from("Hips"),
                    _combined_inv_bind_matrix: false,
                    _target: String::from("Hips"),
                    _frame_times: vec![0.0],
                    _locations: vec![Vector3::new(0.2, 0.8, -0.4)],
                    _rotations: vec![Quaternion::new(1.0, 0.0, 0.0, 0.0)],
                    _scales: vec![Vector3::new(1.0, 1.0, 1.0)],
                    _interpolations: vec![String::from("LINEAR")],
                    _in_tangents: Vec::new(),
                    _out_tangents: Vec::new(),
                    _bone: &donor_mut._skeleton_data_list[0]._bones[0],
                    _frame_count: 1,
                },
                AnimationNodeData {
                    _name: String::from("Spine"),
                    _combined_inv_bind_matrix: false,
                    _target: String::from("Spine"),
                    _frame_times: vec![0.0],
                    _locations: vec![Vector3::new(0.0, 0.5, 0.0)],
                    _rotations: vec![Quaternion::new(1.0, 0.0, 0.0, 0.0)],
                    _scales: vec![Vector3::new(1.0, 1.0, 1.0)],
                    _interpolations: vec![String::from("LINEAR")],
                    _in_tangents: Vec::new(),
                    _out_tangents: Vec::new(),
                    _bone: &donor_mut._skeleton_data_list[0]._bones[1],
                    _frame_count: 1,
                },
                AnimationNodeData {
                    _name: String::from("Head"),
                    _combined_inv_bind_matrix: false,
                    _target: String::from("Head"),
                    _frame_times: vec![0.0],
                    _locations: vec![Vector3::new(0.0, 0.4, 0.0)],
                    _rotations: vec![Quaternion::new(1.0, 0.0, 0.0, 0.0)],
                    _scales: vec![Vector3::new(1.0, 1.0, 1.0)],
                    _interpolations: vec![String::from("LINEAR")],
                    _in_tangents: Vec::new(),
                    _out_tangents: Vec::new(),
                    _bone: &donor_mut._skeleton_data_list[0]._bones[2],
                    _frame_count: 1,
                },
            ];
            donor_mut._animation_data_list.push(AnimationData {
                _name: String::from("crouch"),
                _index: 0,
                _skeleton: skel_ptr,
                _frame_count: 1,
                _frame_times: vec![0.0],
                _animation_length: 1.0,
                _nodes: nodes,
                _root_node: std::ptr::null(),
            });
        }

        let target_skel_ptr = &target_rc.borrow()._skeleton_data_list[0] as *const SkeletonData;
        let mut play_info =
            AnimationPlayInfo::create_animation_play_info(AnimationLayer::BaseLayer, None, target_skel_ptr, 3);
        play_info.set_animation_play_info(&donor_rc, &AnimationPlayArgs::default(), false);
        play_info.evaluate_into();

        // Donor moved (+0.2, -0.2, -0.4) from (0, 1.0, 0). Scaled by 1.5 -> (0.3, 1.5 - 0.3, -0.6) = (0.3, 1.2, -0.6).
        let expected_hips = Vector3::new(0.3, 1.2, -0.6);
        assert!(
            (play_info._animation_transforms[0]._position - expected_hips).norm() < 1e-4,
            "expected {:?}, got {:?}",
            expected_hips,
            play_info._animation_transforms[0]._position
        );
    }
}
