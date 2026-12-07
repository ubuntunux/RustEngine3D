use std::collections::HashMap;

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
        skeleton_data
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

    let yaw = raw_yaw.clamp(-max_yaw_rad.abs(), max_yaw_rad.abs()) * w;
    let pitch = raw_pitch.clamp(-max_pitch_rad.abs(), max_pitch_rad.abs()) * w;

    let q_yaw = nalgebra::UnitQuaternion::from_axis_angle(&Vector3::y_axis(), yaw);
    let q_pitch = nalgebra::UnitQuaternion::from_axis_angle(&Vector3::x_axis(), pitch);
    (q_yaw * q_pitch).into_inner()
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
        for bone_data in ptr_as_ref(animation_data._skeleton)._hierarchy.iter() {
            let bone_index: usize = ptr_as_ref(*bone_data)._index;
            let bone_node = &animation_data._nodes[bone_index];
            let transform =
                ptr_as_ref(animation_data._skeleton)._transform * animation_transforms[bone_index].to_matrix();
            self._bone_model_transforms[bone_index] = transform;
            self._animation_buffer[bone_index] = if bone_node._combined_inv_bind_matrix {
                animation_transforms[bone_index].to_matrix()
            } else {
                transform * ptr_as_ref(bone_node._bone)._inv_bind_matrix
            };
            self.update_hierarchical_animation_transform(
                *bone_data,
                &transform,
                animation_data,
                animation_transforms,
                sockets,
            );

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
        animation_data: &AnimationData,
        animation_transforms: &[SimpleTransform],
        sockets: &mut HashMap<String, RcRefCell<Socket>>,
    ) {
        for bone_data in ptr_as_ref(parent_bone)._children.iter() {
            let bone_index: usize = ptr_as_ref(*bone_data)._index;
            let bone_node = &animation_data._nodes[bone_index];
            let transform = ptr_as_ref(parent_matrix) * animation_transforms[bone_index].to_matrix();
            self._bone_model_transforms[bone_index] = transform;
            self._animation_buffer[bone_index] = if bone_node._combined_inv_bind_matrix {
                animation_transforms[bone_index].to_matrix()
            } else {
                transform * ptr_as_ref(bone_node._bone)._inv_bind_matrix
            };
            self.update_hierarchical_animation_transform(
                *bone_data,
                &transform,
                animation_data,
                animation_transforms,
                sockets,
            );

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
        let skeleton = ptr_as_ref(animation_data._skeleton);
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
            let bone_node = &animation_data._nodes[bone_index];
            let local_mat = working_transforms[bone_index].to_matrix();
            let new_model = parent_model * local_mat;
            self._bone_model_transforms[bone_index] = new_model;
            self._animation_buffer[bone_index] = if bone_node._combined_inv_bind_matrix {
                local_mat
            } else {
                new_model * ptr_as_ref(bone_node._bone)._inv_bind_matrix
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
                animation_data,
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
        let skeleton = ptr_as_ref(animation_data._skeleton);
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

            let bone_node = &animation_data._nodes[bone_index];
            self._bone_model_transforms[bone_index] = new_model;
            self._animation_buffer[bone_index] = if bone_node._combined_inv_bind_matrix {
                local_mat
            } else {
                new_model * ptr_as_ref(bone_node._bone)._inv_bind_matrix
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
                animation_data,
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
        }
    }
}

impl AnimationPlayInfo {
    pub fn create_animation_play_info(
        animation_layer: AnimationLayer,
        mesh_data: Option<RcRefCell<MeshData>>,
        bone_count: usize,
    ) -> AnimationPlayInfo {
        AnimationPlayInfo {
            _animation_layer: animation_layer,
            _animation_transforms: vec![SimpleTransform::default(); bone_count],
            _last_animation_transforms: vec![SimpleTransform::default(); bone_count],
            _animation_mesh: mesh_data,
            ..Default::default()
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
        let skeleton_data = &mesh_data._skeleton_data_list[self._animation_index];
        let is_empty_layer = additive_animation_play_info._animation_layers.is_null()
            || ptr_as_ref(additive_animation_play_info._animation_layers)._bone_blend_map.is_empty();

        if is_empty_layer {
            for (bone_index, additive_animation_transform) in
                additive_animation_play_info._animation_transforms.iter().enumerate()
            {
                self._animation_transforms[bone_index] = self._animation_transforms[bone_index].lerp(
                    additive_animation_transform,
                    additive_animation_play_info._animation_fade_out_ratio,
                );
            }
        } else {
            for (bone_name, blend_ratio) in
                ptr_as_ref(additive_animation_play_info._animation_layers)._bone_blend_map.iter()
            {
                if 0.0 < *blend_ratio {
                    if let Some(bone_index) = skeleton_data._bone_index_map.get(bone_name) {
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

    pub fn set_animation_play_info(
        &mut self,
        animation_mesh: &RcRefCell<MeshData>,
        animation_args: &AnimationPlayArgs,
        enable_blend_animatioin: bool,
    ) {
        self._animation_mesh = Some(animation_mesh.clone());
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
}
