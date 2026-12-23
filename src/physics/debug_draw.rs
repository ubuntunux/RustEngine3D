use nalgebra::Vector3;
use rapier3d::prelude::{ColliderSet, Pose, RigidBodySet, TypedShape, Vec3};

use crate::physics::coord::{lh_to_rh_polar, rh_to_lh_polar};
use crate::scene::collision::COLLISION_LAYER_DEFAULT;
use crate::scene::debug_line::DebugLineManager;
use crate::vulkan_context::vulkan_context::get_color32;

const RING_SEGMENTS: usize = 12;

fn add_box_wireframe(dbg: &mut DebugLineManager, pose: &Pose, hx: f32, hy: f32, hz: f32, color: u32) {
    let corners_local = [
        Vec3::new(-hx, -hy, -hz),
        Vec3::new(hx, -hy, -hz),
        Vec3::new(hx, hy, -hz),
        Vec3::new(-hx, hy, -hz),
        Vec3::new(-hx, -hy, hz),
        Vec3::new(hx, -hy, hz),
        Vec3::new(hx, hy, hz),
        Vec3::new(-hx, hy, hz),
    ];
    let corners: [Vector3<f32>; 8] = corners_local.map(|c| rh_to_lh_polar(pose.transform_point(c)));
    let edges = [
        (0, 1),
        (1, 2),
        (2, 3),
        (3, 0),
        (4, 5),
        (5, 6),
        (6, 7),
        (7, 4),
        (0, 4),
        (1, 5),
        (2, 6),
        (3, 7),
    ];
    for (a, b) in edges {
        dbg.add_debug_line_3d(&corners[a], &corners[b], color);
    }
}

fn add_ring(dbg: &mut DebugLineManager, pose: &Pose, y_offset: f32, radius: f32, color: u32) {
    let step = std::f32::consts::TAU / RING_SEGMENTS as f32;
    let mut prev = rh_to_lh_polar(pose.transform_point(Vec3::new(radius, y_offset, 0.0)));
    for i in 1..=RING_SEGMENTS {
        let a = i as f32 * step;
        let next = rh_to_lh_polar(pose.transform_point(Vec3::new(a.cos() * radius, y_offset, a.sin() * radius)));
        dbg.add_debug_line_3d(&prev, &next, color);
        prev = next;
    }
}

fn add_cylinder_or_capsule_wireframe(
    dbg: &mut DebugLineManager,
    pose: &Pose,
    half_height: f32,
    radius: f32,
    is_capsule: bool,
    color: u32,
) {
    add_ring(dbg, pose, -half_height, radius, color);
    add_ring(dbg, pose, half_height, radius, color);
    let dirs = [
        Vec3::new(radius, 0.0, 0.0),
        Vec3::new(-radius, 0.0, 0.0),
        Vec3::new(0.0, 0.0, radius),
        Vec3::new(0.0, 0.0, -radius),
    ];
    for d in dirs {
        let p0 = rh_to_lh_polar(pose.transform_point(d - Vec3::new(0.0, half_height, 0.0)));
        let p1 = rh_to_lh_polar(pose.transform_point(d + Vec3::new(0.0, half_height, 0.0)));
        dbg.add_debug_line_3d(&p0, &p1, color);
    }
    if is_capsule {
        let cap_top = rh_to_lh_polar(pose.transform_point(Vec3::new(0.0, half_height + radius, 0.0)));
        let cap_bot = rh_to_lh_polar(pose.transform_point(Vec3::new(0.0, -half_height - radius, 0.0)));
        for d in dirs {
            let t = rh_to_lh_polar(pose.transform_point(d + Vec3::new(0.0, half_height, 0.0)));
            let b = rh_to_lh_polar(pose.transform_point(d - Vec3::new(0.0, half_height, 0.0)));
            dbg.add_debug_line_3d(&t, &cap_top, color);
            dbg.add_debug_line_3d(&b, &cap_bot, color);
        }
    }
}

fn add_sphere_wireframe(dbg: &mut DebugLineManager, pose: &Pose, radius: f32, color: u32) {
    add_ring(dbg, pose, 0.0, radius, color);
    let step = std::f32::consts::TAU / RING_SEGMENTS as f32;
    for plane in 0..2 {
        let mut prev = if plane == 0 {
            rh_to_lh_polar(pose.transform_point(Vec3::new(radius, 0.0, 0.0)))
        } else {
            rh_to_lh_polar(pose.transform_point(Vec3::new(0.0, 0.0, radius)))
        };
        for i in 1..=RING_SEGMENTS {
            let a = i as f32 * step;
            let local = if plane == 0 {
                Vec3::new(a.cos() * radius, a.sin() * radius, 0.0)
            } else {
                Vec3::new(0.0, a.sin() * radius, a.cos() * radius)
            };
            let next = rh_to_lh_polar(pose.transform_point(local));
            dbg.add_debug_line_3d(&prev, &next, color);
            prev = next;
        }
    }
}

pub fn draw_physics_world_wireframes(
    colliders: &ColliderSet,
    bodies: &RigidBodySet,
    debug_line_manager: &mut DebugLineManager,
    camera_pos_lh: &Vector3<f32>,
    max_dist: f32,
) {
    let cam_rh = lh_to_rh_polar(camera_pos_lh);
    let max_dist_sq = max_dist * max_dist;

    let color_static_default = get_color32(60, 230, 110, 255);
    let color_static_secondary = get_color32(70, 220, 255, 255);
    let color_dynamic_item = get_color32(255, 165, 50, 255);
    let color_ragdoll = get_color32(255, 80, 220, 255);

    for (_handle, collider) in colliders.iter() {
        let pose = collider.position();
        let dist_sq = (pose.translation - cam_rh).length_squared();
        let shape = collider.shape().as_typed_shape();
        if matches!(shape, TypedShape::HeightField(_)) {
            continue;
        }
        if dist_sq > max_dist_sq {
            continue;
        }

        let is_dynamic = collider.parent().and_then(|h| bodies.get(h)).is_some_and(|b| b.is_dynamic());
        let layer_bits = collider.collision_groups().memberships.bits();
        let color = if is_dynamic {
            if (layer_bits & (1 << 3)) != 0 {
                color_ragdoll
            } else {
                color_dynamic_item
            }
        } else if (layer_bits & COLLISION_LAYER_DEFAULT) != 0 {
            color_static_default
        } else {
            color_static_secondary
        };

        match shape {
            TypedShape::Cuboid(c) => {
                add_box_wireframe(
                    debug_line_manager,
                    pose,
                    c.half_extents.x,
                    c.half_extents.y,
                    c.half_extents.z,
                    color,
                );
            }
            TypedShape::Cylinder(c) => {
                add_cylinder_or_capsule_wireframe(debug_line_manager, pose, c.half_height, c.radius, false, color);
            }
            TypedShape::Capsule(c) => {
                let half_h = c.half_height();
                let r = c.radius;
                add_cylinder_or_capsule_wireframe(debug_line_manager, pose, half_h, r, true, color);
            }
            TypedShape::Ball(b) => {
                add_sphere_wireframe(debug_line_manager, pose, b.radius, color);
            }
            TypedShape::ConvexPolyhedron(cp) => {
                let pts = cp.points();
                let edges = cp.edges();
                for e in edges.iter().take(64) {
                    let a = rh_to_lh_polar(pose.transform_point(pts[e.vertices[0] as usize]));
                    let b = rh_to_lh_polar(pose.transform_point(pts[e.vertices[1] as usize]));
                    debug_line_manager.add_debug_line_3d(&a, &b, color);
                }
            }
            _ => {}
        }
    }
}

pub fn draw_capsule_wireframe_lh(
    dbg: &mut DebugLineManager,
    center_lh: &Vector3<f32>,
    rot_lh: &nalgebra::Quaternion<f32>,
    half_height: f32,
    radius: f32,
    color: u32,
) {
    let pose = crate::physics::coord::lh_to_rh_pose(center_lh, rot_lh);
    add_cylinder_or_capsule_wireframe(dbg, &pose, half_height, radius, true, color);
}
