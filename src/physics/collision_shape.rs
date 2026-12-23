use nalgebra::{Matrix3, Vector3};
use rapier3d::prelude::{Group, InteractionGroups, Pose, SharedShape, Vec3};

use crate::physics::coord::{lh_matrix3_to_quat, lh_to_rh_pose};
use crate::scene::collision::{CollisionData, CollisionLayer, CollisionMask, CollisionType};

const MIN_SHAPE_EXTENT: f32 = 0.01;

#[inline]
pub fn make_interaction_groups(layer: CollisionLayer, mask: CollisionMask) -> InteractionGroups {
    InteractionGroups::new(
        Group::from_bits_truncate(layer),
        Group::from_bits_truncate(mask),
        Default::default(),
    )
}

#[inline]
pub fn make_query_filter_groups(mask: CollisionMask) -> InteractionGroups {
    InteractionGroups::new(Group::ALL, Group::from_bits_truncate(mask), Default::default())
}

/// Converts a single `CollisionData` (world-space oriented bounding box) into a Rapier
/// `(SharedShape, Pose, InteractionGroups)` tuple in RH coordinates.
pub fn build_rapier_shape_from_collision_data(
    col: &CollisionData,
    convex_hull_points_lh: Option<&[Vector3<f32>]>,
) -> Option<(SharedShape, Pose, InteractionGroups)> {
    let ext = &col._bounding_box._extents;
    let ex = ext.x.max(MIN_SHAPE_EXTENT);
    let ey = ext.y.max(MIN_SHAPE_EXTENT);
    let ez = ext.z.max(MIN_SHAPE_EXTENT);

    let shape = match col._collision_type {
        CollisionType::NONE => return None,
        CollisionType::BOX => SharedShape::cuboid(ex, ey, ez),
        CollisionType::CYLINDER => {
            let r = ex.max(ez);
            SharedShape::cylinder(ey, r)
        }
        CollisionType::SPHERE => {
            if (ex - ey).abs() < 0.05 && (ex - ez).abs() < 0.05 {
                SharedShape::ball(ex.max(ey).max(ez))
            } else {
                // Approximate ellipsoid with a capsule along its longest axis or ball if nearly uniform
                if ey >= ex && ey >= ez {
                    let r = ex.max(ez);
                    let half_h = (ey - r).max(0.0);
                    if half_h > 0.01 {
                        SharedShape::capsule_y(half_h, r)
                    } else {
                        SharedShape::ball(r.max(ey))
                    }
                } else {
                    SharedShape::ball((ex + ey + ez) / 3.0)
                }
            }
        }
        CollisionType::CAPSULE => {
            let r = ex.max(ez);
            let half_h = (ey - r).max(MIN_SHAPE_EXTENT);
            SharedShape::capsule_y(half_h, r)
        }
        CollisionType::CONVEX_HULL => {
            if let Some(pts) = convex_hull_points_lh
                && let Some(hull) = build_convex_hull_shape(pts)
            {
                hull
            } else {
                SharedShape::cuboid(ex, ey, ez)
            }
        }
    };

    let rot_m: Matrix3<f32> = col._bounding_box._orientation;
    let q_lh = lh_matrix3_to_quat(&rot_m);
    let pose_rh = lh_to_rh_pose(&col._bounding_box._center, &q_lh);
    let groups = make_interaction_groups(col._collision_layer, col._collision_mask);
    Some((shape, pose_rh, groups))
}

/// Builds a convex hull `SharedShape` from LH vertices, falling back to `None` if degenerate.
pub fn build_convex_hull_shape(vertices_lh: &[Vector3<f32>]) -> Option<SharedShape> {
    if vertices_lh.len() < 4 {
        return None;
    }
    let pts: Vec<Vec3> = vertices_lh
        .iter()
        .filter(|v| v.x.is_finite() && v.y.is_finite() && v.z.is_finite())
        .map(|v| Vec3::new(v.x, v.y, -v.z))
        .collect();
    if pts.len() < 4 {
        return None;
    }
    SharedShape::convex_hull(&pts)
}
