use nalgebra::{Matrix3, Matrix4, Quaternion, UnitQuaternion, Vector3};
use rapier3d::prelude::{Pose, Rotation as Quat, Vec3};

/// Single LH (RustEngine3D, Y-up) <-> RH (Rapier3D, Y-up) coordinate boundary.
/// Reflection matrix F = diag(1, 1, -1) is an involution (F^-1 = F):
/// - Polar vectors (position, velocity, force, impulse): flip Z.
/// - Axial vectors (rotation axis, angular velocity, torque): flip X and Y.
/// - Quaternions (w, x, y, z): flip imaginary X and Y (same similarity F * M * F as gltf_loader.rs).

#[inline]
pub fn lh_to_rh_polar(v: &Vector3<f32>) -> Vec3 {
    Vec3::new(v.x, v.y, -v.z)
}

#[inline]
pub fn rh_to_lh_polar(v: Vec3) -> Vector3<f32> {
    Vector3::new(v.x, v.y, -v.z)
}

#[inline]
pub fn lh_to_rh_axial(v: &Vector3<f32>) -> Vec3 {
    Vec3::new(-v.x, -v.y, v.z)
}

#[inline]
pub fn rh_to_lh_axial(v: Vec3) -> Vector3<f32> {
    Vector3::new(-v.x, -v.y, v.z)
}

#[inline]
pub fn lh_to_rh_quat(q: &Quaternion<f32>) -> Quat {
    let norm = q.norm();
    let (w, i, j, k) = if norm > 1e-8 && norm.is_finite() {
        (q.w / norm, q.i / norm, q.j / norm, q.k / norm)
    } else {
        (1.0, 0.0, 0.0, 0.0)
    };
    Quat::from_xyzw(-i, -j, k, w).normalize()
}

#[inline]
pub fn rh_to_lh_quat(q: Quat) -> Quaternion<f32> {
    let nq = q.normalize();
    if nq.is_finite() {
        Quaternion::new(nq.w, -nq.x, -nq.y, nq.z)
    } else {
        Quaternion::new(1.0, 0.0, 0.0, 0.0)
    }
}

#[inline]
pub fn lh_to_rh_pose(position: &Vector3<f32>, rotation: &Quaternion<f32>) -> Pose {
    Pose::from_parts(lh_to_rh_polar(position), lh_to_rh_quat(rotation))
}

#[inline]
pub fn rh_to_lh_pose(pose: &Pose) -> (Vector3<f32>, Quaternion<f32>) {
    (rh_to_lh_polar(pose.translation), rh_to_lh_quat(pose.rotation))
}

#[inline]
pub fn lh_euler_to_quat(euler_yzx: &Vector3<f32>) -> Quaternion<f32> {
    crate::utilities::math::euler_to_quaternion(euler_yzx.x, euler_yzx.y, euler_yzx.z)
}

#[inline]
pub fn lh_quat_to_euler(q: &Quaternion<f32>) -> Vector3<f32> {
    crate::utilities::math::quaternion_to_euler(q)
}

/// Decomposes an LH 4x4 transform into `(position, rotation_quat, scale)`.
/// Orthonormalizes basis columns before converting to quaternion to avoid shear drift.
pub fn decompose_lh_matrix(m: &Matrix4<f32>) -> (Vector3<f32>, Quaternion<f32>, Vector3<f32>) {
    let pos = Vector3::new(m[(0, 3)], m[(1, 3)], m[(2, 3)]);
    let c0 = Vector3::new(m[(0, 0)], m[(1, 0)], m[(2, 0)]);
    let c1 = Vector3::new(m[(0, 1)], m[(1, 1)], m[(2, 1)]);
    let c2 = Vector3::new(m[(0, 2)], m[(1, 2)], m[(2, 2)]);

    let sx = c0.norm().max(1e-6);
    let sy = c1.norm().max(1e-6);
    let sz = c2.norm().max(1e-6);

    let x = c0 / sx;
    let y_raw = c1 / sy;
    let y = (y_raw - x * x.dot(&y_raw)).try_normalize(1e-6).unwrap_or(Vector3::y());
    let z = x.cross(&y).try_normalize(1e-6).unwrap_or(Vector3::z());

    let mut rot_mat = Matrix3::from_columns(&[x, y, z]);
    let raw_det = Matrix3::from_columns(&[c0 / sx, c1 / sy, c2 / sz]).determinant();
    let final_sz = if raw_det < 0.0 {
        rot_mat.set_column(2, &(-z));
        -sz
    } else {
        sz
    };

    let uq = UnitQuaternion::from_matrix(&rot_mat);
    let q = *uq.quaternion();
    (pos, q, Vector3::new(sx, sy, final_sz.abs()))
}

pub fn compose_lh_matrix(position: &Vector3<f32>, rotation: &Quaternion<f32>, scale: &Vector3<f32>) -> Matrix4<f32> {
    let nq = if rotation.norm_squared() > 1e-8 && rotation.norm_squared().is_finite() {
        rotation.normalize()
    } else {
        Quaternion::new(1.0, 0.0, 0.0, 0.0)
    };
    let uq = UnitQuaternion::from_quaternion(nq);
    let mut m = uq.to_homogeneous();
    m.set_column(0, &(m.column(0) * scale.x));
    m.set_column(1, &(m.column(1) * scale.y));
    m.set_column(2, &(m.column(2) * scale.z));
    m[(0, 3)] = position.x;
    m[(1, 3)] = position.y;
    m[(2, 3)] = position.z;
    m
}

#[inline]
pub fn is_finite_vec3(v: &Vector3<f32>) -> bool {
    v.x.is_finite() && v.y.is_finite() && v.z.is_finite()
}

#[inline]
pub fn clamp_vec3_magnitude(v: Vector3<f32>, max_mag: f32) -> Vector3<f32> {
    if !is_finite_vec3(&v) {
        return Vector3::zeros();
    }
    let mag_sq = v.magnitude_squared();
    let max_sq = max_mag * max_mag;
    if mag_sq > max_sq && mag_sq > 1e-12 {
        v * (max_mag / mag_sq.sqrt())
    } else {
        v
    }
}

#[inline]
pub fn lh_matrix3_to_quat(m: &Matrix3<f32>) -> Quaternion<f32> {
    let c0 = m.column(0).into_owned().try_normalize(1e-6).unwrap_or(Vector3::x());
    let c1_raw = m.column(1).into_owned().try_normalize(1e-6).unwrap_or(Vector3::y());
    let c1 = (c1_raw - c0 * c0.dot(&c1_raw)).try_normalize(1e-6).unwrap_or(Vector3::y());
    let c2 = c0.cross(&c1).try_normalize(1e-6).unwrap_or(Vector3::z());
    let ortho = Matrix3::from_columns(&[c0, c1, c2]);
    *UnitQuaternion::from_matrix(&ortho).quaternion()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_polar_axial_quat_round_trip() {
        let v = Vector3::new(1.5, -2.25, 3.75);
        assert!((rh_to_lh_polar(lh_to_rh_polar(&v)) - v).norm() < 1e-6);
        assert!((rh_to_lh_axial(lh_to_rh_axial(&v)) - v).norm() < 1e-6);

        let eulers = [
            Vector3::new(0.0, 0.0, 0.0),
            Vector3::new(0.4, -0.7, 0.25),
            Vector3::new(-1.1, 2.3, -0.8),
            Vector3::new(std::f32::consts::FRAC_PI_2 * 0.9, 1.2, 0.3),
        ];
        for e in eulers {
            let q_lh = lh_euler_to_quat(&e);
            let q_rh = lh_to_rh_quat(&q_lh);
            let q_back = rh_to_lh_quat(q_rh);
            let dot = q_lh.dot(&q_back).abs();
            assert!((dot - 1.0).abs() < 1e-5, "quat round-trip failed for {e:?}, dot={dot}");

            // Rotating a polar vector in RH must match flipping the LH-rotated vector
            let test_vec = Vector3::new(0.7, -1.3, 2.1);
            let lh_rot = UnitQuaternion::from_quaternion(q_lh.normalize()) * test_vec;
            let rh_rot = q_rh * lh_to_rh_polar(&test_vec);
            let diff = (rh_to_lh_polar(rh_rot) - lh_rot).norm();
            assert!(diff < 1e-5, "vector rotation mismatch for {e:?}, diff={diff}");
        }
    }

    #[test]
    fn test_cross_product_handedness_mapping() {
        let a = Vector3::new(1.2, -0.5, 2.3);
        let b = Vector3::new(-0.7, 1.9, 0.4);
        let lh_cross = a.cross(&b);
        let rh_cross = lh_to_rh_polar(&a).cross(lh_to_rh_polar(&b));
        assert!((rh_to_lh_axial(rh_cross) - lh_cross).norm() < 1e-5);
    }

    #[test]
    fn test_matrix_decompose_and_compose_round_trip() {
        let pos = Vector3::new(3.0, -4.5, 7.2);
        let q = lh_euler_to_quat(&Vector3::new(0.35, -1.1, 0.2));
        let scale = Vector3::new(1.2, 0.8, 1.5);
        let m = compose_lh_matrix(&pos, &q, &scale);
        let (p2, q2, s2) = decompose_lh_matrix(&m);
        assert!((p2 - pos).norm() < 1e-5);
        assert!((q2.dot(&q).abs() - 1.0).abs() < 1e-5);
        assert!((s2 - scale).norm() < 1e-5);
    }
}
