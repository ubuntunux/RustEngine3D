use crate::scene::bounding_box::BoundingBox;
use crate::utilities::math;
use nalgebra::{Vector2, Vector3, Vector4};

const HEIGHT_MAP_INVERT_TEXCOORD_Y: bool = true;

#[derive(Clone, Default)]
pub struct HeightMapData {
    _dead_zone: f32,
    _bounding_box: BoundingBox,
    _lod_count: i32,
    _width: Vec<i32>,
    _height: Vec<i32>,
    _normal_map_data: Vec<Vector3<f32>>,
    _height_map_data: Vec<Vec<f32>>,
    _initialized: bool,
    _top_view_bounding_box: BoundingBox,
    _top_view_width: i32,
    _top_view_height: i32,
    _top_view_height_map_data: Vec<f32>,
    _top_view_initialized: bool,
}

impl HeightMapData {
    pub fn is_initialized(&self) -> bool {
        self._initialized
    }

    pub fn is_top_view_initialized(&self) -> bool {
        self._top_view_initialized
    }

    pub fn clear_top_view_height_map_data(&mut self) {
        self._top_view_bounding_box = BoundingBox::default();
        self._top_view_width = 0;
        self._top_view_height = 0;
        self._top_view_height_map_data.clear();
        self._top_view_initialized = false;
    }

    pub fn initialize_top_view_height_map_data(
        &mut self,
        bounding_box: &BoundingBox,
        width: i32,
        height: i32,
        height_map_data: &[f32],
    ) {
        let pixel_count = (width.max(0) as usize).saturating_mul(height.max(0) as usize);
        if width <= 1 || height <= 1 || height_map_data.len() < pixel_count {
            self.clear_top_view_height_map_data();
            return;
        }

        self._top_view_bounding_box = bounding_box.clone();
        self._top_view_width = width;
        self._top_view_height = height;

        let min_y = bounding_box._min.y;
        let max_height = bounding_box._extents.y * 2.0;
        self._top_view_height_map_data.clear();
        self._top_view_height_map_data.reserve(pixel_count);
        for &raw_depth in height_map_data.iter().take(pixel_count) {
            if raw_depth > 0.0 {
                self._top_view_height_map_data.push(min_y + raw_depth * max_height);
            } else {
                self._top_view_height_map_data.push(f32::NEG_INFINITY);
            }
        }
        self._top_view_initialized = true;
    }

    pub fn get_top_view_texcoord(&self, pos: &Vector3<f32>) -> Vector2<f32> {
        let span_x = self._top_view_bounding_box._extents.x * 2.0;
        let span_z = self._top_view_bounding_box._extents.z * 2.0;
        if span_x <= f32::EPSILON || span_z <= f32::EPSILON {
            return Vector2::new(-1.0, -1.0);
        }
        Vector2::new(
            (pos.x - self._top_view_bounding_box._min.x) / span_x,
            if HEIGHT_MAP_INVERT_TEXCOORD_Y {
                1.0 - ((pos.z - self._top_view_bounding_box._min.z) / span_z)
            } else {
                (pos.z - self._top_view_bounding_box._min.z) / span_z
            },
        )
    }

    pub fn get_top_view_height_point(&self, pos: &Vector3<f32>) -> Option<f32> {
        if !self._top_view_initialized {
            return None;
        }
        let texcoord = self.get_top_view_texcoord(pos);
        if texcoord.x < 0.0 || texcoord.x > 1.0 || texcoord.y < 0.0 || texcoord.y > 1.0 {
            return None;
        }
        let width = self._top_view_width;
        let height = self._top_view_height;
        let pixel_x = (texcoord.x.clamp(0.0, 1.0) * (width - 1) as f32).round() as i32;
        let pixel_y = (texcoord.y.clamp(0.0, 1.0) * (height - 1) as f32).round() as i32;
        let pixel_index = (pixel_y * width + pixel_x) as usize;
        let world_y = *self._top_view_height_map_data.get(pixel_index)?;
        world_y.is_finite().then_some(world_y)
    }

    pub fn get_top_view_height_bilinear(&self, pos: &Vector3<f32>) -> Option<f32> {
        if !self._top_view_initialized {
            return None;
        }
        let texcoord = self.get_top_view_texcoord(pos);
        if texcoord.x < 0.0 || texcoord.x > 1.0 || texcoord.y < 0.0 || texcoord.y > 1.0 {
            return None;
        }
        let width = self._top_view_width;
        let height = self._top_view_height;
        let pixel_pos_x = texcoord.x.clamp(0.0, 1.0) * (width - 1) as f32;
        let pixel_pos_y = texcoord.y.clamp(0.0, 1.0) * (height - 1) as f32;
        let frac_x = pixel_pos_x.fract();
        let frac_y = pixel_pos_y.fract();
        let x0 = pixel_pos_x.floor() as i32;
        let y0 = pixel_pos_y.floor() as i32;
        let x1 = pixel_pos_x.ceil() as i32;
        let y1 = pixel_pos_y.ceil() as i32;

        let samples = [
            ((y0 * width + x0) as usize, (1.0 - frac_x) * (1.0 - frac_y)),
            ((y0 * width + x1) as usize, frac_x * (1.0 - frac_y)),
            ((y1 * width + x0) as usize, (1.0 - frac_x) * frac_y),
            ((y1 * width + x1) as usize, frac_x * frac_y),
        ];

        let mut weighted_sum = 0.0_f32;
        let mut valid_weight = 0.0_f32;
        for (idx, weight) in samples {
            if let Some(&world_y) = self._top_view_height_map_data.get(idx)
                && world_y.is_finite()
            {
                weighted_sum += world_y * weight;
                valid_weight += weight;
            }
        }

        if valid_weight > f32::EPSILON {
            Some(weighted_sum / valid_weight)
        } else {
            None
        }
    }

    /// Returns true if an overhead surface (roof, cave ceiling, cliff overhang, or canopy)
    /// exists strictly above `pos.y + min_overhead_clearance` in the CPU top-view heightmap.
    /// Requires both nearest-texel and bilinear heights to exceed the threshold so tall
    /// vertical walls do not bleed false shelter onto open ground beside them.
    pub fn is_under_top_view_cover(&self, pos: &Vector3<f32>, min_overhead_clearance: f32) -> bool {
        let threshold_y = pos.y + min_overhead_clearance.max(0.0);
        match (
            self.get_top_view_height_point(pos),
            self.get_top_view_height_bilinear(pos),
        ) {
            (Some(point_y), Some(bilinear_y)) => point_y > threshold_y && bilinear_y > threshold_y,
            _ => false,
        }
    }

    pub fn get_dead_zone(&self) -> f32 {
        self._dead_zone
    }

    pub fn get_bounding_box(&self) -> &BoundingBox {
        &self._bounding_box
    }

    pub fn get_lod_count(&self) -> usize {
        self._height_map_data.len()
    }

    pub fn get_lod_dimensions(&self, lod: usize) -> (i32, i32) {
        if lod >= self._width.len() || lod >= self._height.len() {
            return (0, 0);
        }
        (self._width[lod], self._height[lod])
    }

    pub fn get_lod_heights(&self, lod: usize) -> Option<&[f32]> {
        self._height_map_data.get(lod).map(|v| v.as_slice())
    }

    pub fn initialize_height_map_data(
        &mut self,
        bounding_box: &BoundingBox,
        width: i32,
        height: i32,
        normal_map_data: &Vec<Vector4<u8>>,
        height_map_data: &Vec<f32>,
        dead_zone: f32,
    ) {
        self._dead_zone = dead_zone;
        self._bounding_box = bounding_box.clone();
        let max_height = bounding_box._extents.y * 2.0;
        let lod_count_x = (width as f32).log2() as i32 + 1;
        let lod_count_y = (height as f32).log2() as i32 + 1;
        self._lod_count = lod_count_x.min(lod_count_y);
        assert!(2 <= self._lod_count, "lod_count must be greater than 2.");

        // generate dimension mips
        self._width.clear();
        self._height.clear();
        for lod in 0..self._lod_count {
            self._width.push(width / 2_i32.pow(lod as u32));
            self._height.push(height / 2_i32.pow(lod as u32));
        }

        // generate base height map
        let min_height = self._dead_zone - self._bounding_box._min.y;
        let mut lod_height_map_data: Vec<f32> = Vec::with_capacity((width * height) as usize);
        for y in 0..height {
            for x in 0..width {
                let pixel_index = self.convert_to_pixel_index(width, height, x, y);
                let mut height = height_map_data[pixel_index] * max_height;
                if height == 0.0 {
                    height = min_height;
                }
                lod_height_map_data.push(min_height.max(height));
            }
        }
        self._height_map_data.reserve(self._lod_count as usize);
        self._height_map_data.clear();
        self._height_map_data.push(lod_height_map_data);

        // generate height map mips
        for lod in 1..self._lod_count as usize {
            let parent_width = self._width[lod - 1];
            let parent_height = self._height[lod - 1];
            let last_height_map_data = &self._height_map_data.last().unwrap();
            let mut lod_height_map_data: Vec<f32> =
                Vec::with_capacity(((parent_width / 2) * (parent_height / 2)) as usize);
            for y in (0..parent_height).step_by(2) {
                for x in (0..parent_width).step_by(2) {
                    let tex_coord_0 = self.convert_to_pixel_index(parent_width, parent_height, x, y);
                    let tex_coord_1 = self.convert_to_pixel_index(parent_width, parent_height, x, y + 1);
                    let height_00 = last_height_map_data[tex_coord_0];
                    let height_01 = last_height_map_data[tex_coord_0 + 1];
                    let height_10 = last_height_map_data[tex_coord_1];
                    let height_11 = last_height_map_data[tex_coord_1 + 1];
                    let max_height = height_00.max(height_01.max(height_10.max(height_11)));
                    lod_height_map_data.push(max_height);
                }
            }
            self._height_map_data.push(lod_height_map_data);
        }

        // generate normal map data
        let step_size_x: f32 = self._bounding_box._extents.x * 2.0 / (width - 1) as f32;
        let step_size_z: f32 = self._bounding_box._extents.z * 2.0 / (height - 1) as f32;
        self._normal_map_data.reserve((width * height) as usize);
        self._normal_map_data.clear();
        if normal_map_data.is_empty() {
            for y in 0..height {
                for x in 0..width {
                    let height_r = self._height_map_data[0][(y * width + (x + 1).min(width - 1)) as usize];
                    let height_l = self._height_map_data[0][(y * width + (x - 1).max(0)) as usize];
                    let height_t = self._height_map_data[0][((y + 1).min(height - 1) * width + x) as usize];
                    let height_b = self._height_map_data[0][((y - 1).max(0) * width + x) as usize];

                    let vector_x: Vector3<f32> =
                        math::safe_normalize(&Vector3::new(step_size_x * 2.0, height_r - height_l, 0.0));
                    let vector_z: Vector3<f32> =
                        math::safe_normalize(&Vector3::new(0.0, height_b - height_t, step_size_z * 2.0));

                    let mut normal_map = if HEIGHT_MAP_INVERT_TEXCOORD_Y {
                        math::safe_normalize(&vector_z.cross(&vector_x))
                    } else {
                        math::safe_normalize(&vector_x.cross(&vector_z))
                    };
                    if height_r == 0.0 || height_l == 0.0 || height_t == 0.0 || height_b == 0.0 {
                        normal_map.y = 0.0;
                        math::safe_normalize_mut(&mut normal_map);
                    }
                    self._normal_map_data.push(normal_map);
                }
            }
        } else {
            for y in 0..height {
                for x in 0..width {
                    let normal_vector = normal_map_data[(y * width + x) as usize];
                    self._normal_map_data.push(math::safe_normalize(&Vector3::new(
                        normal_vector.x as f32 * 2.0 - 1.0,
                        normal_vector.y as f32 * 2.0 - 1.0,
                        normal_vector.z as f32 * 2.0 - 1.0,
                    )));
                }
            }
        }
        self._initialized = true;
    }

    pub fn convert_to_pixel_index(&self, width: i32, _height: i32, x: i32, y: i32) -> usize {
        (y * width + x) as usize
    }

    pub fn get_bilinear_pixel_pos_infos(&self, texcoord: &Vector2<f32>, lod: usize) -> (Vector4<usize>, Vector2<f32>) {
        let width = self._width[lod];
        let height = self._height[lod];
        let pixel_pos_x: f32 = 0f32.max(1f32.min(texcoord.x)) * (width - 1) as f32;
        let pixel_pos_y: f32 = 0f32.max(1f32.min(texcoord.y)) * (height - 1) as f32;
        let pixel_pos_x_frac: f32 = pixel_pos_x.fract();
        let pixel_pos_y_frac: f32 = pixel_pos_y.fract();
        let pixel_pos_x_min: i32 = pixel_pos_x as i32;
        let pixel_pos_y_min: i32 = pixel_pos_y as i32 * width;
        let pixel_pos_x_max: i32 = pixel_pos_x.ceil() as i32;
        let pixel_pos_y_max: i32 = pixel_pos_y.ceil() as i32 * width;
        let pixel_indices: Vector4<usize> = Vector4::new(
            (pixel_pos_y_min + pixel_pos_x_min) as usize,
            (pixel_pos_y_min + pixel_pos_x_max) as usize,
            (pixel_pos_y_max + pixel_pos_x_min) as usize,
            (pixel_pos_y_max + pixel_pos_x_max) as usize,
        );
        (pixel_indices, Vector2::new(pixel_pos_x_frac, pixel_pos_y_frac))
    }

    pub fn get_texcoord(&self, pos: &Vector3<f32>) -> Vector2<f32> {
        Vector2::new(
            (pos.x - &self._bounding_box._min.x) / (self._bounding_box._extents.x * 2.0),
            if HEIGHT_MAP_INVERT_TEXCOORD_Y {
                1.0 - ((pos.z - &self._bounding_box._min.z) / (self._bounding_box._extents.z * 2.0))
            } else {
                (pos.z - &self._bounding_box._min.z) / (self._bounding_box._extents.z * 2.0)
            },
        )
    }

    pub fn get_height_bilinear(&self, pos: &Vector3<f32>, lod: usize) -> f32 {
        self.get_height_bilinear_by_texcoord(&self.get_texcoord(pos), lod)
    }

    pub fn get_height_point(&self, pos: &Vector3<f32>, lod: usize) -> f32 {
        self.get_height_point_by_texcoord(&self.get_texcoord(pos), lod)
    }

    pub fn get_height_bilinear_by_texcoord(&self, texcoord: &Vector2<f32>, lod: usize) -> f32 {
        if self._initialized == false {
            return 0.0;
        }

        if texcoord.x < 0.0 || texcoord.x > 1.0 || texcoord.y < 0.0 || texcoord.y > 1.0 {
            return self._dead_zone;
        }

        let lod = lod.min(self._lod_count as usize - 1);
        let (pixel_indices, blend_factors) = self.get_bilinear_pixel_pos_infos(texcoord, lod);
        let height_map_data = &self._height_map_data[lod];
        let height: f32;
        if height_map_data[pixel_indices.x] <= self._dead_zone
            || height_map_data[pixel_indices.y] <= self._dead_zone
            || height_map_data[pixel_indices.z] <= self._dead_zone
            || height_map_data[pixel_indices.w] <= self._dead_zone
        {
            height = self._dead_zone;
        } else {
            let height_data_0 = math::lerp(
                height_map_data[pixel_indices.x],
                height_map_data[pixel_indices.y],
                blend_factors.x,
            );
            let height_data_1 = math::lerp(
                height_map_data[pixel_indices.z],
                height_map_data[pixel_indices.w],
                blend_factors.x,
            );
            height = self._bounding_box._min.y + math::lerp(height_data_0, height_data_1, blend_factors.y);
        }

        self._dead_zone.max(height)
    }

    pub fn get_height_point_by_texcoord(&self, texcoord: &Vector2<f32>, lod: usize) -> f32 {
        if self._initialized == false {
            return 0.0;
        }

        if texcoord.x < 0.0 || texcoord.x > 1.0 || texcoord.y < 0.0 || texcoord.y > 1.0 {
            return self._dead_zone;
        }

        let lod = lod.min(self._lod_count as usize - 1);
        let width = self._width[lod];
        let height = self._height[lod];
        let pixel_pos_x: i32 = (0f32.max(1f32.min(texcoord.x)) * (width as f32 - 1.0)).round() as i32;
        let pixel_pos_y: i32 = (0f32.max(1f32.min(texcoord.y)) * (height as f32 - 1.0)).round() as i32;
        let pixel_index: usize = (pixel_pos_x + pixel_pos_y * width) as usize;
        let height_map_value = self._bounding_box._min.y + self._height_map_data[lod][pixel_index];
        self._dead_zone.max(height_map_value)
    }

    pub fn get_normal_bilinear_by_texcoord(&self, texcoord: &Vector2<f32>) -> Vector3<f32> {
        if self._initialized == false || texcoord.x < 0.0 || texcoord.x > 1.0 || texcoord.y < 0.0 || texcoord.y > 1.0 {
            return Vector3::new(0.0, 1.0, 0.0);
        }

        let lod = 0;
        let (pixel_indices, blend_factors) = self.get_bilinear_pixel_pos_infos(texcoord, lod);
        let height_map_data = &self._height_map_data[lod];
        if height_map_data[pixel_indices.x] <= self._dead_zone {
            return self._normal_map_data[pixel_indices.x];
        } else if height_map_data[pixel_indices.y] <= self._dead_zone {
            return self._normal_map_data[pixel_indices.y];
        } else if height_map_data[pixel_indices.z] <= self._dead_zone {
            return self._normal_map_data[pixel_indices.z];
        } else if height_map_data[pixel_indices.w] <= self._dead_zone {
            return self._normal_map_data[pixel_indices.w];
        }

        let height_data_0: Vector3<f32> =
            self._normal_map_data[pixel_indices.x].lerp(&self._normal_map_data[pixel_indices.y], blend_factors.x);
        let height_data_1: Vector3<f32> =
            self._normal_map_data[pixel_indices.z].lerp(&self._normal_map_data[pixel_indices.w], blend_factors.x);
        math::safe_normalize(&height_data_0.lerp(&height_data_1, blend_factors.y))
    }

    pub fn get_normal_point_by_texcoord(&self, texcoord: &Vector2<f32>) -> Vector3<f32> {
        if self._initialized == false || texcoord.x < 0.0 || texcoord.x > 1.0 || texcoord.y < 0.0 || texcoord.y > 1.0 {
            return Vector3::new(0.0, 1.0, 0.0);
        }

        let lod = 0;
        let width = self._width[lod];
        let height = self._height[lod];
        let pixel_pos_x: i32 = (0f32.max(1f32.min(texcoord.x)) * (width as f32 - 1.0)).round() as i32;
        let pixel_pos_y: i32 = (0f32.max(1f32.min(texcoord.y)) * (height as f32 - 1.0)).round() as i32;
        let pixel_index: usize = (pixel_pos_x + pixel_pos_y * width) as usize;
        self._normal_map_data[pixel_index]
    }

    pub fn get_normal_point(&self, pos: &Vector3<f32>) -> Vector3<f32> {
        self.get_normal_point_by_texcoord(&self.get_texcoord(pos))
    }

    pub fn get_normal_bilinear(&self, pos: &Vector3<f32>) -> Vector3<f32> {
        self.get_normal_bilinear_by_texcoord(&self.get_texcoord(pos))
    }

    pub fn get_collision_point(
        &self,
        start_pos: &Vector3<f32>,
        move_dir: &Vector3<f32>,
        mut limit_dist: f32,
        padding: f32,
        collision_point: &mut Vector3<f32>,
    ) -> bool {
        if self._initialized == false {
            return false;
        }

        let bound_box_width: f32 = self._bounding_box._extents.x * 2.0;
        let bound_box_height: f32 = self._bounding_box._extents.z * 2.0;
        let max_ray_dist: f32 = self._bounding_box._mag_xz;
        if limit_dist < 0.0 || max_ray_dist < limit_dist {
            limit_dist = max_ray_dist;
        }

        let side_x: f32 = move_dir.x.abs() * limit_dist;
        let side_z: f32 = move_dir.z.abs() * limit_dist;
        let inv_lod_x: usize = if 0.0 < side_x {
            (bound_box_width / side_x).log2().floor() as usize
        } else {
            0
        };
        let inv_lod_z: usize = if 0.0 < side_z {
            (bound_box_height / side_z).log2().floor() as usize
        } else {
            0
        };
        let max_lod: usize = if 2 <= self._lod_count {
            (self._lod_count - 2) as usize
        } else {
            0
        };
        let mut lod: usize = max_lod - max_lod.min(inv_lod_x.min(inv_lod_z));

        collision_point.clone_from(start_pos);
        let mut ray_point: Vector3<f32> = start_pos.clone();
        let mut ray_point_prev: Vector3<f32> = start_pos.clone();

        let step_x: f32 =
            (bound_box_width / self._width[lod] as f32) / if move_dir.x != 0.0 { move_dir.x.abs() } else { 1.0 };
        let step_z: f32 =
            (bound_box_height / self._height[lod] as f32) / if move_dir.z != 0.0 { move_dir.z.abs() } else { 1.0 };
        let mut step: f32 = step_x.min(step_z);

        let mut distance: f32 = 0.0;
        let mut distance_prev: f32 = 0.0;
        let mut collided = false;
        let mut debug_loop_count: i32 = 0;
        let mut height_value: f32 = start_pos.y;
        let mut height_value_prev: f32;
        let loop_count_limit_x = (max_ray_dist / bound_box_width * self._width[0] as f32) as i32;
        let loop_count_limit_y = (max_ray_dist / bound_box_height * self._height[0] as f32) as i32;
        let limit_loop_count: i32 = loop_count_limit_x.max(loop_count_limit_y);
        while debug_loop_count < limit_loop_count {
            debug_loop_count += 1;

            height_value_prev = height_value;
            height_value = if 0 == lod {
                self.get_height_bilinear(&ray_point, lod)
            } else {
                self.get_height_point(&ray_point, lod)
            };

            if ray_point.y <= height_value {
                collision_point.clone_from(&ray_point_prev);
                collided = true;

                if lod == 0 {
                    // calculate collision point
                    let height_delta = height_value - height_value_prev;
                    let height_diff = ray_point.y - ray_point_prev.y;
                    let height_offset = ray_point_prev.y - height_value_prev;
                    let step_xz = math::get_norm_xz(&(ray_point - ray_point_prev));
                    let mut x = if height_delta != height_diff {
                        (height_offset * step_xz) / (height_delta - height_diff)
                    } else {
                        0.0
                    };
                    if 0.0 != step_xz {
                        x /= step_xz;
                    }
                    x = x.clamp(0.0, 1.0);
                    *collision_point = ray_point_prev.lerp(&ray_point, x);
                    break;
                }

                // collided and go to higher lod
                ray_point.clone_from(&ray_point_prev);
                distance = distance_prev;
                step *= 0.5;
                if 0 < lod {
                    lod -= 1;
                }
                continue;
            }

            // reset
            collided = false;

            // next step
            ray_point_prev.clone_from(&ray_point);
            distance_prev = distance;
            distance += step;
            ray_point = start_pos + move_dir * distance;

            // arrive in goal
            if limit_dist <= distance_prev
                || ray_point_prev.x < self._bounding_box._min.x
                || ray_point_prev.z < self._bounding_box._min.z
                || self._bounding_box._max.x < ray_point_prev.x
                || self._bounding_box._max.z < ray_point_prev.z
            {
                break;
            }
        }

        if collided && 0.0 != padding {
            *collision_point += self.get_normal_bilinear(&collision_point) * padding;
        }

        //log::info!("\t[{:?}] Finish! collided: {:?}, lod: {:?}, start_pos: {:?}, collision_point: {:?}, move_dir: {:?}, dist: {:?}", debug_loop_count, collided, lod, start_pos, collision_point, move_dir, (start_pos - &*collision_point).norm());
        collided
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_top_view_height_map_cover_and_wall_bleed_prevention() {
        let mut hm = HeightMapData::default();
        assert!(!hm.is_top_view_initialized());
        assert_eq!(hm.get_top_view_height_point(&Vector3::zeros()), None);
        assert_eq!(hm.get_top_view_height_bilinear(&Vector3::zeros()), None);
        assert!(!hm.is_under_top_view_cover(&Vector3::zeros(), 1.2));

        // 8x8 top-view heightmap spanning X in [0, 7], Z in [0, 7], Y in [-1, 19] (span = 20m)
        let bbox = BoundingBox::create_bounding_box(&Vector3::new(0.0, -1.0, 0.0), &Vector3::new(7.0, 19.0, 7.0));
        let width = 8_i32;
        let height = 8_i32;
        let ground_depth = (0.0 - (-1.0)) / 20.0; // world Y = 0.0
        let roof_depth = (4.0 - (-1.0)) / 20.0; // world Y = 4.0
        let wall_depth = (12.0 - (-1.0)) / 20.0; // world Y = 12.0
        let mut raw = vec![ground_depth; (width * height) as usize];

        // Roof patch covering pixels x in 2..=4, y in 2..=4
        for py in 2..=4 {
            for px in 2..=4 {
                raw[(py * width + px) as usize] = roof_depth;
            }
        }
        // Tall vertical cliff/wall at px = 6, py in 0..=7
        for py in 0..height {
            raw[(py * width + 6) as usize] = wall_depth;
        }
        // Empty sky pixel at (0, 0)
        raw[0] = 0.0;

        hm.initialize_top_view_height_map_data(&bbox, width, height, &raw);
        assert!(hm.is_top_view_initialized());

        // Pixel (px=3, py=3) corresponds to world x=3.0, z=4.0 (since HEIGHT_MAP_INVERT_TEXCOORD_Y = true -> z = 7 - 3)
        let under_roof = Vector3::new(3.0, 0.0, 4.0);
        assert!((hm.get_top_view_height_point(&under_roof).unwrap() - 4.0).abs() < 1e-4);
        assert!((hm.get_top_view_height_bilinear(&under_roof).unwrap() - 4.0).abs() < 1e-4);
        assert!(hm.is_under_top_view_cover(&under_roof, 1.2));

        // Standing ON TOP of the roof (Y = 4.0) is NOT sheltered
        let on_roof = Vector3::new(3.0, 4.0, 4.0);
        assert!(!hm.is_under_top_view_cover(&on_roof, 1.2));

        // Open ground (px=1, py=5 -> x=1.0, z=2.0) is NOT sheltered
        let open_ground = Vector3::new(1.0, 0.0, 2.0);
        assert!((hm.get_top_view_height_point(&open_ground).unwrap() - 0.0).abs() < 1e-4);
        assert!(!hm.is_under_top_view_cover(&open_ground, 1.2));

        // Standing 0.25m outside a 12m vertical wall (x=5.25 -> nearest pixel is px=5 ground, bilinear blends toward 12m)
        let beside_tall_wall = Vector3::new(5.25, 0.0, 2.0);
        assert!(hm.get_top_view_height_bilinear(&beside_tall_wall).unwrap() > 2.0);
        assert!((hm.get_top_view_height_point(&beside_tall_wall).unwrap() - 0.0).abs() < 1e-4);
        assert!(
            !hm.is_under_top_view_cover(&beside_tall_wall, 1.2),
            "tall vertical wall must not bleed false shelter onto adjacent open ground"
        );

        // Empty sky pixel (px=0, py=0 -> x=0.0, z=7.0) returns None and false
        let empty_sky = Vector3::new(0.0, 0.0, 7.0);
        assert_eq!(hm.get_top_view_height_point(&empty_sky), None);
        assert!(!hm.is_under_top_view_cover(&empty_sky, 1.2));

        // Out of bounds returns None and false
        let out_of_bounds = Vector3::new(100.0, 0.0, 100.0);
        assert_eq!(hm.get_top_view_height_point(&out_of_bounds), None);
        assert!(!hm.is_under_top_view_cover(&out_of_bounds, 1.2));

        // Clear resets top-view state cleanly
        hm.clear_top_view_height_map_data();
        assert!(!hm.is_top_view_initialized());
        assert!(!hm.is_under_top_view_cover(&under_roof, 1.2));
    }

    #[test]
    fn test_get_bounding_box_matches_initialized_bounds() {
        let mut hm = HeightMapData::default();
        let bbox = BoundingBox::create_bounding_box(&Vector3::new(-12.0, -2.0, -8.0), &Vector3::new(24.0, 14.0, 32.0));
        let raw = vec![0.25_f32; 4 * 4];
        hm.initialize_height_map_data(&bbox, 4, 4, &Vec::new(), &raw, -5.0);
        assert_eq!(hm.get_bounding_box()._min, bbox._min);
        assert_eq!(hm.get_bounding_box()._max, bbox._max);
    }
}
