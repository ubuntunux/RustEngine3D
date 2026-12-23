use std::collections::HashMap;

use nalgebra::Vector2;
use swash::scale::image::Image as SwashImage;
use swash::scale::{Render, ScaleContext, Source};
use swash::shape::ShapeContext;
use swash::zeno::Format;
use swash::{CacheKey, FontRef};

use crate::scene::font::FontData;

pub const DYNAMIC_FONT_ATLAS_SIZE: u32 = 2048;
pub const DYNAMIC_FONT_CELL_SIZE: u32 = 64;
pub const DYNAMIC_FONT_GLYPH_PADDING: u32 = 1;
pub const DYNAMIC_FONT_MIN_PIXEL_SIZE: u16 = 6;
pub const DYNAMIC_FONT_MAX_PIXEL_SIZE: u16 = 128;
pub const DYNAMIC_FONT_DEFAULT_PREWARM_SIZE: u16 = 16;
pub const MAX_DYNAMIC_GLYPHS: usize = 16384;
const SHELF_HEIGHT_TOLERANCE: u32 = 8;
const MIN_SHELF_HEIGHT: u32 = 8;
const MAX_LINE_HEIGHT_RATIO: f32 = 1.25;
const THIN_FONT_VISUAL_SCALE: f32 = 1.10;
const THIN_FONT_SUPERSAMPLE_4X_MAX_PX: f32 = 64.0;
const THIN_FONT_DILATE_SUBPX_RADIUS: i32 = 1;
const THIN_FONT_ADVANCE_PADDING_RATIO: f32 = 0.025;
const THIN_FONT_ALPHA_GAMMA: f32 = 0.90;
const THIN_FONT_ALPHA_CONTRAST: f32 = 0.45;

fn build_alpha_lut(gamma: f32, contrast: f32) -> [u8; 256] {
    let mut lut = [0u8; 256];
    for (i, slot) in lut.iter_mut().enumerate() {
        *slot = if i == 0 {
            0
        } else if i == 255 {
            255
        } else {
            let x = i as f32 / 255.0;
            let g = if (gamma - 1.0).abs() > 1e-4 { x.powf(gamma) } else { x };
            let v = if contrast > 0.0 {
                let sm = g * g * (3.0 - 2.0 * g);
                g * (1.0 - contrast) + sm * contrast
            } else {
                g
            };
            (v * 255.0).round().clamp(0.0, 255.0) as u8
        };
    }
    lut
}

#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct RasterizedGlyphMetric {
    pub _uv_min: Vector2<f32>,
    pub _uv_max: Vector2<f32>,
    pub _placement_left: f32,
    pub _placement_top: f32,
    pub _pixel_width: f32,
    pub _pixel_height: f32,
    pub _advance_x: f32,
}

#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct FontLineMetrics {
    pub _ascent: f32,
    pub _descent: f32,
    pub _line_height: f32,
    pub _baseline_offset: f32,
}

#[derive(Clone, Copy, Debug)]
struct AtlasShelf {
    _y: u32,
    _height: u32,
    _cursor_x: u32,
}

pub struct DynamicFontAtlas {
    pub _font_name: String,
    pub _font_bytes: Vec<u8>,
    pub _font_offset: u32,
    pub _font_cache_key: CacheKey,
    pub _atlas_width: u32,
    pub _atlas_height: u32,
    pub _pixels: Vec<u8>,
    _shelves: Vec<AtlasShelf>,
    _next_shelf_y: u32,
    pub _glyph_map: HashMap<(char, u16), RasterizedGlyphMetric>,
    _line_metrics_cache: HashMap<u16, FontLineMetrics>,
    _kern_cache: HashMap<(char, char), f32>,
    _scale_context: ScaleContext,
    _shape_context: ShapeContext,
    _scratch_image: SwashImage,
    _visual_scale: f32,
    _supersample_embolden: bool,
    _advance_padding_ratio: f32,
    _alpha_gamma: f32,
    _alpha_contrast: f32,
    _alpha_lut: [u8; 256],
    pub _generation: u64,
    pub _is_dirty: bool,
    pub _dirty_min_x: u32,
    pub _dirty_min_y: u32,
    pub _dirty_max_x: u32,
    pub _dirty_max_y: u32,
}

impl DynamicFontAtlas {
    pub fn quantize_pixel_size(em_scale: f32) -> u16 {
        em_scale.round().clamp(DYNAMIC_FONT_MIN_PIXEL_SIZE as f32, DYNAMIC_FONT_MAX_PIXEL_SIZE as f32) as u16
    }

    pub fn create_dynamic_font_atlas(font_name: &str, font_bytes: Vec<u8>) -> DynamicFontAtlas {
        let atlas_w = DYNAMIC_FONT_ATLAS_SIZE;
        let atlas_h = DYNAMIC_FONT_ATLAS_SIZE;

        let (font_offset, font_cache_key) =
            FontRef::from_index(&font_bytes, 0).map(|f| (f.offset, f.key)).unwrap_or_else(|| (0, CacheKey::new()));

        let is_thin_handwritten = font_name.contains("PoorStory");
        let (visual_scale, supersample_embolden, advance_padding_ratio, alpha_gamma, alpha_contrast) =
            if is_thin_handwritten {
                (
                    THIN_FONT_VISUAL_SCALE,
                    true,
                    THIN_FONT_ADVANCE_PADDING_RATIO,
                    THIN_FONT_ALPHA_GAMMA,
                    THIN_FONT_ALPHA_CONTRAST,
                )
            } else {
                (1.0, false, 0.0, 1.0, 0.0)
            };
        let alpha_lut = build_alpha_lut(alpha_gamma, alpha_contrast);

        DynamicFontAtlas {
            _font_name: font_name.to_string(),
            _font_bytes: font_bytes,
            _font_offset: font_offset,
            _font_cache_key: font_cache_key,
            _atlas_width: atlas_w,
            _atlas_height: atlas_h,
            _pixels: vec![0u8; (atlas_w * atlas_h) as usize],
            _shelves: Vec::with_capacity(64),
            _next_shelf_y: 0,
            _glyph_map: HashMap::with_capacity(512),
            _line_metrics_cache: HashMap::with_capacity(16),
            _kern_cache: HashMap::with_capacity(256),
            _scale_context: ScaleContext::new(),
            _shape_context: ShapeContext::new(),
            _scratch_image: SwashImage::new(),
            _visual_scale: visual_scale,
            _supersample_embolden: supersample_embolden,
            _advance_padding_ratio: advance_padding_ratio,
            _alpha_gamma: alpha_gamma,
            _alpha_contrast: alpha_contrast,
            _alpha_lut: alpha_lut,
            _generation: 1,
            _is_dirty: true,
            _dirty_min_x: 0,
            _dirty_min_y: 0,
            _dirty_max_x: atlas_w,
            _dirty_max_y: atlas_h,
        }
    }

    fn font_ref(&self) -> Option<FontRef<'_>> {
        if self._font_bytes.is_empty() {
            return None;
        }
        Some(FontRef {
            data: &self._font_bytes,
            offset: self._font_offset,
            key: self._font_cache_key,
        })
    }

    fn effective_size_f(&self, clamped_size: u16) -> f32 {
        (clamped_size as f32) * self._visual_scale
    }

    pub fn get_generation(&self) -> u64 {
        self._generation
    }

    pub fn clear_atlas(&mut self) {
        self._pixels.fill(0);
        self._shelves.clear();
        self._next_shelf_y = 0;
        self._glyph_map.clear();
        self._generation = self._generation.wrapping_add(1);
        self.mark_all_dirty();
    }

    pub fn get_line_metrics(&mut self, px_size: u16) -> FontLineMetrics {
        let clamped_size = px_size.clamp(DYNAMIC_FONT_MIN_PIXEL_SIZE, DYNAMIC_FONT_MAX_PIXEL_SIZE);
        if let Some(&cached) = self._line_metrics_cache.get(&clamped_size) {
            return cached;
        }

        let size_f = self.effective_size_f(clamped_size);
        let metrics = if let Some(font) = self.font_ref() {
            let m = font.metrics(&[]).scale(size_f);
            let ascent = m.ascent.max(size_f * 0.7);
            let descent = m.descent.max(size_f * 0.15);
            let raw_height = (ascent + descent).max(size_f);
            let line_height = raw_height.min(size_f * MAX_LINE_HEIGHT_RATIO).ceil();
            let baseline_offset = ((line_height + ascent - descent) * 0.5).round();
            FontLineMetrics {
                _ascent: ascent,
                _descent: descent,
                _line_height: line_height,
                _baseline_offset: baseline_offset,
            }
        } else {
            FontLineMetrics {
                _ascent: (size_f * 0.8).round(),
                _descent: (size_f * 0.2).round(),
                _line_height: size_f.ceil(),
                _baseline_offset: (size_f * 0.8).round(),
            }
        };

        self._line_metrics_cache.insert(clamped_size, metrics);
        metrics
    }

    pub fn get_kerning(&mut self, prev_ch: char, ch: char, px_size: u16) -> f32 {
        if prev_ch == ' '
            || ch == ' '
            || prev_ch.is_control()
            || ch.is_control()
            || FontData::is_fullwidth(prev_ch)
            || FontData::is_fullwidth(ch)
        {
            return 0.0;
        }

        let clamped_size = px_size.clamp(DYNAMIC_FONT_MIN_PIXEL_SIZE, DYNAMIC_FONT_MAX_PIXEL_SIZE);
        let size_f = self.effective_size_f(clamped_size);
        if let Some(&kern_em) = self._kern_cache.get(&(prev_ch, ch)) {
            return kern_em * size_f;
        }

        let kern_em = if !self._font_bytes.is_empty() {
            let font = FontRef {
                data: &self._font_bytes,
                offset: self._font_offset,
                key: self._font_cache_key,
            };
            let charmap = font.charmap();
            let gid0 = charmap.map(prev_ch);
            let gid1 = charmap.map(ch);
            if gid0 == 0 || gid1 == 0 {
                0.0
            } else {
                let base_adv0 = font.glyph_metrics(&[]).scale(1.0).advance_width(gid0);
                let mut shaper = self._shape_context.builder(font).size(1.0).build();
                let mut pair_buf = [0u8; 8];
                let mut len = 0usize;
                len += prev_ch.encode_utf8(&mut pair_buf[len..]).len();
                len += ch.encode_utf8(&mut pair_buf[len..]).len();
                if let Ok(pair_str) = std::str::from_utf8(&pair_buf[..len]) {
                    shaper.add_str(pair_str);
                }
                let mut shaped_adv0 = base_adv0;
                let mut glyph_count = 0usize;
                shaper.shape_with(|cluster| {
                    for g in cluster.glyphs {
                        if glyph_count == 0 {
                            shaped_adv0 = g.advance;
                        }
                        glyph_count += 1;
                    }
                });
                if glyph_count == 2 {
                    let delta = shaped_adv0 - base_adv0;
                    if delta.abs() > 1e-4 { delta } else { 0.0 }
                } else {
                    0.0
                }
            }
        } else {
            0.0
        };

        self._kern_cache.insert((prev_ch, ch), kern_em);
        kern_em * size_f
    }

    fn allocate_rect(&mut self, padded_w: u32, padded_h: u32) -> Option<(u32, u32)> {
        if padded_w > self._atlas_width || padded_h > self._atlas_height {
            return None;
        }

        // Prefer an existing shelf whose height tightly fits padded_h
        for shelf in self._shelves.iter_mut() {
            if padded_h <= shelf._height
                && shelf._height <= padded_h.saturating_add(SHELF_HEIGHT_TOLERANCE)
                && shelf._cursor_x + padded_w <= self._atlas_width
            {
                let x = shelf._cursor_x;
                let y = shelf._y;
                shelf._cursor_x += padded_w;
                return Some((x, y));
            }
        }

        // Otherwise open a new shelf
        let shelf_h = padded_h.max(MIN_SHELF_HEIGHT);
        if self._next_shelf_y + shelf_h <= self._atlas_height {
            let y = self._next_shelf_y;
            self._next_shelf_y += shelf_h;
            self._shelves.push(AtlasShelf {
                _y: y,
                _height: shelf_h,
                _cursor_x: padded_w,
            });
            return Some((0, y));
        }

        // Last resort before clearing: any shelf that can fit padded_h regardless of slack
        for shelf in self._shelves.iter_mut() {
            if padded_h <= shelf._height && shelf._cursor_x + padded_w <= self._atlas_width {
                let x = shelf._cursor_x;
                let y = shelf._y;
                shelf._cursor_x += padded_w;
                return Some((x, y));
            }
        }

        None
    }

    fn expand_dirty_rect(&mut self, x: u32, y: u32, w: u32, h: u32) {
        if w == 0 || h == 0 {
            return;
        }
        if self._is_dirty {
            self._dirty_min_x = self._dirty_min_x.min(x);
            self._dirty_min_y = self._dirty_min_y.min(y);
            self._dirty_max_x = self._dirty_max_x.max(x + w);
            self._dirty_max_y = self._dirty_max_y.max(y + h);
        } else {
            self._dirty_min_x = x;
            self._dirty_min_y = y;
            self._dirty_max_x = x + w;
            self._dirty_max_y = y + h;
            self._is_dirty = true;
        }
    }

    pub fn get_or_create_glyph_at_size(&mut self, ch: char, px_size: u16) -> Option<RasterizedGlyphMetric> {
        let clamped_size = px_size.clamp(DYNAMIC_FONT_MIN_PIXEL_SIZE, DYNAMIC_FONT_MAX_PIXEL_SIZE);
        let key = (ch, clamped_size);
        if let Some(&metric) = self._glyph_map.get(&key) {
            return Some(metric);
        }

        if self._font_bytes.is_empty() {
            return None;
        }
        let font = FontRef {
            data: &self._font_bytes,
            offset: self._font_offset,
            key: self._font_cache_key,
        };
        let size_f = self.effective_size_f(clamped_size);
        let glyph_id = font.charmap().map(ch);
        let raw_advance = font.glyph_metrics(&[]).scale(size_f).advance_width(glyph_id);
        let fallback_advance = if FontData::is_fullwidth(ch) {
            size_f
        } else {
            size_f * 0.5
        };
        let base_advance = if raw_advance > 0.0 {
            raw_advance
        } else {
            fallback_advance
        };
        let advance_x = if ch == ' ' || ch.is_whitespace() || self._advance_padding_ratio <= 0.0 {
            base_advance
        } else {
            base_advance + size_f * self._advance_padding_ratio
        };

        if ch == ' ' || ch.is_whitespace() {
            let metric = RasterizedGlyphMetric {
                _uv_min: Vector2::zeros(),
                _uv_max: Vector2::zeros(),
                _placement_left: 0.0,
                _placement_top: 0.0,
                _pixel_width: 0.0,
                _pixel_height: 0.0,
                _advance_x: advance_x,
            };
            self._glyph_map.insert(key, metric);
            return Some(metric);
        }

        self._scratch_image.clear();
        let ss: i32 = if self._supersample_embolden {
            if size_f <= THIN_FONT_SUPERSAMPLE_4X_MAX_PX {
                4
            } else {
                2
            }
        } else {
            1
        };
        let render_size_f = size_f * ss as f32;
        let use_hinting = !self._supersample_embolden;
        let rendered = {
            let mut scaler = self._scale_context.builder(font).size(render_size_f).hint(use_hinting).build();
            Render::new(&[Source::Outline]).format(Format::Alpha).render_into(
                &mut scaler,
                glyph_id,
                &mut self._scratch_image,
            )
        };

        if !rendered || self._scratch_image.placement.width == 0 || self._scratch_image.placement.height == 0 {
            let metric = RasterizedGlyphMetric {
                _uv_min: Vector2::zeros(),
                _uv_max: Vector2::zeros(),
                _placement_left: 0.0,
                _placement_top: 0.0,
                _pixel_width: 0.0,
                _pixel_height: 0.0,
                _advance_x: advance_x,
            };
            self._glyph_map.insert(key, metric);
            return Some(metric);
        }

        let src_w = self._scratch_image.placement.width;
        let src_h = self._scratch_image.placement.height;
        let (gw, gh, p_left, p_top, ss_dil_data) = if self._supersample_embolden {
            let r = THIN_FONT_DILATE_SUBPX_RADIUS;
            let src_w_i = src_w as i32;
            let src_h_i = src_h as i32;
            let dil_w = src_w_i + 2 * r;
            let dil_h = src_h_i + 2 * r;
            let dil_w_usize = dil_w as usize;
            let src_w_usize = src_w as usize;

            // Separable 2-pass morphological max dilation in supersampled space
            let mut horiz = vec![0u8; (dil_w * src_h_i) as usize];
            for y in 0..src_h_i {
                let src_row = (y as usize) * src_w_usize;
                let dst_row = (y as usize) * dil_w_usize;
                for x in 0..dil_w {
                    let sx_lo = (x - 2 * r).max(0);
                    let sx_hi = x.min(src_w_i - 1);
                    let mut m = 0u8;
                    for sx in sx_lo..=sx_hi {
                        let v = self._scratch_image.data.get(src_row + sx as usize).copied().unwrap_or(0);
                        if v > m {
                            m = v;
                        }
                    }
                    horiz[dst_row + x as usize] = m;
                }
            }

            let mut dil = vec![0u8; (dil_w * dil_h) as usize];
            for y in 0..dil_h {
                let sy_lo = (y - 2 * r).max(0);
                let sy_hi = y.min(src_h_i - 1);
                let dst_row = (y as usize) * dil_w_usize;
                for x in 0..dil_w {
                    let x_usize = x as usize;
                    let mut m = 0u8;
                    for sy in sy_lo..=sy_hi {
                        let v = horiz[(sy as usize) * dil_w_usize + x_usize];
                        if v > m {
                            m = v;
                        }
                    }
                    dil[dst_row + x_usize] = m;
                }
            }

            let dil_left_ss = self._scratch_image.placement.left - r;
            let dil_y_min_ss = -self._scratch_image.placement.top - r;
            let dst_left = dil_left_ss.div_euclid(ss);
            let dst_right = (dil_left_ss + dil_w + ss - 1).div_euclid(ss);
            let dst_y_min = dil_y_min_ss.div_euclid(ss);
            let dst_y_max = (dil_y_min_ss + dil_h + ss - 1).div_euclid(ss);
            let gw = (dst_right - dst_left).max(1) as u32;
            let gh = (dst_y_max - dst_y_min).max(1) as u32;
            let p_left = dst_left as f32;
            let p_top = (-dst_y_min) as f32;
            (
                gw,
                gh,
                p_left,
                p_top,
                Some((dil, dil_w, dil_h, dil_left_ss, dil_y_min_ss, dst_left, dst_y_min)),
            )
        } else {
            (
                src_w,
                src_h,
                self._scratch_image.placement.left as f32,
                self._scratch_image.placement.top as f32,
                None,
            )
        };

        let pad = DYNAMIC_FONT_GLYPH_PADDING;
        let padded_w = gw + pad * 2;
        let padded_h = gh + pad * 2;

        if self._glyph_map.len() >= MAX_DYNAMIC_GLYPHS {
            log::warn!(
                "DynamicFontAtlas glyph capacity reached ({}), resetting atlas ({})",
                MAX_DYNAMIC_GLYPHS,
                self._font_name
            );
            self.clear_atlas();
        }

        let (slot_x, slot_y) = match self.allocate_rect(padded_w, padded_h) {
            Some(pos) => pos,
            None => {
                log::warn!(
                    "DynamicFontAtlas full ({}x{}), resetting atlas ({})",
                    self._atlas_width,
                    self._atlas_height,
                    self._font_name
                );
                self.clear_atlas();
                self.allocate_rect(padded_w, padded_h)?
            }
        };

        let atlas_w = self._atlas_width as usize;
        let gx = (slot_x + pad) as usize;
        let gy = (slot_y + pad) as usize;
        let gw_usize = gw as usize;
        let gh_usize = gh as usize;

        let use_alpha_lut = (self._alpha_gamma - 1.0).abs() > 1e-4 || self._alpha_contrast > 1e-4;
        if let Some((dil, dil_w, dil_h, dil_left_ss, dil_y_min_ss, dst_left, dst_y_min)) = ss_dil_data {
            let area = (ss * ss) as u32;
            let half_area = area / 2;
            let dil_w_usize = dil_w as usize;
            for dy in 0..gh_usize {
                let dst_start = (gy + dy) * atlas_w + gx;
                if dst_start + gw_usize > self._pixels.len() {
                    continue;
                }
                let base_y = (dst_y_min + dy as i32) * ss - dil_y_min_ss;
                for dx in 0..gw_usize {
                    let base_x = (dst_left + dx as i32) * ss - dil_left_ss;
                    let mut sum = 0u32;
                    for sy in 0..ss {
                        let py = base_y + sy;
                        if py < 0 || py >= dil_h {
                            continue;
                        }
                        let row_off = (py as usize) * dil_w_usize;
                        for sx in 0..ss {
                            let px = base_x + sx;
                            if px >= 0 && px < dil_w {
                                sum += dil[row_off + px as usize] as u32;
                            }
                        }
                    }
                    let avg = ((sum + half_area) / area).min(255) as u8;
                    self._pixels[dst_start + dx] = if use_alpha_lut {
                        self._alpha_lut[avg as usize]
                    } else {
                        avg
                    };
                }
            }
        } else {
            for row in 0..gh_usize {
                let dst_start = (gy + row) * atlas_w + gx;
                let src_start = row * gw_usize;
                let src_end = src_start + gw_usize;
                if src_end <= self._scratch_image.data.len() && dst_start + gw_usize <= self._pixels.len() {
                    if use_alpha_lut {
                        for (dst, &src) in self._pixels[dst_start..dst_start + gw_usize]
                            .iter_mut()
                            .zip(&self._scratch_image.data[src_start..src_end])
                        {
                            *dst = self._alpha_lut[src as usize];
                        }
                    } else {
                        self._pixels[dst_start..dst_start + gw_usize]
                            .copy_from_slice(&self._scratch_image.data[src_start..src_end]);
                    }
                }
            }
        }

        self.expand_dirty_rect(slot_x, slot_y, padded_w, padded_h);

        let inv_w = 1.0 / self._atlas_width as f32;
        let inv_h = 1.0 / self._atlas_height as f32;
        let metric = RasterizedGlyphMetric {
            _uv_min: Vector2::new(gx as f32 * inv_w, gy as f32 * inv_h),
            _uv_max: Vector2::new((gx + gw_usize) as f32 * inv_w, (gy + gh_usize) as f32 * inv_h),
            _placement_left: p_left,
            _placement_top: p_top,
            _pixel_width: gw as f32,
            _pixel_height: gh as f32,
            _advance_x: advance_x,
        };

        self._glyph_map.insert(key, metric);
        Some(metric)
    }

    pub fn get_glyph_metric_at_size(&self, ch: char, px_size: u16) -> Option<RasterizedGlyphMetric> {
        let clamped_size = px_size.clamp(DYNAMIC_FONT_MIN_PIXEL_SIZE, DYNAMIC_FONT_MAX_PIXEL_SIZE);
        self._glyph_map.get(&(ch, clamped_size)).copied()
    }

    pub fn prewarm_ascii(&mut self) {
        self.prewarm_ascii_at_size(DYNAMIC_FONT_DEFAULT_PREWARM_SIZE);
    }

    pub fn prewarm_ascii_at_size(&mut self, px_size: u16) {
        self.get_or_create_glyph_at_size(' ', px_size);
        for cp in 33u32..=126u32 {
            if let Some(ch) = char::from_u32(cp) {
                self.get_or_create_glyph_at_size(ch, px_size);
            }
        }
    }

    pub fn get_dirty_rect(&self) -> Option<(u32, u32, u32, u32)> {
        if self._is_dirty && self._dirty_max_x > self._dirty_min_x && self._dirty_max_y > self._dirty_min_y {
            Some((
                self._dirty_min_x,
                self._dirty_min_y,
                self._dirty_max_x - self._dirty_min_x,
                self._dirty_max_y - self._dirty_min_y,
            ))
        } else {
            None
        }
    }

    pub fn clear_dirty(&mut self) {
        self._is_dirty = false;
        self._dirty_min_x = u32::MAX;
        self._dirty_min_y = u32::MAX;
        self._dirty_max_x = 0;
        self._dirty_max_y = 0;
    }

    pub fn mark_all_dirty(&mut self) {
        self._dirty_min_x = 0;
        self._dirty_min_y = 0;
        self._dirty_max_x = self._atlas_width;
        self._dirty_max_y = self._atlas_height;
        self._is_dirty = true;
    }
}

#[cfg(test)]
mod tests {
    use std::path::PathBuf;

    use super::*;
    use crate::utilities::system::newRcRefCell;

    fn resolve_root() -> PathBuf {
        if PathBuf::from("resources").exists() {
            PathBuf::from(".")
        } else {
            PathBuf::from("..")
        }
    }

    #[test]
    fn test_dynamic_font_atlas_creation_and_ascii_prewarm() {
        let root = resolve_root();
        let ttf_path = root.join("resources/engine_resources/externals/fonts/D2Coding-Regular.ttf");
        if !ttf_path.exists() {
            return;
        }

        let font_bytes = std::fs::read(&ttf_path).expect("Failed to read test font");
        let mut atlas = DynamicFontAtlas::create_dynamic_font_atlas("D2Coding-Regular", font_bytes);
        atlas.prewarm_ascii();

        // 1 (space) + 94 (ASCII 33..=126) = 95 characters
        assert_eq!(atlas._glyph_map.len(), 95);
        assert!(atlas.get_glyph_metric_at_size(' ', DYNAMIC_FONT_DEFAULT_PREWARM_SIZE).is_some());
        assert!(atlas.get_glyph_metric_at_size('A', DYNAMIC_FONT_DEFAULT_PREWARM_SIZE).is_some());
        assert!(atlas.get_glyph_metric_at_size('z', DYNAMIC_FONT_DEFAULT_PREWARM_SIZE).is_some());
        assert!(atlas.get_glyph_metric_at_size('9', DYNAMIC_FONT_DEFAULT_PREWARM_SIZE).is_some());

        // Monospace D2Coding: 'i' and 'W' share equal halfwidth advance
        let i_metric = atlas.get_glyph_metric_at_size('i', DYNAMIC_FONT_DEFAULT_PREWARM_SIZE).unwrap();
        let w_metric = atlas.get_glyph_metric_at_size('W', DYNAMIC_FONT_DEFAULT_PREWARM_SIZE).unwrap();
        assert!((i_metric._advance_x - w_metric._advance_x).abs() < 0.05);

        let dirty = atlas.get_dirty_rect();
        assert!(dirty.is_some());
        let (_dx, _dy, dw, dh) = dirty.unwrap();
        assert!(dw > 0);
        assert!(dh > 0);

        atlas.clear_dirty();
        assert!(atlas.get_dirty_rect().is_none());
    }

    #[test]
    fn test_dynamic_font_atlas_proportional_advances_and_kerning() {
        let root = resolve_root();
        let ttf_path = root.join("resources/engine_resources/externals/fonts/Pretendard-Regular.ttf");
        if !ttf_path.exists() {
            return;
        }

        let font_bytes = std::fs::read(&ttf_path).expect("Failed to read Pretendard");
        let mut atlas = DynamicFontAtlas::create_dynamic_font_atlas("Pretendard-Regular", font_bytes);

        let m_i = atlas.get_or_create_glyph_at_size('i', 16).unwrap();
        let m_a = atlas.get_or_create_glyph_at_size('a', 16).unwrap();
        let m_w = atlas.get_or_create_glyph_at_size('W', 16).unwrap();
        let m_han = atlas.get_or_create_glyph_at_size('한', 16).unwrap();

        assert!(
            m_i._advance_x < m_a._advance_x && m_a._advance_x < m_w._advance_x,
            "Pretendard must expose real proportional advances: i={} a={} W={}",
            m_i._advance_x,
            m_a._advance_x,
            m_w._advance_x
        );
        assert!(m_han._pixel_width > 0.0 && m_han._pixel_height > 0.0);

        // Multi-size caching: 14px and 24px produce distinct pixel dimensions
        let m_a_14 = atlas.get_or_create_glyph_at_size('A', 14).unwrap();
        let m_a_24 = atlas.get_or_create_glyph_at_size('A', 24).unwrap();
        assert!(m_a_24._pixel_height > m_a_14._pixel_height);

        // Kerning query works without panic and caches cleanly
        let kern_av = atlas.get_kerning('A', 'V', 16);
        assert!(kern_av <= 0.0);
        assert_eq!(atlas.get_kerning('A', 'V', 16), kern_av);
        assert_eq!(atlas.get_kerning('한', '글', 16), 0.0);
    }

    #[test]
    fn test_dynamic_font_atlas_korean_on_demand_and_rare_syllables() {
        let root = resolve_root();
        let ttf_path = root.join("resources/engine_resources/externals/fonts/D2Coding-Regular.ttf");
        if !ttf_path.exists() {
            return;
        }

        let font_bytes = std::fs::read(&ttf_path).expect("Failed to read test font");
        let mut atlas = DynamicFontAtlas::create_dynamic_font_atlas("D2Coding-Regular", font_bytes);

        let m_ga = atlas.get_or_create_glyph_at_size('가', 16).unwrap();
        assert!(m_ga._pixel_width > 0.0 && m_ga._pixel_height > 0.0);
        assert!(m_ga._advance_x > 12.0);

        let m_bwek = atlas.get_or_create_glyph_at_size('뷁', 16).unwrap();
        assert!(m_bwek._pixel_width > 0.0 && m_bwek._pixel_height > 0.0);

        // Subsequent lookup returns cached metric with identical UVs
        assert_eq!(atlas.get_or_create_glyph_at_size('가', 16).unwrap(), m_ga);
        assert_eq!(atlas.get_or_create_glyph_at_size('뷁', 16).unwrap(), m_bwek);

        assert!(m_ga._uv_min.x >= 0.0 && m_ga._uv_max.x <= 1.0);
        assert!(m_ga._uv_min.y >= 0.0 && m_ga._uv_max.y <= 1.0);
        assert!(m_ga._uv_max.x > m_ga._uv_min.x);
        assert!(m_ga._uv_max.y > m_ga._uv_min.y);
    }

    #[test]
    fn test_dynamic_font_data_integration() {
        let root = resolve_root();
        let ttf_path = root.join("resources/engine_resources/externals/fonts/Pretendard-Regular.ttf");
        if !ttf_path.exists() {
            return;
        }

        let font_bytes = std::fs::read(&ttf_path).expect("Failed to read test font");
        let texture = newRcRefCell(crate::vulkan_context::texture::TextureData::default());
        let font_data = FontData::create_dynamic_font_data("Pretendard-Regular_Korean", font_bytes, texture);

        assert!(font_data.is_dynamic());
        assert!(font_data.has_glyph_metrics());
        assert!(font_data.is_cjk_font());

        assert!(font_data.get_raster_glyph_metric('A', 16).is_some());

        let metric_han = font_data.get_raster_glyph_metric('한', 16);
        assert!(metric_han.is_some());
        assert!(metric_han.unwrap()._pixel_width > 0.0);

        font_data.ensure_glyphs_at_size("동적 폰트 아틀라스 테스트", 14);
        for ch in ['동', '적', '트', '라', '스'] {
            assert!(font_data.get_raster_glyph_metric(ch, 14).is_some());
        }
    }

    #[test]
    fn test_dynamic_font_atlas_no_seam_or_border_artifacts() {
        let root = resolve_root();
        for font_name in &[
            "D2Coding-Regular",
            "UbuntuSansMono-Regular",
            "NanumGothicCoding-Regular",
            "Pretendard-Regular",
        ] {
            let ttf_path = root.join(format!("resources/engine_resources/externals/fonts/{}.ttf", font_name));
            if !ttf_path.exists() {
                continue;
            }
            let font_bytes = std::fs::read(&ttf_path).expect("Failed to read font");
            let mut atlas = DynamicFontAtlas::create_dynamic_font_atlas(font_name, font_bytes);
            for &size in &[12u16, 14u16, 16u16, 22u16] {
                atlas.prewarm_ascii_at_size(size);
                for ch in ['가', '나', '다', '한', '글', '틈', '똠'] {
                    atlas.get_or_create_glyph_at_size(ch, size);
                }
            }

            let w = atlas._atlas_width;
            let h = atlas._atlas_height;
            for (&(_ch, _size), metric) in atlas._glyph_map.iter() {
                if metric._pixel_width <= 0.0 || metric._pixel_height <= 0.0 {
                    continue;
                }
                let x0 = (metric._uv_min.x * w as f32).round() as u32;
                let y0 = (metric._uv_min.y * h as f32).round() as u32;
                let x1 = (metric._uv_max.x * w as f32).round() as u32;
                let y1 = (metric._uv_max.y * h as f32).round() as u32;

                // Every glyph must have a clean 1px transparent padding ring on all four sides
                assert!(x0 >= 1 && y0 >= 1 && x1 < w && y1 < h);
                for y in (y0 - 1)..=(y1) {
                    assert_eq!(atlas._pixels[(y * w + (x0 - 1)) as usize], 0);
                    assert_eq!(atlas._pixels[(y * w + x1) as usize], 0);
                }
                for x in (x0 - 1)..=(x1) {
                    assert_eq!(atlas._pixels[((y0 - 1) * w + x) as usize], 0);
                    assert_eq!(atlas._pixels[(y1 * w + x) as usize], 0);
                }
            }
        }
    }

    #[test]
    fn test_poorstory_embolden_and_visual_scale_increase_ink_mass() {
        let root = resolve_root();
        let poor_path = root.join("resources/externals/fonts/PoorStory-Regular.ttf");
        if !poor_path.exists() {
            return;
        }
        let font_bytes = std::fs::read(&poor_path).expect("Failed to read PoorStory-Regular.ttf");
        let mut enhanced = DynamicFontAtlas::create_dynamic_font_atlas("PoorStory-Regular_Korean", font_bytes.clone());
        let mut baseline = DynamicFontAtlas::create_dynamic_font_atlas("NeutralBaseline", font_bytes);

        let glyph_alpha_sum = |atlas: &mut DynamicFontAtlas, ch: char, px: u16| -> u64 {
            let m = atlas.get_or_create_glyph_at_size(ch, px).expect("glyph must exist");
            let w = atlas._atlas_width;
            let h = atlas._atlas_height;
            let x0 = (m._uv_min.x * w as f32).round() as usize;
            let y0 = (m._uv_min.y * h as f32).round() as usize;
            let x1 = (m._uv_max.x * w as f32).round() as usize;
            let y1 = (m._uv_max.y * h as f32).round() as usize;
            let mut sum = 0u64;
            for y in y0..y1 {
                for x in x0..x1 {
                    sum += atlas._pixels[y * w as usize + x] as u64;
                }
            }
            sum
        };

        assert_eq!(baseline._alpha_lut[128], 128);
        assert!(
            enhanced._alpha_lut[25] < 25,
            "faint halo should be suppressed: {}",
            enhanced._alpha_lut[25]
        );
        assert!(
            enhanced._alpha_lut[128] > 128,
            "midpoint should remain solid: {}",
            enhanced._alpha_lut[128]
        );
        assert!(
            enhanced._alpha_lut[204] > 204,
            "stroke core should be punchy: {}",
            enhanced._alpha_lut[204]
        );
        let test_chars = [
            '가', '본', '콘', '서', '몬', '워', '톤', '허', '에', '지', '한', '글', 'A', 'g', '8',
        ];
        for &px in &[16u16, 20u16] {
            for &ch in &test_chars {
                let enh_mass = glyph_alpha_sum(&mut enhanced, ch, px);
                let base_mass = glyph_alpha_sum(&mut baseline, ch, px);
                assert!(
                    enh_mass > base_mass,
                    "glyph '{ch}' at {px}px should have higher ink mass: enhanced={enh_mass}, baseline={base_mass}"
                );
                let m = enhanced.get_or_create_glyph_at_size(ch, px).expect("glyph must exist");
                let bm = baseline.get_or_create_glyph_at_size(ch, px).expect("baseline glyph must exist");
                assert!(
                    m._pixel_width <= bm._pixel_width * 1.25 + 2.0 && m._pixel_height <= bm._pixel_height * 1.25 + 2.0,
                    "glyph '{ch}' at {px}px expanded too much: enh=({}, {}), base=({}, {})",
                    m._pixel_width,
                    m._pixel_height,
                    bm._pixel_width,
                    bm._pixel_height
                );
                assert!(
                    (m._placement_top - bm._placement_top * THIN_FONT_VISUAL_SCALE).abs() <= 2.5,
                    "glyph '{ch}' at {px}px baseline shifted unexpectedly: enh_top={}, base_top={}",
                    m._placement_top,
                    bm._placement_top
                );
                let w = enhanced._atlas_width;
                let h = enhanced._atlas_height;
                let x0 = (m._uv_min.x * w as f32).round() as u32;
                let y0 = (m._uv_min.y * h as f32).round() as u32;
                let x1 = (m._uv_max.x * w as f32).round() as u32;
                let y1 = (m._uv_max.y * h as f32).round() as u32;
                assert!(x0 >= 1 && y0 >= 1 && x1 < w && y1 < h);
                for y in (y0 - 1)..=y1 {
                    assert_eq!(enhanced._pixels[(y * w + (x0 - 1)) as usize], 0);
                    assert_eq!(enhanced._pixels[(y * w + x1) as usize], 0);
                }
                for x in (x0 - 1)..=x1 {
                    assert_eq!(enhanced._pixels[((y0 - 1) * w + x) as usize], 0);
                    assert_eq!(enhanced._pixels[(y1 * w + x) as usize], 0);
                }
            }
        }
    }
}
