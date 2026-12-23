use super::*;

impl<'a> UIComponentInstance<'a> {
    pub fn is_fullwidth(ch: char) -> bool {
        FontData::is_fullwidth(ch)
    }

    pub(super) fn measure_raster_str_width(font_data: &FontData, text: &str, px_size: u16, space_advance: f32) -> f32 {
        let mut width = 0.0f32;
        let mut prev_ch: Option<char> = None;
        for ch in text.chars() {
            if ch == '\r' {
                continue;
            } else if ch == '\t' {
                width += space_advance * 4.0;
                prev_ch = None;
            } else if ch == ' ' {
                width += space_advance;
                prev_ch = Some(' ');
            } else {
                if let Some(prev) = prev_ch {
                    width += font_data.get_kerning(prev, ch, px_size);
                }
                let adv = font_data.get_raster_glyph_metric(ch, px_size).map(|m| m._advance_x).unwrap_or(space_advance);
                width += adv;
                prev_ch = Some(ch);
            }
        }
        width
    }

    pub fn compute_text_contents_size(&mut self, font_data: &FontData, dpi_scale: f32) -> Vector2<f32> {
        self._text_counts.clear();
        self._text_line_widths.clear();

        if false == self._text.is_empty() {
            let source_text = if self._original_text.is_empty() {
                self._text.clone()
            } else {
                self._original_text.clone()
            };

            let font_scale = if self._enable_dpi_scale {
                get_global_font_scale()
            } else {
                1.0
            };
            let is_cjk_font = font_data.is_cjk_font();

            // Dynamic Pixel-Exact Hinted Raster Font Path (true proportional metrics + kerning)
            if font_data.is_dynamic() {
                let em_scale = self.get_font_size() * dpi_scale * font_scale * UI_RENDER_FONT_PADDING_RATIO;
                let px_size = DynamicFontAtlas::quantize_pixel_size(em_scale);
                font_data.ensure_glyphs_at_size(&source_text, px_size);

                let line_metrics = font_data.get_line_metrics(px_size);
                let space_advance = font_data
                    .get_raster_glyph_metric(' ', px_size)
                    .map(|m| m._advance_x)
                    .unwrap_or(px_size as f32 * 0.5);

                if self.get_wrap() && self.has_parent() {
                    let parent = self.get_parent();
                    if !parent.get_expandable_x() {
                        let parent_real_width = parent._contents_area.z - parent._contents_area.x;
                        let mut parent_content_size_x = if parent_real_width > 0.0 {
                            parent_real_width
                        } else if parent._contents_area_size.x > 0.0 {
                            parent._contents_area_size.x
                        } else if parent._base_contents_area_size.x > 0.0 {
                            parent._base_contents_area_size.x
                        } else {
                            parent._required_contents_size.x
                        };

                        if parent_real_width > 0.0 && parent_real_width < parent_content_size_x {
                            parent_content_size_x = parent_real_width;
                        }

                        let self_real_width = self._contents_area.z - self._contents_area.x;
                        let available_width = if self._base_contents_area_size.x > 0.0
                            && self._base_contents_area_size.x <= parent_content_size_x
                        {
                            self._base_contents_area_size.x
                        } else if self_real_width > 0.0 && self_real_width < parent_content_size_x {
                            self_real_width
                        } else if self._contents_area_size.x > 0.0 && self._contents_area_size.x < parent_content_size_x
                        {
                            self._contents_area_size.x
                        } else {
                            parent_content_size_x - (self._spaces.x + self._spaces.z)
                        };

                        let max_width = available_width.max(0.0);
                        if max_width > 0.0 {
                            let mut needs_wrap = false;
                            for line in source_text.split('\n') {
                                if Self::measure_raster_str_width(font_data, line, px_size, space_advance) > max_width {
                                    needs_wrap = true;
                                    break;
                                }
                            }

                            if needs_wrap {
                                let mut new_lines = Vec::new();
                                for line in source_text.split('\n') {
                                    let mut cur_line = String::new();
                                    let mut cur_w = 0.0f32;
                                    let words: Vec<&str> = line.split(' ').collect();

                                    for (i, word) in words.iter().enumerate() {
                                        if word.is_empty() {
                                            if i > 0 && cur_w + space_advance <= max_width {
                                                cur_line.push(' ');
                                                cur_w += space_advance;
                                            }
                                            continue;
                                        }

                                        let word_w =
                                            Self::measure_raster_str_width(font_data, word, px_size, space_advance);
                                        let space_w = if cur_line.is_empty() { 0.0 } else { space_advance };

                                        if cur_w + space_w + word_w <= max_width {
                                            if !cur_line.is_empty() {
                                                cur_line.push(' ');
                                                cur_w += space_advance;
                                            }
                                            cur_line.push_str(word);
                                            cur_w += word_w;
                                        } else {
                                            if !cur_line.is_empty() {
                                                new_lines.push(cur_line);
                                                cur_line = String::new();
                                                cur_w = 0.0;
                                            }

                                            if word_w > max_width {
                                                let mut prev_ch: Option<char> = None;
                                                for ch in word.chars() {
                                                    let kern = prev_ch
                                                        .map(|p| font_data.get_kerning(p, ch, px_size))
                                                        .unwrap_or(0.0);
                                                    let ch_w = font_data
                                                        .get_raster_glyph_metric(ch, px_size)
                                                        .map(|m| m._advance_x)
                                                        .unwrap_or(space_advance);
                                                    if cur_w + kern + ch_w > max_width && !cur_line.is_empty() {
                                                        new_lines.push(cur_line);
                                                        cur_line = String::new();
                                                        cur_w = 0.0;
                                                        prev_ch = None;
                                                    }
                                                    let eff_kern = prev_ch
                                                        .map(|p| font_data.get_kerning(p, ch, px_size))
                                                        .unwrap_or(0.0);
                                                    cur_line.push(ch);
                                                    cur_w += eff_kern + ch_w;
                                                    prev_ch = Some(ch);
                                                }
                                            } else {
                                                cur_line.push_str(word);
                                                cur_w = word_w;
                                            }
                                        }
                                    }

                                    if !cur_line.is_empty() {
                                        new_lines.push(cur_line);
                                    } else if line.is_empty() {
                                        new_lines.push(String::new());
                                    }
                                }
                                self._text = new_lines.join("\n");
                            } else {
                                self._text = source_text;
                            }
                        }
                    }
                }

                let mut column_count: usize = 0;
                let mut line_width: f32 = 0.0;
                let mut max_line_width: f32 = 0.0;
                let mut row_count: usize = 0;
                let mut prev_ch: Option<char> = None;

                for ch in self._text.chars() {
                    if '\n' == ch {
                        self._text_counts.push(column_count);
                        self._text_line_widths.push(line_width);
                        max_line_width = max_line_width.max(line_width);
                        column_count = 0;
                        line_width = 0.0;
                        row_count += 1;
                        prev_ch = None;
                    } else if '\r' == ch {
                        continue;
                    } else if '\t' == ch {
                        column_count += 4;
                        line_width += space_advance * 4.0;
                        prev_ch = None;
                    } else if ' ' == ch {
                        column_count += 1;
                        line_width += space_advance;
                        prev_ch = Some(' ');
                    } else {
                        if let Some(prev) = prev_ch {
                            line_width += font_data.get_kerning(prev, ch, px_size);
                        }
                        let adv = font_data
                            .get_raster_glyph_metric(ch, px_size)
                            .map(|m| m._advance_x)
                            .unwrap_or(space_advance);
                        line_width += adv;
                        column_count += if is_cjk_font && Self::is_fullwidth(ch) { 2 } else { 1 };
                        prev_ch = Some(ch);
                    }
                }

                self._text_counts.push(column_count);
                self._text_line_widths.push(line_width);
                max_line_width = max_line_width.max(line_width);
                row_count += 1;

                return Vector2::new(max_line_width.ceil(), row_count as f32 * line_metrics._line_height);
            }

            font_data.ensure_glyphs(&source_text);
            let (char_step_x, font_size_y) = if font_data.has_glyph_metrics() {
                let em_scale = self.get_font_size() * dpi_scale * font_scale * UI_RENDER_FONT_PADDING_RATIO;
                let step_x = if is_cjk_font {
                    0.5 * em_scale
                } else {
                    // For latin fonts like UbuntuSansMono with ~0.56 advance, scale accordingly
                    font_data.get_glyph_metric('A').map(|m| m._advance_x * em_scale).unwrap_or(0.56 * em_scale)
                };
                (step_x, em_scale)
            } else {
                let font_size_ratio = (self.get_font_size() * dpi_scale * font_scale) / font_data._font_size.y;
                let fs = &font_data._font_size * font_size_ratio;
                let step = if is_cjk_font {
                    fs.x * 0.5 * UI_RENDER_FONT_PADDING_RATIO
                } else {
                    fs.x * UI_RENDER_FONT_PADDING_RATIO
                };
                (step, fs.y * UI_RENDER_FONT_PADDING_RATIO)
            };

            let get_char_cols = |ch: char| -> usize {
                if ch == '\t' {
                    4
                } else if is_cjk_font && Self::is_fullwidth(ch) {
                    2
                } else {
                    1
                }
            };

            if self.get_wrap() && self.has_parent() && char_step_x > 0.0 {
                let parent = self.get_parent();
                if !parent.get_expandable_x() {
                    let parent_real_width = parent._contents_area.z - parent._contents_area.x;
                    let mut parent_content_size_x = if parent_real_width > 0.0 {
                        parent_real_width
                    } else if parent._contents_area_size.x > 0.0 {
                        parent._contents_area_size.x
                    } else if parent._base_contents_area_size.x > 0.0 {
                        parent._base_contents_area_size.x
                    } else {
                        parent._required_contents_size.x
                    };

                    if parent_real_width > 0.0 && parent_real_width < parent_content_size_x {
                        parent_content_size_x = parent_real_width;
                    }

                    let self_real_width = self._contents_area.z - self._contents_area.x;
                    let available_width = if self._base_contents_area_size.x > 0.0
                        && self._base_contents_area_size.x <= parent_content_size_x
                    {
                        self._base_contents_area_size.x
                    } else if self_real_width > 0.0 && self_real_width < parent_content_size_x {
                        self_real_width
                    } else if self._contents_area_size.x > 0.0 && self._contents_area_size.x < parent_content_size_x {
                        self._contents_area_size.x
                    } else {
                        parent_content_size_x - (self._spaces.x + self._spaces.z)
                    };

                    let max_width = available_width.max(0.0);
                    if max_width > 0.0 {
                        let max_columns = (max_width / char_step_x).floor() as usize;
                        if max_columns > 0 {
                            let mut needs_wrap = false;
                            for line in source_text.split('\n') {
                                let mut line_cols: usize = 0;
                                for ch in line.chars() {
                                    line_cols += get_char_cols(ch);
                                }
                                if line_cols > max_columns {
                                    needs_wrap = true;
                                    break;
                                }
                            }

                            if needs_wrap {
                                let mut new_lines = Vec::new();
                                for line in source_text.split('\n') {
                                    let mut cur_line = String::new();
                                    let mut cur_cols: usize = 0;
                                    let words: Vec<&str> = line.split(' ').collect();

                                    for (i, word) in words.iter().enumerate() {
                                        if word.is_empty() {
                                            if i > 0 && cur_cols + 1 <= max_columns {
                                                cur_line.push(' ');
                                                cur_cols += 1;
                                            }
                                            continue;
                                        }

                                        let word_cols: usize = word.chars().map(get_char_cols).sum();
                                        let space_cols = if cur_line.is_empty() { 0 } else { 1 };

                                        if cur_cols + space_cols + word_cols <= max_columns {
                                            if !cur_line.is_empty() {
                                                cur_line.push(' ');
                                                cur_cols += 1;
                                            }
                                            cur_line.push_str(word);
                                            cur_cols += word_cols;
                                        } else {
                                            if !cur_line.is_empty() {
                                                new_lines.push(cur_line);
                                                cur_line = String::new();
                                                cur_cols = 0;
                                            }

                                            if word_cols > max_columns {
                                                for ch in word.chars() {
                                                    let ch_cols = get_char_cols(ch);
                                                    if cur_cols + ch_cols > max_columns && !cur_line.is_empty() {
                                                        new_lines.push(cur_line);
                                                        cur_line = String::new();
                                                        cur_cols = 0;
                                                    }
                                                    cur_line.push(ch);
                                                    cur_cols += ch_cols;
                                                }
                                            } else {
                                                cur_line.push_str(word);
                                                cur_cols += word_cols;
                                            }
                                        }
                                    }

                                    if !cur_line.is_empty() {
                                        new_lines.push(cur_line);
                                    } else if line.is_empty() {
                                        new_lines.push(String::new());
                                    }
                                }
                                self._text = new_lines.join("\n");
                            } else {
                                self._text = source_text;
                            }
                        }
                    }
                }
            }

            let mut column_count: usize = 0;
            let mut row_count: usize = 0;
            let mut max_column_count: usize = 0;
            for ch in self._text.chars() {
                if '\n' == ch {
                    self._text_counts.push(column_count);
                    max_column_count = max_column_count.max(column_count);
                    column_count = 0;
                    row_count += 1;
                } else if '\t' == ch {
                    column_count += 4;
                } else if ' ' == ch {
                    column_count += 1;
                } else if is_cjk_font && Self::is_fullwidth(ch) {
                    column_count += 2;
                } else {
                    column_count += 1;
                }
            }

            self._text_counts.push(column_count);
            max_column_count = max_column_count.max(column_count);
            row_count += 1;

            let text_size = Vector2::new(max_column_count as f32 * char_step_x, row_count as f32 * font_size_y);
            return text_size;
        }
        Vector2::zeros()
    }

    pub fn collect_ui_font_render_data(
        &mut self,
        font_data: &FontData,
        render_ui_count: u32,
        _render_ui_group: &mut Vec<UIRenderGroupData>,
        _prev_render_group_data: &mut UIRenderGroupData,
        render_ui_instance_data_list: &mut [UIRenderData],
        opacity: f32,
        dpi_scale: f32,
        restrict_renderable_area: bool,
    ) {
        let mut render_ui_index = render_ui_count;
        if self._text_counts.is_empty() {
            self.compute_text_contents_size(font_data, dpi_scale);
        }

        if self._text_counts.is_empty() {
            return;
        }

        let font_scale = if self._enable_dpi_scale {
            get_global_font_scale()
        } else {
            1.0
        };

        // Dynamic Pixel-Exact Hinted Raster Font Path
        if font_data.is_dynamic() {
            let em_scale = self.get_font_size() * dpi_scale * font_scale * UI_RENDER_FONT_PADDING_RATIO;
            let px_size = DynamicFontAtlas::quantize_pixel_size(em_scale);
            font_data.ensure_glyphs_at_size(&self._text, px_size);

            let line_metrics = font_data.get_line_metrics(px_size);
            let space_advance =
                font_data.get_raster_glyph_metric(' ', px_size).map(|m| m._advance_x).unwrap_or(px_size as f32 * 0.5);

            if self._text_line_widths.is_empty() {
                for line in self._text.split('\n') {
                    self._text_line_widths.push(Self::measure_raster_str_width(
                        font_data,
                        line,
                        px_size,
                        space_advance,
                    ));
                }
            }

            let text_renderable_area = Vector4::new(
                self._contents_area.x.max(self._renderable_area.x),
                self._contents_area.y.max(self._renderable_area.y),
                self._contents_area.z.min(self._renderable_area.z),
                self._contents_area.w.min(self._renderable_area.w),
            );

            let get_line_start_x = |halign: HorizontalAlign, area_w: f32, area_x: f32, line_w: f32| -> f32 {
                match halign {
                    HorizontalAlign::LEFT => area_x.round(),
                    HorizontalAlign::CENTER => (area_x + (area_w - line_w) * 0.5).round(),
                    HorizontalAlign::RIGHT => (area_x + area_w - line_w).round(),
                }
            };

            let row_count = self._text_line_widths.len().max(1);
            let text_render_size_y = row_count as f32 * line_metrics._line_height;
            let text_render_area_y: f32 = match self.get_valign() {
                VerticalAlign::TOP => self._contents_area.y.round(),
                VerticalAlign::CENTER => {
                    (self._contents_area.y + (self._contents_area_size.y - text_render_size_y) * 0.5).round()
                }
                VerticalAlign::BOTTOM => {
                    (self._contents_area.y + self._contents_area_size.y - text_render_size_y).round()
                }
            };

            let mut row: usize = 0;
            let mut cursor_x = get_line_start_x(
                self.get_halign(),
                self._contents_area_size.x,
                self._contents_area.x,
                *self._text_line_widths.get(0).unwrap_or(&0.0),
            );
            let mut prev_ch: Option<char> = None;
            self._render_text_count = 0;
            let mut ui_render_area: Vector4<f32> = Vector4::zeros();

            for ch in self._text.chars() {
                if '\n' == ch {
                    row += 1;
                    cursor_x = get_line_start_x(
                        self.get_halign(),
                        self._contents_area_size.x,
                        self._contents_area.x,
                        *self._text_line_widths.get(row).unwrap_or(&0.0),
                    );
                    prev_ch = None;
                } else if '\r' == ch {
                    continue;
                } else if '\t' == ch {
                    cursor_x += space_advance * 4.0;
                    prev_ch = None;
                } else if ' ' == ch {
                    cursor_x += space_advance;
                    prev_ch = Some(' ');
                } else {
                    if let Some(prev) = prev_ch {
                        cursor_x += font_data.get_kerning(prev, ch, px_size);
                    }
                    if let Some(metric) = font_data.get_raster_glyph_metric(ch, px_size) {
                        if metric._pixel_width > 0.0 && metric._pixel_height > 0.0 {
                            let pen_x = cursor_x.round();
                            let baseline_y = (text_render_area_y
                                + row as f32 * line_metrics._line_height
                                + line_metrics._baseline_offset)
                                .round();
                            ui_render_area.x = pen_x + metric._placement_left;
                            ui_render_area.y = baseline_y - metric._placement_top;
                            ui_render_area.z = ui_render_area.x + metric._pixel_width;
                            ui_render_area.w = ui_render_area.y + metric._pixel_height;

                            if self._contents_area.x < ui_render_area.z
                                && self._contents_area.y < ui_render_area.w
                                && ui_render_area.x < self._contents_area.z
                                && ui_render_area.y < self._contents_area.w
                            {
                                if (render_ui_index as usize) >= render_ui_instance_data_list.len() {
                                    return;
                                }
                                let render_ui_instance_data =
                                    &mut render_ui_instance_data_list[render_ui_index as usize];
                                render_ui_instance_data._ui_texcoord.x = metric._uv_min.x;
                                render_ui_instance_data._ui_texcoord.y = metric._uv_min.y;
                                render_ui_instance_data._ui_texcoord.z = metric._uv_max.x;
                                render_ui_instance_data._ui_texcoord.w = metric._uv_max.y;
                                render_ui_instance_data._ui_render_area = ui_render_area;
                                render_ui_instance_data._ui_renderable_area.clone_from(&text_renderable_area);
                                render_ui_instance_data._ui_renderable_area_round = self.get_renderable_area_round();
                                render_ui_instance_data._ui_renderable_area_border = self.get_renderable_area_border();
                                render_ui_instance_data._ui_color = self.get_font_color();
                                render_ui_instance_data._ui_touched_over_color = self.get_font_color();
                                render_ui_instance_data._ui_touched_color = self.get_font_color();
                                render_ui_instance_data._ui_round = 0.0;
                                render_ui_instance_data._ui_border = 0.0;
                                render_ui_instance_data._ui_border_color = 0;
                                render_ui_instance_data._ui_touched_over_border_color = 0;
                                render_ui_instance_data._ui_touched_border_color = 0;
                                render_ui_instance_data._ui_opacity = opacity;
                                render_ui_instance_data._ui_rotation = 0.0;
                                render_ui_instance_data._ui_render_flags = UI_RENDER_FLAG_RENDER_TEXT;
                                if self._touched {
                                    render_ui_instance_data._ui_render_flags |= UI_RENDER_FLAG_TOUCHED;
                                } else if self._touched_over {
                                    render_ui_instance_data._ui_render_flags |= UI_RENDER_FLAG_TOUCHED_OVER;
                                }
                                if restrict_renderable_area {
                                    render_ui_instance_data._ui_render_flags |= UI_RENDER_FLAG_ENABLE_RENDERABLE_AREA;
                                }

                                render_ui_index += 1;
                                self._render_text_count += 1;
                            }
                        }
                        cursor_x += metric._advance_x;
                    } else {
                        cursor_x += space_advance;
                    }
                    prev_ch = Some(ch);
                }
            }
            return;
        }

        font_data.ensure_glyphs(&self._text);

        let count_of_side: u32 = font_data._count_of_side;
        let inv_count_of_side: f32 = 1.0 / font_data._count_of_side as f32;
        let is_cjk_font = font_data.is_cjk_font();
        let has_metrics = font_data.has_glyph_metrics();
        let (char_step_x, font_size_y) = if has_metrics {
            let em_scale = self.get_font_size() * dpi_scale * font_scale * UI_RENDER_FONT_PADDING_RATIO;
            let step_x = if is_cjk_font {
                0.5 * em_scale
            } else {
                font_data.get_glyph_metric('A').map(|m| m._advance_x * em_scale).unwrap_or(0.56 * em_scale)
            };
            (step_x, em_scale)
        } else {
            let font_size_ratio: f32 = (self.get_font_size() * dpi_scale * font_scale) / font_data._font_size.y;
            let fs: Vector2<f32> = &font_data._font_size * font_size_ratio * UI_RENDER_FONT_PADDING_RATIO;
            let step = if is_cjk_font { fs.x * 0.5 } else { fs.x };
            (step, fs.y)
        };
        let mut column: i32 = 0;
        let mut row: i32 = 0;
        self._render_text_count = 0;

        let text_renderable_area = Vector4::new(
            self._contents_area.x.max(self._renderable_area.x),
            self._contents_area.y.max(self._renderable_area.y),
            self._contents_area.z.min(self._renderable_area.z),
            self._contents_area.w.min(self._renderable_area.w),
        );

        // text_render_size_x
        let get_text_render_area_x =
            |halign: HorizontalAlign, contents_area_size_x: f32, contents_area_x: f32, column_count: usize| -> f32 {
                let text_render_size_x = column_count as f32 * char_step_x;
                match halign {
                    HorizontalAlign::LEFT => contents_area_x,
                    HorizontalAlign::CENTER => contents_area_x + (contents_area_size_x - text_render_size_x) * 0.5,
                    HorizontalAlign::RIGHT => contents_area_x + contents_area_size_x - text_render_size_x,
                }
            };
        let mut text_render_area_x: f32 = get_text_render_area_x(
            self.get_halign(),
            self._contents_area_size.x,
            self._contents_area.x,
            *self._text_counts.get(0).unwrap_or(&0),
        );

        // text_render_area_y
        let row_count = self._text_counts.len();
        let text_render_size_y = row_count as f32 * font_size_y;
        let text_render_area_y: f32 = match self.get_valign() {
            VerticalAlign::TOP => self._contents_area.y,
            VerticalAlign::CENTER => self._contents_area.y + (self._contents_area_size.y - text_render_size_y) * 0.5,
            VerticalAlign::BOTTOM => self._contents_area.y + self._contents_area_size.y - text_render_size_y,
        };

        let mut ui_render_area: Vector4<f32> = Vector4::zeros();
        for ch in self._text.chars() {
            if '\n' == ch {
                column = 0;
                row += 1;
                text_render_area_x = get_text_render_area_x(
                    self.get_halign(),
                    self._contents_area_size.x,
                    self._contents_area.x,
                    *self._text_counts.get(row as usize).unwrap_or(&0),
                );
            } else if '\t' == ch {
                column += 4;
            } else if ' ' == ch {
                column += 1;
            } else {
                let char_is_full = is_cjk_font && Self::is_fullwidth(ch);
                let char_width = if char_is_full { char_step_x * 2.0 } else { char_step_x };

                if has_metrics {
                    if let Some(metric) = font_data.get_glyph_metric(ch) {
                        let cursor_x = text_render_area_x + column as f32 * char_step_x;
                        let cursor_y = text_render_area_y + row as f32 * font_size_y;
                        ui_render_area.x = cursor_x + metric._plane_bounds.x * font_size_y;
                        ui_render_area.y = cursor_y + metric._plane_bounds.y * font_size_y;
                        ui_render_area.z = cursor_x + metric._plane_bounds.z * font_size_y;
                        ui_render_area.w = cursor_y + metric._plane_bounds.w * font_size_y;

                        if self._contents_area.x < ui_render_area.z
                            && self._contents_area.y < ui_render_area.w
                            && ui_render_area.x < self._contents_area.z
                            && ui_render_area.y < self._contents_area.w
                        {
                            if (render_ui_index as usize) >= render_ui_instance_data_list.len() {
                                return;
                            }
                            let render_ui_instance_data = &mut render_ui_instance_data_list[render_ui_index as usize];
                            render_ui_instance_data._ui_texcoord.x = metric._uv_min.x;
                            render_ui_instance_data._ui_texcoord.y = metric._uv_min.y;
                            render_ui_instance_data._ui_texcoord.z = metric._uv_max.x;
                            render_ui_instance_data._ui_texcoord.w = metric._uv_max.y;
                            render_ui_instance_data._ui_render_area = ui_render_area.clone() as Vector4<f32>;
                            render_ui_instance_data._ui_renderable_area.clone_from(&text_renderable_area);
                            render_ui_instance_data._ui_renderable_area_round = self.get_renderable_area_round();
                            render_ui_instance_data._ui_renderable_area_border = self.get_renderable_area_border();
                            render_ui_instance_data._ui_color = self.get_font_color();
                            render_ui_instance_data._ui_touched_over_color = self.get_font_color();
                            render_ui_instance_data._ui_touched_color = self.get_font_color();
                            render_ui_instance_data._ui_round = 0.0;
                            render_ui_instance_data._ui_border = 0.0;
                            render_ui_instance_data._ui_border_color = 0;
                            render_ui_instance_data._ui_touched_over_border_color = 0;
                            render_ui_instance_data._ui_touched_border_color = 0;
                            render_ui_instance_data._ui_opacity = opacity;
                            render_ui_instance_data._ui_rotation = 0.0;
                            render_ui_instance_data._ui_render_flags = UI_RENDER_FLAG_RENDER_TEXT;
                            if self._touched {
                                render_ui_instance_data._ui_render_flags |= UI_RENDER_FLAG_TOUCHED;
                            } else if self._touched_over {
                                render_ui_instance_data._ui_render_flags |= UI_RENDER_FLAG_TOUCHED_OVER;
                            }
                            if restrict_renderable_area {
                                render_ui_instance_data._ui_render_flags |= UI_RENDER_FLAG_ENABLE_RENDERABLE_AREA;
                            }

                            render_ui_index += 1;
                            self._render_text_count += 1;
                        }
                    }
                } else if let Some(index) = font_data.get_glyph_index(ch) {
                    let texcoord_x = (index % count_of_side) as f32 * inv_count_of_side;
                    let texcoord_y = (index / count_of_side) as f32 * inv_count_of_side;

                    ui_render_area.x = text_render_area_x + column as f32 * char_step_x;
                    ui_render_area.y = text_render_area_y + row as f32 * font_size_y;
                    ui_render_area.z = ui_render_area.x + char_width;
                    ui_render_area.w = ui_render_area.y + font_size_y;

                    if self._contents_area.x < ui_render_area.z
                        && self._contents_area.y < ui_render_area.w
                        && ui_render_area.x < self._contents_area.z
                        && ui_render_area.y < self._contents_area.w
                    {
                        if (render_ui_index as usize) >= render_ui_instance_data_list.len() {
                            return;
                        }
                        let render_ui_instance_data = &mut render_ui_instance_data_list[render_ui_index as usize];
                        if is_cjk_font && !char_is_full {
                            let half_u = inv_count_of_side * 0.25;
                            render_ui_instance_data._ui_texcoord.x = texcoord_x + half_u;
                            render_ui_instance_data._ui_texcoord.y = texcoord_y;
                            render_ui_instance_data._ui_texcoord.z = texcoord_x + inv_count_of_side - half_u;
                            render_ui_instance_data._ui_texcoord.w = texcoord_y + inv_count_of_side;
                        } else {
                            render_ui_instance_data._ui_texcoord.x = texcoord_x;
                            render_ui_instance_data._ui_texcoord.y = texcoord_y;
                            render_ui_instance_data._ui_texcoord.z = texcoord_x + inv_count_of_side;
                            render_ui_instance_data._ui_texcoord.w = texcoord_y + inv_count_of_side;
                        }
                        render_ui_instance_data._ui_render_area = ui_render_area.clone() as Vector4<f32>;
                        render_ui_instance_data._ui_renderable_area.clone_from(&text_renderable_area);
                        render_ui_instance_data._ui_renderable_area_round = self.get_renderable_area_round();
                        render_ui_instance_data._ui_renderable_area_border = self.get_renderable_area_border();
                        render_ui_instance_data._ui_color = self.get_font_color();
                        render_ui_instance_data._ui_touched_over_color = self.get_font_color();
                        render_ui_instance_data._ui_touched_color = self.get_font_color();
                        render_ui_instance_data._ui_round = 0.0;
                        render_ui_instance_data._ui_border = 0.0;
                        render_ui_instance_data._ui_border_color = 0;
                        render_ui_instance_data._ui_touched_over_border_color = 0;
                        render_ui_instance_data._ui_touched_border_color = 0;
                        render_ui_instance_data._ui_opacity = opacity;
                        render_ui_instance_data._ui_rotation = 0.0;
                        render_ui_instance_data._ui_render_flags = UI_RENDER_FLAG_RENDER_TEXT;
                        if self._touched {
                            render_ui_instance_data._ui_render_flags |= UI_RENDER_FLAG_TOUCHED;
                        } else if self._touched_over {
                            render_ui_instance_data._ui_render_flags |= UI_RENDER_FLAG_TOUCHED_OVER;
                        }
                        if restrict_renderable_area {
                            render_ui_instance_data._ui_render_flags |= UI_RENDER_FLAG_ENABLE_RENDERABLE_AREA;
                        }

                        render_ui_index += 1;
                        self._render_text_count += 1;
                    }
                }
                column += if char_is_full { 2 } else { 1 };
            }
        }
    }

    pub fn collect_ui_render_data(
        &mut self,
        font_data: &FontData,
        render_ui_count: &mut u32,
        render_ui_group: &mut Vec<UIRenderGroupData<'a>>,
        prev_render_group_data: &mut UIRenderGroupData<'a>,
        render_ui_instance_data_list: &mut [UIRenderData],
        mut need_to_collect_render_data: bool,
        mut opacity: f32,
        dpi_scale: f32,
        restrict_renderable_area: bool,
    ) {
        if self._changed_render_data {
            need_to_collect_render_data = true;
            self._changed_render_data = false;
            // log::info!("    _changed_render_data");
        }

        let is_material_ready = match self.get_material_instance() {
            Some(material_instance) => material_instance.borrow().is_ready(),
            None => true,
        };
        if is_material_ready != self._material_instance_ready {
            self._material_instance_ready = is_material_ready;
            need_to_collect_render_data = true;
        }

        opacity *= self.get_opacity();

        if self._enable
            && self._visible
            && self._renderable
            && is_material_ready
            && (*render_ui_count as usize) < render_ui_instance_data_list.len()
        {
            let render_ui_index = *render_ui_count;
            *render_ui_count += 1;

            if render_ui_index != self._render_ui_index {
                need_to_collect_render_data = true;
                self._render_ui_index = render_ui_index;
                // log::info!("    _render_ui_index");
            }

            let widget_restrict_renderable_area = if self._ignore_parent_renderable_area {
                false
            } else {
                restrict_renderable_area
            };

            // collect ui render data
            if need_to_collect_render_data {
                let render_ui_instance_data = &mut render_ui_instance_data_list[render_ui_index as usize];
                render_ui_instance_data._ui_render_area.clone_from(&self._render_area);
                if widget_restrict_renderable_area {
                    let b = self._renderable_area_border;
                    render_ui_instance_data._ui_renderable_area = Vector4::new(
                        self._parent_renderable_area.x + b,
                        self._parent_renderable_area.y + b,
                        self._parent_renderable_area.z - b,
                        self._parent_renderable_area.w - b,
                    );
                } else {
                    render_ui_instance_data._ui_renderable_area.clone_from(&self._renderable_area);
                }
                let component_dpi_scale = if self._enable_dpi_scale { dpi_scale } else { 1.0 };
                render_ui_instance_data._ui_padding = self.get_padding() * component_dpi_scale;
                render_ui_instance_data._ui_dpi_scale = component_dpi_scale;
                render_ui_instance_data._ui_renderable_area_round = self.get_renderable_area_round();
                render_ui_instance_data._ui_renderable_area_border = self.get_renderable_area_border();
                render_ui_instance_data._ui_round = self.get_round() * component_dpi_scale;
                render_ui_instance_data._ui_border = self.get_border() * component_dpi_scale;
                render_ui_instance_data._ui_opacity = opacity;
                render_ui_instance_data._ui_color = self.get_color();
                render_ui_instance_data._ui_touched_over_color = self.get_touched_over_color();
                render_ui_instance_data._ui_touched_color = self.get_touched_color();
                render_ui_instance_data._ui_border_color = self.get_border_color();
                render_ui_instance_data._ui_touched_over_border_color = self.get_touched_over_border_color();
                render_ui_instance_data._ui_touched_border_color = self.get_touched_border_color();
                render_ui_instance_data._ui_texcoord.clone_from(&self._ui_component_data._texcoord);
                render_ui_instance_data._ui_rotation = self.get_rotation();
                render_ui_instance_data._ui_render_flags = UI_RENDER_FLAG_NONE;

                if self.get_material_instance().is_some() {
                    render_ui_instance_data._ui_render_flags |= UI_RENDER_FLAG_RENDER_TEXTURE;
                }

                if self._touched {
                    render_ui_instance_data._ui_render_flags |= UI_RENDER_FLAG_TOUCHED;
                } else if self._touched_over || self._selected {
                    render_ui_instance_data._ui_render_flags |= UI_RENDER_FLAG_TOUCHED_OVER;
                }

                if widget_restrict_renderable_area {
                    render_ui_instance_data._ui_render_flags |= UI_RENDER_FLAG_ENABLE_RENDERABLE_AREA;
                }

                if self._texture_wrap_mode != vk::SamplerAddressMode::REPEAT {
                    render_ui_instance_data._ui_render_flags |= UI_RENDER_FLAG_CLAMP_TEXTURE;
                }

                if self._enable_nine_slice {
                    render_ui_instance_data._ui_render_flags |= UI_RENDER_FLAG_ENABLE_NINE_SLICE;
                }
            }

            // add_ui_render_group_data
            let material_instance = match self.get_material_instance() {
                Some(material_instance) => material_instance.as_ptr() as *const MaterialInstanceData,
                None => std::ptr::null(),
            };
            if prev_render_group_data._material_instance != material_instance {
                UIRenderGroupData::add_ui_render_group_data(
                    render_ui_group,
                    render_ui_index,
                    prev_render_group_data,
                    material_instance,
                );
            }

            // collect font render data
            if need_to_collect_render_data || self._changed_text {
                if self._text.is_empty() {
                    self._render_text_count = 0;
                } else {
                    let component_dpi_scale = if self._enable_dpi_scale { dpi_scale } else { 1.0 };
                    self.collect_ui_font_render_data(
                        font_data,
                        *render_ui_count,
                        render_ui_group,
                        prev_render_group_data,
                        render_ui_instance_data_list,
                        opacity,
                        component_dpi_scale,
                        widget_restrict_renderable_area,
                    );
                }
            }
            *render_ui_count += self._render_text_count;
        }

        if need_to_collect_render_data {
            // log::info!("    render_ui_count: {:?}", render_ui_count);
        }

        let child_restrict_renderable_area = if self._ignore_parent_renderable_area {
            self._enable_renderable_area
        } else {
            restrict_renderable_area || self._enable_renderable_area
        };

        if self._enable && self._visible {
            for child_ui_component in self._children.iter() {
                ptr_as_mut(*child_ui_component).collect_ui_render_data(
                    font_data,
                    render_ui_count,
                    render_ui_group,
                    prev_render_group_data,
                    render_ui_instance_data_list,
                    need_to_collect_render_data,
                    opacity,
                    dpi_scale,
                    child_restrict_renderable_area,
                );
            }

            if let Some(metrics) = self.compute_scrollbar_y_metrics(dpi_scale) {
                if (*render_ui_count as usize) + 2 <= render_ui_instance_data_list.len() {
                    let component_dpi_scale = metrics._component_dpi_scale;

                    if prev_render_group_data._material_instance != std::ptr::null() {
                        UIRenderGroupData::add_ui_render_group_data(
                            render_ui_group,
                            *render_ui_count,
                            prev_render_group_data,
                            std::ptr::null(),
                        );
                    }

                    // Render scrollbar track background
                    let render_ui_index_track = *render_ui_count;
                    *render_ui_count += 1;
                    let track_render_data = &mut render_ui_instance_data_list[render_ui_index_track as usize];
                    track_render_data._ui_render_area = metrics._track_area;
                    track_render_data._ui_renderable_area = self._renderable_area;
                    track_render_data._ui_renderable_area_round = self.get_renderable_area_round();
                    track_render_data._ui_renderable_area_border = self.get_renderable_area_border();
                    track_render_data._ui_round = SCROLLBAR_ROUND * component_dpi_scale;
                    track_render_data._ui_border = 0.0;
                    track_render_data._ui_opacity = opacity;
                    track_render_data._ui_color = SCROLLBAR_TRACK_COLOR;
                    track_render_data._ui_touched_over_color = SCROLLBAR_TRACK_COLOR;
                    track_render_data._ui_touched_color = SCROLLBAR_TRACK_COLOR;
                    track_render_data._ui_border_color = 0;
                    track_render_data._ui_touched_over_border_color = 0;
                    track_render_data._ui_touched_border_color = 0;
                    track_render_data._ui_texcoord = Vector4::new(0.0, 0.0, 1.0, 1.0);
                    track_render_data._ui_rotation = 0.0;
                    track_render_data._ui_render_flags = UI_RENDER_FLAG_NONE;
                    if child_restrict_renderable_area {
                        track_render_data._ui_render_flags |= UI_RENDER_FLAG_ENABLE_RENDERABLE_AREA;
                    }

                    // Render scrollbar thumb
                    let thumb_color = if self._scrollbar_dragging_y || self._scrollbar_hovered_y {
                        SCROLLBAR_THUMB_ACTIVE_COLOR
                    } else {
                        SCROLLBAR_THUMB_COLOR
                    };
                    let render_ui_index_thumb = *render_ui_count;
                    *render_ui_count += 1;
                    let thumb_render_data = &mut render_ui_instance_data_list[render_ui_index_thumb as usize];
                    thumb_render_data._ui_render_area = metrics._thumb_area;
                    thumb_render_data._ui_renderable_area = self._renderable_area;
                    thumb_render_data._ui_renderable_area_round = self.get_renderable_area_round();
                    thumb_render_data._ui_renderable_area_border = self.get_renderable_area_border();
                    thumb_render_data._ui_round = SCROLLBAR_ROUND * component_dpi_scale;
                    thumb_render_data._ui_border = 0.0;
                    thumb_render_data._ui_opacity = opacity;
                    thumb_render_data._ui_color = thumb_color;
                    thumb_render_data._ui_touched_over_color = thumb_color;
                    thumb_render_data._ui_touched_color = thumb_color;
                    thumb_render_data._ui_border_color = 0;
                    thumb_render_data._ui_touched_over_border_color = 0;
                    thumb_render_data._ui_touched_border_color = 0;
                    thumb_render_data._ui_texcoord = Vector4::new(0.0, 0.0, 1.0, 1.0);
                    thumb_render_data._ui_rotation = 0.0;
                    thumb_render_data._ui_render_flags = UI_RENDER_FLAG_NONE;
                    if child_restrict_renderable_area {
                        thumb_render_data._ui_render_flags |= UI_RENDER_FLAG_ENABLE_RENDERABLE_AREA;
                    }
                }
            }
        }
    }
}
