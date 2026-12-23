use super::*;

impl<'a> UIComponentInstance<'a> {
    pub fn recursive_mark_text_changed(&mut self) {
        if !self._text.is_empty() || !self._original_text.is_empty() {
            self._changed_text = true;
            self._changed_render_data = true;
            self.set_changed_layout(true);
        }
        for child_ui_component in self._children.iter() {
            ptr_as_mut(*child_ui_component).recursive_mark_text_changed();
        }
    }

    pub(super) fn recursive_update_layout_size(
        &mut self,
        mut inherit_changed_layout: bool,
        parent_contents_size: &Vector2<f32>,
        font_data: &FontData,
        dpi_scale: f32,
        counts: &mut UILayoutUpdateCounts,
    ) {
        if inherit_changed_layout || self._changed_layout {
            inherit_changed_layout = true;
            if self._enable {
                counts.total_compute_required_sizes += 1;
                let component_dpi_scale = if self._enable_dpi_scale { dpi_scale } else { 1.0 };
                self._spaces = (self.get_margin() + self.get_padding()) * component_dpi_scale;
                self._base_contents_area_size = self.get_size() * component_dpi_scale;

                if let Some(size_hint_x) = self.get_size_hint_x() {
                    self._base_contents_area_size.x =
                        (parent_contents_size.x * size_hint_x - (self._spaces.x + self._spaces.z)).max(0.0);
                }

                if self._changed_text || (self.get_wrap() && inherit_changed_layout) {
                    self._text_contents_size = self.compute_text_contents_size(font_data, component_dpi_scale);
                    self._changed_text = false;
                }

                if let Some(size_hint_y) = self.get_size_hint_y() {
                    self._base_contents_area_size.y =
                        (parent_contents_size.y * size_hint_y - (self._spaces.y + self._spaces.w)).max(0.0);
                }

                if self.get_expandable_x() {
                    self._base_contents_area_size.x = self._base_contents_area_size.x.max(self._text_contents_size.x);
                }

                if self.get_expandable_y() {
                    self._base_contents_area_size.y = self._base_contents_area_size.y.max(self._text_contents_size.y);
                }

                self._base_ui_size.x = self._base_contents_area_size.x + self._spaces.x + self._spaces.z;
                self._base_ui_size.y = self._base_contents_area_size.y + self._spaces.y + self._spaces.w;
            }
        }

        if self._enable && (inherit_changed_layout || self._changed_deep_child_layout) {
            self._contents_area_size = self._base_contents_area_size;
            self._ui_size = self._base_ui_size;
            let mut required_contents_size = Vector2::<f32>::zeros();
            let mut required_contents_size_hint = Vector2::<f32>::zeros();
            for child in self._children.iter() {
                let child_ui_instance = ptr_as_mut(*child);
                if child_ui_instance._enable {
                    let prev_child_ui_size = child_ui_instance._ui_size;

                    let child_parent_contents_size = match self.get_layout_type() {
                        UILayoutType::BoxLayout => match self.get_layout_orientation() {
                            Orientation::HORIZONTAL => {
                                if let Some(child_size_hint_x) = child_ui_instance.get_size_hint_x() {
                                    let total_hint_x = if self._required_contents_size_hint.x > 0.0 {
                                        self._required_contents_size_hint.x
                                    } else {
                                        self._children
                                            .iter()
                                            .filter_map(|c| ptr_as_ref(*c).get_size_hint_x())
                                            .sum::<f32>()
                                    };
                                    if total_hint_x > 0.0 {
                                        Vector2::new(
                                            self._contents_area_size.x * child_size_hint_x / total_hint_x,
                                            self._contents_area_size.y,
                                        )
                                    } else {
                                        self._contents_area_size
                                    }
                                } else {
                                    self._contents_area_size
                                }
                            }
                            _ => self._contents_area_size,
                        },
                        _ => self._contents_area_size,
                    };

                    child_ui_instance.recursive_update_layout_size(
                        inherit_changed_layout,
                        &child_parent_contents_size,
                        font_data,
                        dpi_scale,
                        counts,
                    );

                    if prev_child_ui_size != child_ui_instance._ui_size || child_ui_instance.get_changed_layout() {
                        self._changed_child_layout = true;
                    }

                    let child_expand_req_x = if child_ui_instance.get_size_hint_x().is_none() {
                        child_ui_instance._ui_size.x
                    } else {
                        child_ui_instance._required_contents_size.x.max(child_ui_instance._text_contents_size.x)
                            + child_ui_instance._spaces.x
                            + child_ui_instance._spaces.z
                    };

                    let child_expand_req_y = if child_ui_instance.get_size_hint_y().is_none() {
                        child_ui_instance._ui_size.y
                    } else {
                        child_ui_instance._required_contents_size.y.max(child_ui_instance._text_contents_size.y)
                            + child_ui_instance._spaces.y
                            + child_ui_instance._spaces.w
                    };

                    // accumulate required_contents_size
                    let child_size_hint_x = child_ui_instance.get_size_hint_x().unwrap_or(0.0);
                    let child_size_hint_y = child_ui_instance.get_size_hint_y().unwrap_or(0.0);
                    match self.get_layout_type() {
                        UILayoutType::FloatLayout => {
                            required_contents_size_hint.x = required_contents_size_hint.x.max(child_size_hint_x);
                            required_contents_size_hint.y = required_contents_size_hint.y.max(child_size_hint_y);
                            required_contents_size.x = required_contents_size.x.max(child_expand_req_x);
                            required_contents_size.y = required_contents_size.y.max(child_expand_req_y);
                        }
                        UILayoutType::BoxLayout => match self.get_layout_orientation() {
                            Orientation::HORIZONTAL => {
                                required_contents_size_hint.x += child_size_hint_x;
                                required_contents_size_hint.y = required_contents_size_hint.y.max(child_size_hint_y);
                                required_contents_size.x += child_expand_req_x;
                                required_contents_size.y = required_contents_size.y.max(child_expand_req_y);
                            }
                            Orientation::VERTICAL => {
                                required_contents_size_hint.x = required_contents_size_hint.x.max(child_size_hint_x);
                                required_contents_size_hint.y += child_size_hint_y;
                                required_contents_size.x = required_contents_size.x.max(child_expand_req_x);
                                required_contents_size.y += child_expand_req_y;
                            }
                        },
                    }
                }
            }
            self._required_contents_size = required_contents_size;
            self._required_contents_size_hint = required_contents_size_hint;

            let prev_contents_area_size = self._contents_area_size;

            // update expandable size
            if self.get_expandable_x() && self._contents_area_size.x < self._required_contents_size.x {
                self._contents_area_size.x = self._contents_area_size.x.max(self._required_contents_size.x);
                self._ui_size.x = self._ui_size.x.max(self._required_contents_size.x + self._spaces.x + self._spaces.z);
            }

            if self.get_expandable_y() && self._contents_area_size.y < self._required_contents_size.y {
                self._contents_area_size.y = self._contents_area_size.y.max(self._required_contents_size.y);
                self._ui_size.y = self._ui_size.y.max(self._required_contents_size.y + self._spaces.y + self._spaces.w);
            }

            if prev_contents_area_size != self._contents_area_size {
                self._changed_layout = true;
                self._changed_child_layout = true;

                let mut required_contents_size = Vector2::<f32>::zeros();
                let mut required_contents_size_hint = Vector2::<f32>::zeros();
                for child in self._children.iter() {
                    let child_ui_instance = ptr_as_mut(*child);
                    if child_ui_instance._enable {
                        let prev_child_ui_size = child_ui_instance._ui_size;

                        let child_parent_contents_size = match self.get_layout_type() {
                            UILayoutType::BoxLayout => match self.get_layout_orientation() {
                                Orientation::HORIZONTAL => {
                                    if let Some(child_size_hint_x) = child_ui_instance.get_size_hint_x() {
                                        let total_hint_x = if self._required_contents_size_hint.x > 0.0 {
                                            self._required_contents_size_hint.x
                                        } else {
                                            self._children
                                                .iter()
                                                .filter_map(|c| ptr_as_ref(*c).get_size_hint_x())
                                                .sum::<f32>()
                                        };
                                        if total_hint_x > 0.0 {
                                            Vector2::new(
                                                self._contents_area_size.x * child_size_hint_x / total_hint_x,
                                                self._contents_area_size.y,
                                            )
                                        } else {
                                            self._contents_area_size
                                        }
                                    } else {
                                        self._contents_area_size
                                    }
                                }
                                _ => self._contents_area_size,
                            },
                            _ => self._contents_area_size,
                        };

                        child_ui_instance.recursive_update_layout_size(
                            inherit_changed_layout,
                            &child_parent_contents_size,
                            font_data,
                            dpi_scale,
                            counts,
                        );

                        if prev_child_ui_size != child_ui_instance._ui_size || child_ui_instance.get_changed_layout() {
                            self._changed_child_layout = true;
                        }

                        let child_expand_req_x = if child_ui_instance.get_size_hint_x().is_none() {
                            child_ui_instance._ui_size.x
                        } else {
                            child_ui_instance._required_contents_size.x.max(child_ui_instance._text_contents_size.x)
                                + child_ui_instance._spaces.x
                                + child_ui_instance._spaces.z
                        };

                        let child_expand_req_y = if child_ui_instance.get_size_hint_y().is_none() {
                            child_ui_instance._ui_size.y
                        } else {
                            child_ui_instance._required_contents_size.y.max(child_ui_instance._text_contents_size.y)
                                + child_ui_instance._spaces.y
                                + child_ui_instance._spaces.w
                        };

                        // accumulate required_contents_size
                        let child_size_hint_x = child_ui_instance.get_size_hint_x().unwrap_or(0.0);
                        let child_size_hint_y = child_ui_instance.get_size_hint_y().unwrap_or(0.0);
                        match self.get_layout_type() {
                            UILayoutType::FloatLayout => {
                                required_contents_size_hint.x = required_contents_size_hint.x.max(child_size_hint_x);
                                required_contents_size_hint.y = required_contents_size_hint.y.max(child_size_hint_y);
                                required_contents_size.x = required_contents_size.x.max(child_expand_req_x);
                                required_contents_size.y = required_contents_size.y.max(child_expand_req_y);
                            }
                            UILayoutType::BoxLayout => match self.get_layout_orientation() {
                                Orientation::HORIZONTAL => {
                                    required_contents_size_hint.x += child_size_hint_x;
                                    required_contents_size_hint.y =
                                        required_contents_size_hint.y.max(child_size_hint_y);
                                    required_contents_size.x += child_expand_req_x;
                                    required_contents_size.y = required_contents_size.y.max(child_expand_req_y);
                                }
                                Orientation::VERTICAL => {
                                    required_contents_size_hint.x =
                                        required_contents_size_hint.x.max(child_size_hint_x);
                                    required_contents_size_hint.y += child_size_hint_y;
                                    required_contents_size.x = required_contents_size.x.max(child_expand_req_x);
                                    required_contents_size.y += child_expand_req_y;
                                }
                            },
                        }
                    }
                }
                self._required_contents_size = required_contents_size;
                self._required_contents_size_hint = required_contents_size_hint;
            }
        }
    }

    pub(super) fn update_layout_area(
        &mut self,
        parent_layout_type: UILayoutType,
        parent_layout_orientation: Orientation,
        parent_halign: HorizontalAlign,
        parent_valign: VerticalAlign,
        parent_contents_area: &Vector4<f32>,
        parent_contents_area_size: &Vector2<f32>,
        required_contents_size: &Vector2<f32>,
        parent_required_contents_size_hint: &Vector2<f32>,
        parent_non_hint_contents_size: &Vector2<f32>,
        parent_renderable_area: &Vector4<f32>,
        border: f32,
        parent_round: f32,
        ui_area_pos: &mut Vector2<f32>,
        _update_depth: u32,
        dpi_scale: f32,
        counts: &mut UILayoutUpdateCounts,
    ) {
        counts.total_component_bounds += 1;

        let component_dpi_scale = if self._enable_dpi_scale { dpi_scale } else { 1.0 };
        let scaled_margin_left = self.get_margin_left() * component_dpi_scale;
        let scaled_margin_top = self.get_margin_top() * component_dpi_scale;
        let scaled_margin_right = self.get_margin_right() * component_dpi_scale;
        let scaled_margin_bottom = self.get_margin_bottom() * component_dpi_scale;

        let remaining_contents_size = Vector2::new(
            (parent_contents_area_size.x - parent_non_hint_contents_size.x).max(0.0),
            (parent_contents_area_size.y - parent_non_hint_contents_size.y).max(0.0),
        );

        // update size_hint based on finalized parent_contents_area_size
        if let Some(size_hint_x) = self.get_size_hint_x() {
            let target_ui_size_x = match parent_layout_type {
                UILayoutType::BoxLayout => match parent_layout_orientation {
                    Orientation::HORIZONTAL => {
                        remaining_contents_size.x * size_hint_x / 1.0f32.max(parent_required_contents_size_hint.x)
                    }
                    Orientation::VERTICAL => parent_contents_area_size.x * size_hint_x,
                },
                _ => parent_contents_area_size.x * size_hint_x,
            };
            let mut contents_size_x = (target_ui_size_x - (self._spaces.x + self._spaces.z)).max(0.0);
            if self.get_expandable_x() {
                contents_size_x = contents_size_x.max(self._required_contents_size.x.max(self._text_contents_size.x));
            }
            self._base_ui_size.x = contents_size_x + self._spaces.x + self._spaces.z;
            self._base_contents_area_size.x = contents_size_x;
            self._ui_size.x = self._base_ui_size.x;
            self._contents_area_size.x = self._base_contents_area_size.x;
        }

        if let Some(size_hint_y) = self.get_size_hint_y() {
            let target_ui_size_y = match parent_layout_type {
                UILayoutType::BoxLayout => match parent_layout_orientation {
                    Orientation::VERTICAL => {
                        remaining_contents_size.y * size_hint_y / 1.0f32.max(parent_required_contents_size_hint.y)
                    }
                    Orientation::HORIZONTAL => parent_contents_area_size.y * size_hint_y,
                },
                _ => parent_contents_area_size.y * size_hint_y,
            };
            let mut contents_size_y = (target_ui_size_y - (self._spaces.y + self._spaces.w)).max(0.0);
            if self.get_expandable_y() {
                contents_size_y = contents_size_y.max(self._required_contents_size.y.max(self._text_contents_size.y));
            }
            self._base_ui_size.y = contents_size_y + self._spaces.y + self._spaces.w;
            self._base_contents_area_size.y = contents_size_y;
            self._ui_size.y = self._base_ui_size.y;
            self._contents_area_size.y = self._base_contents_area_size.y;
        }

        match parent_layout_type {
            UILayoutType::FloatLayout => {
                let base_x = match self.get_pos_hint_x() {
                    None => parent_contents_area.x + self.get_pos_x() * component_dpi_scale,
                    Some(ratio) => {
                        parent_contents_area.x
                            + parent_contents_area_size.x * ratio
                            + self.get_pos_x() * component_dpi_scale
                    }
                };
                self._ui_area.x = base_x - self._ui_size.x * self._ui_component_data._pivot.x;

                let base_y = match self.get_pos_hint_y() {
                    None => parent_contents_area.y + self.get_pos_y() * component_dpi_scale,
                    Some(ratio) => {
                        parent_contents_area.y
                            + parent_contents_area_size.y * ratio
                            + self.get_pos_y() * component_dpi_scale
                    }
                };
                self._ui_area.y = base_y - self._ui_size.y * self._ui_component_data._pivot.y;
            }
            UILayoutType::BoxLayout => match parent_layout_orientation {
                Orientation::HORIZONTAL => {
                    self._ui_area.x = ui_area_pos.x;

                    match parent_valign {
                        VerticalAlign::TOP => self._ui_area.y = ui_area_pos.y,
                        VerticalAlign::CENTER => {
                            self._ui_area.y = ui_area_pos.y + (required_contents_size.y - self._ui_size.y) * 0.5;
                        }
                        VerticalAlign::BOTTOM => {
                            self._ui_area.y = ui_area_pos.y + (required_contents_size.y - self._ui_size.y)
                        }
                    }
                }
                Orientation::VERTICAL => {
                    self._ui_area.y = ui_area_pos.y;

                    match parent_halign {
                        HorizontalAlign::LEFT => self._ui_area.x = ui_area_pos.x,
                        HorizontalAlign::CENTER => {
                            self._ui_area.x = ui_area_pos.x + (required_contents_size.x - self._ui_size.x) * 0.5
                        }
                        HorizontalAlign::RIGHT => {
                            self._ui_area.x = ui_area_pos.x + (required_contents_size.x - self._ui_size.x)
                        }
                    }
                }
            },
        }

        // update ui area
        self._ui_area.z = self._ui_area.x + self._ui_size.x;
        self._ui_area.w = self._ui_area.y + self._ui_size.y;

        self._render_area.x = self._ui_area.x + scaled_margin_left;
        self._render_area.y = self._ui_area.y + scaled_margin_top;
        self._render_area.z = self._ui_area.z - scaled_margin_right;
        self._render_area.w = self._ui_area.w - scaled_margin_bottom;

        let renderable_area_border = 0f32.max(border - 2.0 * component_dpi_scale);
        self._renderable_area_border = renderable_area_border;
        self._renderable_area_round = parent_round;
        self._parent_renderable_area_border = border;
        self._parent_renderable_area.clone_from(parent_renderable_area);
        if self._ignore_parent_renderable_area {
            self._renderable_area.clone_from(&self._render_area);
        } else {
            self._renderable_area.x = self._render_area.x.max(parent_renderable_area.x + renderable_area_border);
            self._renderable_area.y = self._render_area.y.max(parent_renderable_area.y + renderable_area_border);
            self._renderable_area.z = self._render_area.z.min(parent_renderable_area.z - renderable_area_border);
            self._renderable_area.w = self._render_area.w.min(parent_renderable_area.w - renderable_area_border);
        }

        self._contents_area.x = self._ui_area.x + self._spaces.x;
        self._contents_area.y = self._ui_area.y + self._spaces.y;
        self._contents_area.z = self._ui_area.z - self._spaces.z;
        self._contents_area.w = self._ui_area.w - self._spaces.w;

        let pivot = Vector3::new(
            (self._render_area.x + self._render_area.z) * 0.5,
            (self._render_area.y + self._render_area.w) * 0.5,
            0.0,
        );
        self._transform.set_position(&pivot);

        self._changed_render_data = true;
    }

    pub(super) fn recursive_update_layout(
        &mut self,
        mut inherit_changed_layout: bool,
        update_depth: u32,
        font_data: &FontData,
        dpi_scale: f32,
        counts: &mut UILayoutUpdateCounts,
    ) {
        if self._changed_layout {
            inherit_changed_layout = true;
        }

        if self._enable && (inherit_changed_layout || self._changed_deep_child_layout) {
            counts.total_arrange_layout_tree += 1;
            if inherit_changed_layout || self._changed_child_layout {
                let (inherit_renderable_area, inherit_border, inherit_round) = if self._enable_renderable_area {
                    let area = Vector4::new(
                        self._contents_area.x.max(self._renderable_area.x),
                        self._contents_area.y.max(self._renderable_area.y),
                        self._contents_area.z.min(self._renderable_area.z),
                        self._contents_area.w.min(self._renderable_area.w),
                    );
                    let scale = if self._enable_dpi_scale { dpi_scale } else { 1.0 };
                    (area, self.get_border() * scale, self.get_round() * scale)
                } else if self._ignore_parent_renderable_area {
                    (self._render_area, 0.0, 0.0)
                } else {
                    (
                        self._parent_renderable_area,
                        self._parent_renderable_area_border,
                        self._renderable_area_round,
                    )
                };

                // calculate actual_required_contents_size and non_hint_contents_size for BoxLayout alignments
                let mut actual_required_contents_size = self._required_contents_size;
                let mut non_hint_contents_size = Vector2::<f32>::zeros();
                if UILayoutType::BoxLayout == self.get_layout_type() {
                    for child in self._children.iter() {
                        let child_ui_instance = ptr_as_ref(*child);
                        if child_ui_instance._enable {
                            if child_ui_instance.get_size_hint_x().is_none() {
                                match self.get_layout_orientation() {
                                    Orientation::HORIZONTAL => {
                                        non_hint_contents_size.x += child_ui_instance._ui_size.x;
                                    }
                                    Orientation::VERTICAL => {
                                        non_hint_contents_size.x =
                                            non_hint_contents_size.x.max(child_ui_instance._ui_size.x);
                                    }
                                }
                            }
                            if child_ui_instance.get_size_hint_y().is_none() {
                                match self.get_layout_orientation() {
                                    Orientation::VERTICAL => {
                                        non_hint_contents_size.y += child_ui_instance._ui_size.y;
                                    }
                                    Orientation::HORIZONTAL => {
                                        non_hint_contents_size.y =
                                            non_hint_contents_size.y.max(child_ui_instance._ui_size.y);
                                    }
                                }
                            }
                        }
                    }

                    let remaining_contents_size = Vector2::new(
                        (self._contents_area_size.x - non_hint_contents_size.x).max(0.0),
                        (self._contents_area_size.y - non_hint_contents_size.y).max(0.0),
                    );

                    actual_required_contents_size = Vector2::zeros();
                    for child in self._children.iter() {
                        let child_ui_instance = ptr_as_ref(*child);
                        if child_ui_instance._enable {
                            let mut child_size = child_ui_instance._ui_size;
                            if let Some(size_hint_x) = child_ui_instance.get_size_hint_x() {
                                let target_ui_size_x = match self.get_layout_orientation() {
                                    Orientation::HORIZONTAL => {
                                        remaining_contents_size.x * size_hint_x
                                            / 1.0f32.max(self._required_contents_size_hint.x)
                                    }
                                    Orientation::VERTICAL => self._contents_area_size.x * size_hint_x,
                                };
                                let mut contents_size_x = (target_ui_size_x
                                    - (child_ui_instance._spaces.x + child_ui_instance._spaces.z))
                                    .max(0.0);
                                if child_ui_instance.get_expandable_x() {
                                    contents_size_x = contents_size_x.max(
                                        child_ui_instance
                                            ._required_contents_size
                                            .x
                                            .max(child_ui_instance._text_contents_size.x),
                                    );
                                }
                                child_size.x =
                                    contents_size_x + child_ui_instance._spaces.x + child_ui_instance._spaces.z;
                            }
                            if let Some(size_hint_y) = child_ui_instance.get_size_hint_y() {
                                let target_ui_size_y = match self.get_layout_orientation() {
                                    Orientation::VERTICAL => {
                                        remaining_contents_size.y * size_hint_y
                                            / 1.0f32.max(self._required_contents_size_hint.y)
                                    }
                                    Orientation::HORIZONTAL => self._contents_area_size.y * size_hint_y,
                                };
                                let mut contents_size_y = (target_ui_size_y
                                    - (child_ui_instance._spaces.y + child_ui_instance._spaces.w))
                                    .max(0.0);
                                if child_ui_instance.get_expandable_y() {
                                    contents_size_y = contents_size_y.max(
                                        child_ui_instance
                                            ._required_contents_size
                                            .y
                                            .max(child_ui_instance._text_contents_size.y),
                                    );
                                }
                                child_size.y =
                                    contents_size_y + child_ui_instance._spaces.y + child_ui_instance._spaces.w;
                            }

                            match self.get_layout_orientation() {
                                Orientation::HORIZONTAL => {
                                    actual_required_contents_size.x += child_size.x;
                                    actual_required_contents_size.y = actual_required_contents_size.y.max(child_size.y);
                                }
                                Orientation::VERTICAL => {
                                    actual_required_contents_size.x = actual_required_contents_size.x.max(child_size.x);
                                    actual_required_contents_size.y += child_size.y;
                                }
                            }
                        }
                    }
                }

                if self.get_scroll_y() {
                    let max_scroll_y = (actual_required_contents_size.y - self._contents_area_size.y).max(0.0);
                    self._ui_component_data._scroll_pos.y =
                        self._ui_component_data._scroll_pos.y.clamp(0.0, max_scroll_y);
                }
                if self.get_scroll_x() {
                    let max_scroll_x = (actual_required_contents_size.x - self._contents_area_size.x).max(0.0);
                    self._ui_component_data._scroll_pos.x =
                        self._ui_component_data._scroll_pos.x.clamp(0.0, max_scroll_x);
                }
                self._layout_scroll_pos = self._ui_component_data._scroll_pos;

                // calculate child_ui_pos
                let mut child_ui_pos = Vector2::<f32>::new(
                    self._contents_area.x - self.get_scroll_pos_x(),
                    self._contents_area.y - self.get_scroll_pos_y(),
                );
                if UILayoutType::BoxLayout == self.get_layout_type() {
                    match self.get_halign() {
                        HorizontalAlign::LEFT => {}
                        HorizontalAlign::CENTER => {
                            child_ui_pos.x += (self._contents_area_size.x - actual_required_contents_size.x) * 0.5
                        }
                        HorizontalAlign::RIGHT => {
                            child_ui_pos.x += self._contents_area_size.x - actual_required_contents_size.x
                        }
                    }
                    match self.get_valign() {
                        VerticalAlign::TOP => {}
                        VerticalAlign::CENTER => {
                            child_ui_pos.y += (self._contents_area_size.y - actual_required_contents_size.y) * 0.5
                        }
                        VerticalAlign::BOTTOM => {
                            child_ui_pos.y += self._contents_area_size.y - actual_required_contents_size.y
                        }
                    }
                }

                // update children ui area
                for child in self._children.iter() {
                    let child_ui_instance = ptr_as_mut(*child);
                    if child_ui_instance.get_enable() {
                        child_ui_instance.update_layout_area(
                            self.get_layout_type(),
                            self.get_layout_orientation(),
                            self.get_halign(),
                            self.get_valign(),
                            &self._contents_area,
                            &self._contents_area_size,
                            &actual_required_contents_size,
                            &self._required_contents_size_hint,
                            &non_hint_contents_size,
                            &inherit_renderable_area,
                            inherit_border,
                            inherit_round,
                            &mut child_ui_pos,
                            update_depth + 1,
                            dpi_scale,
                            counts,
                        );

                        // update child_ui_pos
                        if UILayoutType::BoxLayout == self.get_layout_type() {
                            match self.get_layout_orientation() {
                                Orientation::HORIZONTAL => {
                                    child_ui_pos.x += child_ui_instance._ui_size.x;
                                }
                                Orientation::VERTICAL => {
                                    child_ui_pos.y += child_ui_instance._ui_size.y;
                                }
                            }
                        }
                    }
                }
            }

            // recursive update_layout
            for child in self._children.iter() {
                ptr_as_mut(*child).recursive_update_layout(
                    inherit_changed_layout,
                    update_depth + 1,
                    font_data,
                    dpi_scale,
                    counts,
                );
            }
        }

        // complete
        self.set_changed_layout(false);
        self.set_changed_child_layout(false);
        self.set_changed_deep_child_layout(false);
        self._ui_layout_state = UILayoutState::Complete;
    }

    pub(super) fn recursive_update_ui_component(&mut self, counts: &mut UILayoutUpdateCounts) {
        if self._enable == false {
            return;
        }

        counts.total_prepare_layout_state += 1;

        let mut child_index: isize = self._children.len() as isize - 1;
        while 0 <= child_index {
            let child_ui_instance = ptr_as_mut(self._children[child_index as usize]);
            child_ui_instance.recursive_update_ui_component(counts);

            if child_ui_instance.get_changed_layout() {
                self._changed_child_layout = true;
            }

            if child_ui_instance.get_changed_layout() || child_ui_instance.get_changed_deep_child_layout() {
                self._changed_deep_child_layout = true;
            }

            child_index -= 1;
        }
    }

    pub(super) fn recursive_touch_event(
        &mut self,
        delta_time: f32,
        dpi_scale: f32,
        mouse_pos: &Vector2<f32>,
        mouse_pos_delta: &Vector2<f32>,
        mouse_moved: bool,
        mouse_move_data: &MouseMoveData,
        mouse_input_data: &MouseInputData,
        joystick_input_data: &JoystickInputData,
        touch_event: &mut bool,
        wheel_scroll_consumed: &mut bool,
        gamepad_scroll_consumed: &mut bool,
    ) {
        if !self._enable || !self._visible {
            self._scrollbar_dragging_y = false;
            self._scrollbar_hovered_y = false;
            return;
        }

        let occluded_before_children = *touch_event;
        let mut scrollbar_consumed = false;

        // Pre-empt child clicks when dragging or clicking the vertical scrollbar indicator/track
        if self._scrollbar_dragging_y {
            if mouse_input_data._btn_l_hold
                && let Some(metrics) = self.compute_scrollbar_y_metrics(dpi_scale)
            {
                let travel = (metrics._track_h - metrics._thumb_h).max(1.0);
                let thumb_top =
                    (mouse_pos.y - self._scrollbar_drag_offset_y - metrics._track_area.y).clamp(0.0, travel);
                let next_scroll_y = (thumb_top / travel) * metrics._max_scroll;
                self.set_scroll_pos_y(next_scroll_y.clamp(0.0, metrics._max_scroll));
                self._scrollbar_hovered_y = true;
                self._changed_render_data = true;
                *touch_event = true;
                scrollbar_consumed = true;
            } else {
                self._scrollbar_dragging_y = false;
                self._changed_render_data = true;
            }
        } else if !*touch_event && let Some(metrics) = self.compute_scrollbar_y_metrics(dpi_scale) {
            let in_clip = self.check_collide(mouse_pos);
            let over_bar = in_clip
                && mouse_pos.x >= metrics._hit_area.x
                && mouse_pos.x <= metrics._hit_area.z
                && mouse_pos.y >= metrics._hit_area.y
                && mouse_pos.y <= metrics._hit_area.w;
            if over_bar != self._scrollbar_hovered_y {
                self._scrollbar_hovered_y = over_bar;
                self._changed_render_data = true;
            }
            if over_bar && mouse_input_data._btn_l_pressed {
                if mouse_pos.y >= metrics._thumb_area.y && mouse_pos.y <= metrics._thumb_area.w {
                    self._scrollbar_drag_offset_y = mouse_pos.y - metrics._thumb_area.y;
                } else {
                    self._scrollbar_drag_offset_y = metrics._thumb_h * 0.5;
                    let travel = (metrics._track_h - metrics._thumb_h).max(1.0);
                    let thumb_top =
                        (mouse_pos.y - self._scrollbar_drag_offset_y - metrics._track_area.y).clamp(0.0, travel);
                    let next_scroll_y = (thumb_top / travel) * metrics._max_scroll;
                    self.set_scroll_pos_y(next_scroll_y.clamp(0.0, metrics._max_scroll));
                }
                self._scrollbar_dragging_y = true;
                self._changed_render_data = true;
                *touch_event = true;
                scrollbar_consumed = true;
            }
        } else if self._scrollbar_hovered_y {
            self._scrollbar_hovered_y = false;
            self._changed_render_data = true;
        }

        if !self._children.is_empty() {
            // Snapshot children in front-to-back order with strong Rc guards so callbacks that
            // clear or rebuild `_children` cannot UAF, double-dispatch shifted siblings, or fire
            // the same frame's click onto newly added widgets.
            let owner_widgets = self._owner_widget.map(|owner_ptr| &ptr_as_ref(owner_ptr)._widgets);
            let child_snapshot: Vec<(*mut UIComponentInstance<'a>, Option<Rc<WidgetDefault<'a>>>)> = self
                ._children
                .iter()
                .enumerate()
                .rev()
                .map(|(index, &child_ptr)| {
                    let child_guard = owner_widgets.and_then(|widgets| widgets.get(index).cloned());
                    (child_ptr as *mut UIComponentInstance<'a>, child_guard)
                })
                .collect();
            for (child_ptr, _child_guard) in child_snapshot {
                if !self._children.iter().any(|&c| std::ptr::addr_eq(c, child_ptr)) {
                    continue;
                }
                let child_ui_instance = ptr_as_mut(child_ptr);
                child_ui_instance.recursive_touch_event(
                    delta_time,
                    dpi_scale,
                    mouse_pos,
                    mouse_pos_delta,
                    mouse_moved,
                    mouse_move_data,
                    mouse_input_data,
                    joystick_input_data,
                    touch_event,
                    wheel_scroll_consumed,
                    gamepad_scroll_consumed,
                );
            }
        }

        if scrollbar_consumed {
            return;
        }

        if (self.get_scroll_y() || self.get_scroll_x()) && self._enable && self._visible {
            let max_scroll_y = (self._required_contents_size.y - self._contents_area_size.y).max(0.0);
            let max_scroll_x = (self._required_contents_size.x - self._contents_area_size.x).max(0.0);
            let collided = self.check_collide(mouse_pos);
            if collided && !occluded_before_children {
                if !*wheel_scroll_consumed && self.get_scroll_y() && mouse_move_data._scroll_delta.y != 0 {
                    let delta_y = -(mouse_move_data._scroll_delta.y as f32) * SCROLL_WHEEL_SPEED;
                    let new_scroll_y = (self.get_scroll_pos_y() + delta_y).clamp(0.0, max_scroll_y);
                    self.set_scroll_pos_y(new_scroll_y);
                    *wheel_scroll_consumed = true;
                    *touch_event = true;
                }
                if !*wheel_scroll_consumed && self.get_scroll_x() && mouse_move_data._scroll_delta.x != 0 {
                    let delta_x = -(mouse_move_data._scroll_delta.x as f32) * SCROLL_WHEEL_SPEED;
                    let new_scroll_x = (self.get_scroll_pos_x() + delta_x).clamp(0.0, max_scroll_x);
                    self.set_scroll_pos_x(new_scroll_x);
                    *wheel_scroll_consumed = true;
                    *touch_event = true;
                }
                if self.get_scroll_y()
                    && self._enable_gamepad_hover_scroll
                    && !*gamepad_scroll_consumed
                    && max_scroll_y > 0.0
                {
                    let pad_up = matches!(joystick_input_data._btn_up, ButtonState::Pressed | ButtonState::Hold);
                    let pad_down = matches!(joystick_input_data._btn_down, ButtonState::Pressed | ButtonState::Hold);
                    if pad_up != pad_down {
                        let dir = if pad_down { 1.0 } else { -1.0 };
                        let step = dir * SCROLL_GAMEPAD_SPEED * delta_time.max(0.016);
                        let new_scroll_y = (self.get_scroll_pos_y() + step).clamp(0.0, max_scroll_y);
                        self.set_scroll_pos_y(new_scroll_y);
                        *gamepad_scroll_consumed = true;
                    }
                }
            }

            if !occluded_before_children && mouse_input_data._btn_m_pressed {
                if collided {
                    self._touched_middle = true;
                }
            }

            if self._touched_middle {
                if mouse_input_data._btn_m_hold {
                    if mouse_moved {
                        if self.get_scroll_y() && mouse_pos_delta.y != 0.0 {
                            let new_scroll_y = (self.get_scroll_pos_y() - mouse_pos_delta.y).clamp(0.0, max_scroll_y);
                            self.set_scroll_pos_y(new_scroll_y);
                        }
                        if self.get_scroll_x() && mouse_pos_delta.x != 0.0 {
                            let new_scroll_x = (self.get_scroll_pos_x() - mouse_pos_delta.x).clamp(0.0, max_scroll_x);
                            self.set_scroll_pos_x(new_scroll_x);
                        }
                    }
                    *touch_event = true;
                } else {
                    self._touched_middle = false;
                }
            }
        }

        if self._touched {
            if self.get_touchable() && mouse_input_data._btn_l_hold {
                if mouse_moved {
                    self.on_touch_move(mouse_pos, mouse_pos_delta);
                }
            } else {
                if self.get_touchable() {
                    self.on_touch_up(mouse_pos, mouse_pos_delta);
                } else {
                    self.reset_touch_state();
                }
            }
            *touch_event = true;
        } else if self.get_touchable() && false == *touch_event {
            let collided = self.check_collide(mouse_pos);
            if collided && self._touched_over == false {
                self.on_touch_over(mouse_pos, mouse_pos_delta);
            } else if collided == false && self._touched_over {
                self.on_touch_out(mouse_pos, mouse_pos_delta);
            }

            if mouse_input_data._btn_l_pressed {
                if collided {
                    //self._viewport_manager.focused_widget = self
                    self.on_touch_down(mouse_pos, mouse_pos_delta);
                } else if self.get_has_cursor() {
                    //self._viewport_manager.focused_widget = None
                }
            }
        } else {
            if self._touched_over {
                self.on_touch_out(mouse_pos, mouse_pos_delta);
            }
        }

        if self._touched || self._touched_over {
            *touch_event = true;
        }
    }
}
