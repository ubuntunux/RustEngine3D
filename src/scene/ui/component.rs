use super::*;

impl<'a> UIComponentInstance<'a> {
    pub fn get_owner_widget(&self) -> &WidgetDefault<'a> {
        ptr_as_ref(self._owner_widget.unwrap())
    }
    pub fn has_parent(&self) -> bool {
        false == self._parent.is_null()
    }
    pub fn get_parent(&self) -> &UIComponentInstance<'a> {
        ptr_as_ref(self._parent)
    }
    pub fn set_parent(&mut self, parent: *const UIComponentInstance<'a>) {
        if false == self._parent.is_null() {
            panic!("Widget already has parent");
        }
        self._parent = parent;
    }
    pub fn get_num_children(&self) -> usize {
        self._children.len()
    }
    pub fn get_child(&self, index: usize) -> *const UIComponentInstance<'a> {
        if index < self.get_num_children() {
            self._children[index]
        } else {
            std::ptr::null()
        }
    }
    pub fn get_children(&self) -> &Vec<*const UIComponentInstance<'a>> {
        &self._children
    }
    pub fn clear_children(&mut self) {
        for child in self._children.iter() {
            ptr_as_mut(*child).clear_children();
        }
        self._children.clear();
        self.set_changed_layout(true);
    }
    pub fn check_collide(&self, touched_pos: &Vector2<f32>) -> bool {
        let check_area = if self._ignore_parent_renderable_area {
            &self._render_area
        } else {
            &self._renderable_area
        };
        check_area.x <= touched_pos.x
            && touched_pos.x < check_area.z
            && check_area.y <= touched_pos.y
            && touched_pos.y < check_area.w
    }

    pub fn on_touch_down(&mut self, touched_pos: &Vector2<f32>, touched_pos_delta: &Vector2<f32>) {
        if self.get_touchable() || self.get_draggable() {
            let mut touched: bool = true;
            let component_dpi_scale = if self._enable_dpi_scale {
                get_global_dpi_scale()
            } else {
                1.0
            };
            let ref_touched_pos = touched_pos / component_dpi_scale;
            let ref_touched_pos_delta = touched_pos_delta / component_dpi_scale;

            self._touch_start_pos.x = ref_touched_pos.x;
            self._touch_start_pos.y = ref_touched_pos.y;
            let touched_offset_x = self.get_pos_x() - ref_touched_pos.x;
            let touched_offset_y = self.get_pos_y() - ref_touched_pos.y;

            let check_thickness: f32 = 10.0;
            self._touch_corner_flags = UICornerFlags::NONE;
            if touched_offset_x.abs() <= check_thickness {
                self._touch_corner_flags.insert(UICornerFlags::LEFT);
            } else if (touched_offset_x + self.get_size_x()).abs() <= check_thickness {
                self._touch_corner_flags.insert(UICornerFlags::RIGHT);
            }

            if touched_offset_y.abs() <= check_thickness {
                self._touch_corner_flags.insert(UICornerFlags::TOP);
            } else if (touched_offset_y + self.get_size_y()).abs() <= check_thickness {
                self._touch_corner_flags.insert(UICornerFlags::BOTTOM);
            }

            if self._callback_touch_down.is_some() {
                touched = self._callback_touch_down.as_ref().unwrap()(
                    ptr_as_mut(self),
                    &ref_touched_pos,
                    &ref_touched_pos_delta,
                );
            }

            if (self.get_touchable() || self.get_draggable()) && self._enable && self._visible {
                self.set_touched(touched);
            } else {
                self.reset_touch_state();
            }
        }
    }
    pub fn on_touch_move(&mut self, touched_pos: &Vector2<f32>, touched_pos_delta: &Vector2<f32>) {
        if self._touched {
            if self.get_touchable() || self.get_draggable() {
                let component_dpi_scale = if self._enable_dpi_scale {
                    get_global_dpi_scale()
                } else {
                    1.0
                };
                let ref_touched_pos = touched_pos / component_dpi_scale;
                let ref_touched_pos_delta = touched_pos_delta / component_dpi_scale;

                if self.get_draggable() {
                    if self._touch_corner_flags == UICornerFlags::NONE {
                        self.set_pos(
                            self.get_pos().x + ref_touched_pos_delta.x,
                            self.get_pos().y + ref_touched_pos_delta.y,
                        );
                    }
                }

                if self.get_resizable_x() {
                    if self._touch_corner_flags.contains(UICornerFlags::LEFT) {
                        let size_x = 0f32.max(self.get_size_x() - ref_touched_pos_delta.x);
                        self.set_size_x(size_x);
                        if 0.0 < size_x {
                            self.set_pos_x(self.get_pos_x() + ref_touched_pos_delta.x);
                        }
                    } else if self._touch_corner_flags.contains(UICornerFlags::RIGHT) {
                        self.set_size_x(0f32.max(self.get_size_x() + ref_touched_pos_delta.x));
                    }
                }

                if self.get_resizable_y() {
                    if self._touch_corner_flags.contains(UICornerFlags::TOP) {
                        let size_y = 0f32.max(self.get_size_y() - ref_touched_pos_delta.y);
                        self.set_size_y(size_y);
                        if 0.0 < size_y {
                            self.set_pos_y(self.get_pos_y() + ref_touched_pos_delta.y);
                        }
                    } else if self._touch_corner_flags.contains(UICornerFlags::BOTTOM) {
                        self.set_size_y(0f32.max(self.get_size_y() + ref_touched_pos_delta.y));
                    }
                }

                if let Some(callback_touch_move) = self._callback_touch_move.as_ref() {
                    callback_touch_move(self, &ref_touched_pos, &ref_touched_pos_delta);
                }
                self._changed_render_data = true;
            }
        }
    }
    pub fn on_touch_up(&mut self, touched_pos: &Vector2<f32>, touched_pos_delta: &Vector2<f32>) {
        if self._touched {
            if self.get_touchable() || self.get_draggable() {
                let component_dpi_scale = if self._enable_dpi_scale {
                    get_global_dpi_scale()
                } else {
                    1.0
                };
                let ref_touched_pos = touched_pos / component_dpi_scale;
                let ref_touched_pos_delta = touched_pos_delta / component_dpi_scale;
                self._touch_corner_flags = UICornerFlags::NONE;

                if self.get_draggable() {
                    if self._touch_corner_flags == UICornerFlags::NONE {
                        self.set_pos(
                            self.get_pos().x + ref_touched_pos_delta.x,
                            self.get_pos().y + ref_touched_pos_delta.y,
                        );
                    }
                }

                if let Some(callback_touch_up) = self._callback_touch_up.as_ref() {
                    callback_touch_up(self, &ref_touched_pos, &ref_touched_pos_delta);
                }
            }
            self.set_touched(false);
        }
    }
    pub fn on_touch_over(&mut self, touched_pos: &Vector2<f32>, touched_pos_delta: &Vector2<f32>) {
        if self.get_touchable() || self.get_draggable() {
            let component_dpi_scale = if self._enable_dpi_scale {
                get_global_dpi_scale()
            } else {
                1.0
            };
            let ref_touched_pos = touched_pos / component_dpi_scale;
            let ref_touched_pos_delta = touched_pos_delta / component_dpi_scale;
            if let Some(callback) = &self._callback_touch_over {
                callback(self, &ref_touched_pos, &ref_touched_pos_delta);
            }
            self._changed_render_data = true;
            self._touched_over = true;
        }
    }
    pub fn on_touch_out(&mut self, touched_pos: &Vector2<f32>, touched_pos_delta: &Vector2<f32>) {
        if self.get_touchable() || self.get_draggable() {
            let component_dpi_scale = if self._enable_dpi_scale {
                get_global_dpi_scale()
            } else {
                1.0
            };
            let ref_touched_pos = touched_pos / component_dpi_scale;
            let ref_touched_pos_delta = touched_pos_delta / component_dpi_scale;
            if let Some(callback) = &self._callback_touch_out {
                callback(self, &ref_touched_pos, &ref_touched_pos_delta);
            }
            self._changed_render_data = true;
            self._touched_over = false;
        }
    }
    pub fn get_pivot(&self) -> &Vector3<f32> {
        self._transform.get_position()
    }
    pub fn get_spaces(&self) -> &Vector4<f32> {
        &self._spaces
    }
    pub fn get_layout_type(&self) -> UILayoutType {
        self._ui_component_data._layout_type
    }
    pub fn set_layout_type(&mut self, layout_type: UILayoutType) {
        self._ui_component_data._layout_type = layout_type;
    }
    pub fn get_layout_orientation(&self) -> Orientation {
        self._ui_component_data._layout_orientation
    }
    pub fn set_layout_orientation(&mut self, layout_orientation: Orientation) {
        self._ui_component_data._layout_orientation = layout_orientation;
    }
    pub fn get_pos_x(&self) -> f32 {
        self._ui_component_data._pos.x
    }
    pub fn get_pos_y(&self) -> f32 {
        self._ui_component_data._pos.y
    }
    pub fn get_pos(&self) -> &Vector2<f32> {
        &self._ui_component_data._pos
    }
    pub fn get_enable_dpi_scale(&self) -> bool {
        self._enable_dpi_scale
    }
    pub fn set_enable_dpi_scale(&mut self, enable_dpi_scale: bool) {
        if enable_dpi_scale != self._enable_dpi_scale {
            self._enable_dpi_scale = enable_dpi_scale;
            self.set_changed_layout(true);
        }
    }
    pub fn set_pos(&mut self, x: f32, y: f32) {
        self.set_pos_x(x);
        self.set_pos_y(y);
    }
    pub fn set_pos_x(&mut self, x: f32) {
        if x != self._ui_component_data._pos.x {
            self._ui_component_data._pos.x = x;
            self.set_changed_layout(true);
        }
    }
    pub fn set_pos_y(&mut self, y: f32) {
        if y != self._ui_component_data._pos.y {
            self._ui_component_data._pos.y = y;
            self.set_changed_layout(true);
        }
    }

    pub fn get_pos_hint_x(&self) -> Option<f32> {
        self._ui_component_data._pos_hint_x
    }
    pub fn get_pos_hint_y(&self) -> Option<f32> {
        self._ui_component_data._pos_hint_y
    }
    pub fn set_pos_hint_x(&mut self, pos_hint_x: Option<f32>) {
        if pos_hint_x != self._ui_component_data._pos_hint_x {
            self._ui_component_data._pos_hint_x = pos_hint_x;
            self.set_changed_layout(true);
        }
    }
    pub fn set_pos_hint_y(&mut self, pos_hint_y: Option<f32>) {
        if pos_hint_y != self._ui_component_data._pos_hint_y {
            self._ui_component_data._pos_hint_y = pos_hint_y;
            self.set_changed_layout(true);
        }
    }
    pub fn set_pos_hint(&mut self, pos_hint_x: Option<f32>, pos_hint_y: Option<f32>) {
        self.set_pos_hint_x(pos_hint_x);
        self.set_pos_hint_y(pos_hint_y);
    }
    pub fn get_ui_pivot(&self) -> Vector2<f32> {
        self._ui_component_data._pivot
    }
    pub fn set_pivot(&mut self, x: f32, y: f32) {
        if self._ui_component_data._pivot.x != x || self._ui_component_data._pivot.y != y {
            self._ui_component_data._pivot = Vector2::new(x, y);
            self.set_changed_layout(true);
        }
    }
    pub fn set_pivot_preset(&mut self, pivot: Vector2<f32>) {
        self.set_pivot(pivot.x, pivot.y);
    }
    pub fn get_ui_area(&self) -> &Vector4<f32> {
        &self._ui_area
    }
    pub fn get_ui_size(&self) -> &Vector2<f32> {
        &self._ui_size
    }
    pub fn get_size(&self) -> &Vector2<f32> {
        &self._ui_component_data._size
    }
    pub fn get_size_x(&self) -> f32 {
        self._ui_component_data._size.x
    }
    pub fn get_size_y(&self) -> f32 {
        self._ui_component_data._size.y
    }
    pub fn set_size(&mut self, size_x: f32, size_y: f32) {
        self.set_size_x(size_x);
        self.set_size_y(size_y);
    }
    pub fn set_size_x(&mut self, size_x: f32) {
        if size_x != self._ui_component_data._size.x || self._ui_component_data._size_hint_x.is_some() {
            self._ui_component_data._size_hint_x = None;
            self._ui_component_data._size.x = size_x;
            self.set_changed_layout(true);
            // log::info!("set_size_x");
        }
    }
    pub fn set_size_y(&mut self, size_y: f32) {
        if size_y != self._ui_component_data._size.y || self._ui_component_data._size_hint_y.is_some() {
            self._ui_component_data._size_hint_y = None;
            self._ui_component_data._size.y = size_y;
            self.set_changed_layout(true);
            // log::info!("set_size_y");
        }
    }
    pub fn get_size_hint_x(&self) -> Option<f32> {
        self._ui_component_data._size_hint_x
    }
    pub fn get_size_hint_y(&self) -> Option<f32> {
        self._ui_component_data._size_hint_y
    }
    pub fn set_size_hint_x(&mut self, size_hint_x: Option<f32>) {
        if size_hint_x != self._ui_component_data._size_hint_x {
            self._ui_component_data._size_hint_x = size_hint_x;
            self.set_changed_layout(true);
        }
    }
    pub fn set_size_hint_y(&mut self, size_hint_y: Option<f32>) {
        if size_hint_y != self._ui_component_data._size_hint_y {
            self._ui_component_data._size_hint_y = size_hint_y;
            self.set_changed_layout(true);
        }
    }
    pub fn get_rotation(&self) -> f32 {
        self._ui_component_data._rotation
    }
    pub fn set_rotation(&mut self, rotation: f32) {
        self._ui_component_data._rotation = rotation;
        self._changed_render_data = true;
    }
    pub fn set_margin(&mut self, margin: f32) {
        self.set_margins(Vector4::new(margin, margin, margin, margin));
    }
    pub fn set_margins(&mut self, margin: Vector4<f32>) {
        if margin != self._ui_component_data._margin {
            self._ui_component_data._margin = margin;
            self.set_changed_layout(true);
            // log::info!("set_margins");
        }
    }
    fn set_margin_inner(&mut self, index: usize, margin: f32) {
        if margin != self._ui_component_data._margin[index] {
            self._ui_component_data._margin[index] = margin;
            self.set_changed_layout(true);
            // log::info!("set_margin_inner");
        }
    }
    pub fn get_margin(&self) -> &Vector4<f32> {
        &self._ui_component_data._margin
    }
    pub fn get_margin_left(&self) -> f32 {
        self._ui_component_data._margin.x
    }
    pub fn get_margin_top(&self) -> f32 {
        self._ui_component_data._margin.y
    }
    pub fn get_margin_right(&self) -> f32 {
        self._ui_component_data._margin.z
    }
    pub fn get_margin_bottom(&self) -> f32 {
        self._ui_component_data._margin.w
    }
    pub fn set_margin_left(&mut self, margin: f32) {
        self.set_margin_inner(UI_INDEX_LEFT, margin);
    }
    pub fn set_margin_top(&mut self, margin: f32) {
        self.set_margin_inner(UI_INDEX_TOP, margin);
    }
    pub fn set_margin_right(&mut self, margin: f32) {
        self.set_margin_inner(UI_INDEX_RIGHT, margin);
    }
    pub fn set_margin_bottom(&mut self, margin: f32) {
        self.set_margin_inner(UI_INDEX_BOTTOM, margin);
    }

    pub fn set_padding(&mut self, padding: f32) {
        self.set_paddings(Vector4::new(padding, padding, padding, padding));
    }
    pub fn set_paddings(&mut self, padding: Vector4<f32>) {
        if padding != self._ui_component_data._padding {
            self._ui_component_data._padding = padding;
            self.set_changed_layout(true);
            // log::info!("set_paddings");
        }
    }
    fn set_padding_inner(&mut self, index: usize, padding: f32) {
        if padding != self._ui_component_data._padding[index] {
            self._ui_component_data._padding[index] = padding;
            self.set_changed_layout(true);
            // log::info!("set_padding_inner");
        }
    }
    pub fn get_padding(&self) -> &Vector4<f32> {
        &self._ui_component_data._padding
    }
    pub fn get_padding_left(&self) -> f32 {
        self._ui_component_data._padding.x
    }
    pub fn get_padding_top(&self) -> f32 {
        self._ui_component_data._padding.y
    }
    pub fn get_padding_right(&self) -> f32 {
        self._ui_component_data._padding.z
    }
    pub fn get_padding_bottom(&self) -> f32 {
        self._ui_component_data._padding.w
    }
    pub fn set_padding_left(&mut self, padding: f32) {
        self.set_padding_inner(UI_INDEX_LEFT, padding);
    }
    pub fn set_padding_top(&mut self, padding: f32) {
        self.set_padding_inner(UI_INDEX_TOP, padding);
    }
    pub fn set_padding_right(&mut self, padding: f32) {
        self.set_padding_inner(UI_INDEX_RIGHT, padding);
    }
    pub fn set_padding_bottom(&mut self, padding: f32) {
        self.set_padding_inner(UI_INDEX_BOTTOM, padding);
    }
    pub fn get_halign(&self) -> HorizontalAlign {
        self._ui_component_data._halign
    }
    pub fn set_halign(&mut self, halign: HorizontalAlign) {
        if halign != self._ui_component_data._halign {
            self._ui_component_data._halign = halign;
            self.set_changed_layout(true);
            // log::info!("set_halign");
        }
    }
    pub fn get_valign(&self) -> VerticalAlign {
        self._ui_component_data._valign
    }
    pub fn set_valign(&mut self, valign: VerticalAlign) {
        if valign != self._ui_component_data._valign {
            self._ui_component_data._valign = valign;
            self.set_changed_layout(true);
            // log::info!("set_valign");
        }
    }
    pub fn get_changed_layout(&self) -> bool {
        self._changed_layout
    }
    pub fn set_changed_layout(&mut self, changed_layout: bool) {
        self._changed_layout = changed_layout;
    }
    pub fn get_changed_child_layout(&self) -> bool {
        self._changed_child_layout
    }
    pub fn set_changed_child_layout(&mut self, changed_child_layout: bool) {
        self._changed_child_layout = changed_child_layout;
    }
    pub fn get_changed_deep_child_layout(&self) -> bool {
        self._changed_deep_child_layout
    }
    pub fn set_changed_deep_child_layout(&mut self, changed_deep_child_layout: bool) {
        self._changed_deep_child_layout = changed_deep_child_layout;
    }
    pub fn get_render_area(&self) -> &Vector4<f32> {
        &self._render_area
    }
    pub fn get_renderable_area(&self) -> &Vector4<f32> {
        &self._renderable_area
    }
    pub fn get_contents_area(&self) -> &Vector4<f32> {
        &self._contents_area
    }
    pub fn get_renderable(&self) -> bool {
        self._renderable
    }
    pub fn set_renderable(&mut self, renderable: bool) {
        if renderable != self._renderable {
            self._renderable = renderable;
            self._changed_render_data = true;
        }
    }
    pub fn get_renderable_area_border(&self) -> f32 {
        self._renderable_area_border
    }
    pub fn set_renderable_area_border(&mut self, renderable_area_border: f32) {
        self._renderable_area_border = renderable_area_border;
    }
    pub fn get_renderable_area_round(&self) -> f32 {
        self._renderable_area_round
    }
    pub fn set_renderable_area_round(&mut self, renderable_area_round: f32) {
        self._renderable_area_round = renderable_area_round;
    }
    pub fn get_enable_renderable_area(&self) -> bool {
        self._enable_renderable_area
    }
    pub fn set_enable_renderable_area(&mut self, enable_renderable_area: bool) {
        if self._enable_renderable_area != enable_renderable_area {
            self._enable_renderable_area = enable_renderable_area;
            self._changed_render_data = true;
        }
    }
    pub fn get_enable_nine_slice(&self) -> bool {
        self._enable_nine_slice
    }
    pub fn set_enable_nine_slice(&mut self, enable_nine_slice: bool) {
        if self._enable_nine_slice != enable_nine_slice {
            self._enable_nine_slice = enable_nine_slice;
            self._changed_render_data = true;
        }
    }
    pub fn get_ignore_parent_renderable_area(&self) -> bool {
        self._ignore_parent_renderable_area
    }
    pub fn set_ignore_parent_renderable_area(&mut self, ignore: bool) {
        if self._ignore_parent_renderable_area != ignore {
            self._ignore_parent_renderable_area = ignore;
            self._changed_render_data = true;
            self._changed_layout = true;
        }
    }
    pub fn get_texture_wrap_mode(&self) -> vk::SamplerAddressMode {
        self._texture_wrap_mode
    }
    pub fn set_texture_wrap_mode(&mut self, texture_wrap_mode: vk::SamplerAddressMode) {
        self._texture_wrap_mode = texture_wrap_mode;
    }
    pub fn get_enable(&self) -> bool {
        self._enable
    }
    pub fn reset_touch_state(&mut self) {
        self._touched = false;
        self._touched_over = false;
        self._touched_middle = false;
        self._scrollbar_dragging_y = false;
        self._scrollbar_hovered_y = false;
        self._scrollbar_drag_offset_y = 0.0;
        self._touch_corner_flags = UICornerFlags::NONE;
    }
    pub fn set_enable(&mut self, enable: bool) {
        if enable != self._enable {
            self._enable = enable;
            if !enable {
                self.reset_touch_state();
            }
            self._changed_render_data = true;
            self._changed_layout = true;
        }
    }
    pub fn get_visible(&self) -> bool {
        self._visible
    }
    pub fn set_visible(&mut self, visible: bool) {
        if visible != self._visible {
            self._visible = visible;
            if !visible {
                self.reset_touch_state();
            }
            self._changed_render_data = true;
            self._changed_layout = true;
        }
    }
    pub fn get_opacity(&self) -> f32 {
        self._opacity
    }
    pub fn set_opacity(&mut self, opacity: f32) {
        if opacity != self._opacity {
            self._opacity = opacity;
            self._changed_render_data = true;
        }
    }
    pub fn get_color(&self) -> u32 {
        self._ui_component_data._color
    }
    pub fn get_touched_color(&self) -> u32 {
        self._ui_component_data._touched_color
    }
    pub fn get_touched_over_color(&self) -> u32 {
        self._ui_component_data._touched_over_color
    }
    pub fn set_color(&mut self, color: u32) {
        if color != self._ui_component_data._color {
            self._ui_component_data._color = color;
            self._changed_render_data = true;
        }
    }
    pub fn set_touched_color(&mut self, color: u32) {
        if color != self._ui_component_data._touched_color {
            self._ui_component_data._touched_color = color;
            self._changed_render_data = true;
        }
    }
    pub fn set_touched_over_color(&mut self, color: u32) {
        if color != self._ui_component_data._touched_over_color {
            self._ui_component_data._touched_over_color = color;
            self._changed_render_data = true;
        }
    }
    pub fn get_border_color(&self) -> u32 {
        self._ui_component_data._border_color
    }
    pub fn set_border_color(&mut self, color: u32) {
        if color != self._ui_component_data._border_color {
            self._ui_component_data._border_color = color;
            self._changed_render_data = true;
        }
    }
    pub fn get_touched_border_color(&self) -> u32 {
        self._ui_component_data._touched_border_color
    }
    pub fn set_touched_border_color(&mut self, color: u32) {
        if color != self._ui_component_data._touched_border_color {
            self._ui_component_data._touched_border_color = color;
            self._changed_render_data = true;
        }
    }
    pub fn get_touched_over_border_color(&self) -> u32 {
        self._ui_component_data._touched_over_border_color
    }
    pub fn set_touched_over_border_color(&mut self, color: u32) {
        if color != self._ui_component_data._touched_over_border_color {
            self._ui_component_data._touched_over_border_color = color;
            self._changed_render_data = true;
        }
    }
    pub fn get_font_size(&self) -> f32 {
        self._ui_component_data._font_size
    }
    pub fn set_font_size(&mut self, font_size: f32) {
        if font_size != self._ui_component_data._font_size {
            self._ui_component_data._font_size = font_size;
            self._changed_text = true;
            self.set_changed_layout(true);
        }
    }
    pub fn get_font_color(&self) -> u32 {
        self._ui_component_data._font_color
    }
    pub fn set_font_color(&mut self, color: u32) {
        if color != self._ui_component_data._font_color {
            self._ui_component_data._font_color = color;
            self._changed_render_data = true;
        }
    }
    pub fn get_texcoord(&self) -> &Vector4<f32> {
        &self._ui_component_data._texcoord
    }
    pub fn get_material_instance(&self) -> &Option<RcRefCell<MaterialInstanceData<'a>>> {
        &self._ui_component_data._material_instance
    }
    pub fn set_material_instance(&mut self, material_instance: Option<RcRefCell<MaterialInstanceData<'a>>>) {
        self._ui_component_data._material_instance = material_instance;
        self._material_instance_ready = false;
        self._changed_render_data = true;
    }
    pub fn get_round(&self) -> f32 {
        self._ui_component_data._round
    }
    pub fn set_round(&mut self, round: f32) {
        if round != self._ui_component_data._round {
            self._ui_component_data._round = round;
            self._changed_render_data = true;
        }
    }
    pub fn get_border(&self) -> f32 {
        self._ui_component_data._border
    }
    pub fn set_border(&mut self, border: f32) {
        if border != self._ui_component_data._border {
            self._ui_component_data._border = border;
            self._changed_render_data = true;
        }
    }
    pub fn set_callback_touch_down(&mut self, callback_touch_down: Option<Box<CallbackTouchEvent<'a>>>) {
        self._callback_touch_down = callback_touch_down;
    }
    pub fn set_callback_touch_move(&mut self, callback_touch_move: Option<Box<CallbackTouchEvent<'a>>>) {
        self._callback_touch_move = callback_touch_move;
    }
    pub fn set_callback_touch_up(&mut self, callback_touch_up: Option<Box<CallbackTouchEvent<'a>>>) {
        self._callback_touch_up = callback_touch_up;
    }
    pub fn set_callback_touch_over(&mut self, callback_touch_over: Option<Box<CallbackTouchEvent<'a>>>) {
        self._callback_touch_over = callback_touch_over;
    }
    pub fn set_callback_touch_out(&mut self, callback_touch_out: Option<Box<CallbackTouchEvent<'a>>>) {
        self._callback_touch_out = callback_touch_out;
    }
    pub fn get_user_data(&self) -> *const c_void {
        self._user_data
    }
    pub fn set_user_data(&mut self, user_data: *const c_void) {
        self._user_data = user_data;
    }
    pub fn get_selected(&self) -> bool {
        self._selected
    }
    pub fn set_selected(&mut self, selected: bool) {
        if selected != self._selected {
            self._selected = selected;
            self._changed_render_data = true;
        }
    }
    pub fn get_touched(&self) -> bool {
        self._touched
    }
    pub fn set_touched(&mut self, touched: bool) {
        if touched != self._touched {
            self._touched = touched;
            self._changed_render_data = true;
        }
    }
    pub fn get_touch_start_pos(&self) -> &Vector2<f32> {
        &self._touch_start_pos
    }
    pub fn get_touch_corner_flags(&self) -> UICornerFlags {
        self._touch_corner_flags
    }
    pub fn get_draggable(&self) -> bool {
        self._ui_component_data._draggable
    }
    pub fn set_draggable(&mut self, draggable: bool) {
        self._ui_component_data._draggable = draggable;
    }
    pub fn get_touchable(&self) -> bool {
        self._ui_component_data._touchable
    }
    pub fn set_touchable(&mut self, touchable: bool) {
        if touchable != self._ui_component_data._touchable {
            self._ui_component_data._touchable = touchable;
            if !touchable {
                self.reset_touch_state();
            }
            self._changed_render_data = true;
        }
    }
    pub fn get_has_cursor(&self) -> bool {
        self._ui_component_data._has_cursor
    }
    pub fn set_has_cursor(&mut self, has_cursor: bool) {
        self._ui_component_data._has_cursor = has_cursor;
    }
    pub fn get_scroll_x(&self) -> bool {
        self._ui_component_data._scroll_x
    }
    pub fn get_scroll_y(&self) -> bool {
        self._ui_component_data._scroll_y
    }
    pub fn set_scroll_x(&mut self, scroll_x: bool) {
        if scroll_x != self._ui_component_data._scroll_x {
            self._ui_component_data._scroll_x = scroll_x;
            self.set_changed_layout(true);
            self.set_changed_child_layout(true);
        }
    }
    pub fn set_scroll_y(&mut self, scroll_y: bool) {
        if scroll_y != self._ui_component_data._scroll_y {
            self._ui_component_data._scroll_y = scroll_y;
            self.set_changed_layout(true);
            self.set_changed_child_layout(true);
        }
    }
    pub fn get_scroll_pos(&self) -> &Vector2<f32> {
        &self._ui_component_data._scroll_pos
    }
    pub fn get_scroll_pos_x(&self) -> f32 {
        self._ui_component_data._scroll_pos.x
    }
    pub fn get_scroll_pos_y(&self) -> f32 {
        self._ui_component_data._scroll_pos.y
    }
    pub fn set_scroll_pos(&mut self, pos: &Vector2<f32>) {
        if self._ui_component_data._scroll_pos != *pos {
            self._ui_component_data._scroll_pos = *pos;
            self.set_changed_layout(true);
            self.set_changed_child_layout(true);
        }
    }
    pub fn set_scroll_pos_x(&mut self, x: f32) {
        if self._ui_component_data._scroll_pos.x != x {
            self._ui_component_data._scroll_pos.x = x;
            self.set_changed_layout(true);
            self.set_changed_child_layout(true);
        }
    }
    pub fn set_scroll_pos_y(&mut self, y: f32) {
        if self._ui_component_data._scroll_pos.y != y {
            self._ui_component_data._scroll_pos.y = y;
            self.set_changed_layout(true);
            self.set_changed_child_layout(true);
        }
    }
    pub fn get_enable_gamepad_hover_scroll(&self) -> bool {
        self._enable_gamepad_hover_scroll
    }
    pub fn set_enable_gamepad_hover_scroll(&mut self, enable: bool) {
        self._enable_gamepad_hover_scroll = enable;
    }
    pub(super) fn compute_scrollbar_y_metrics(&self, dpi_scale: f32) -> Option<ScrollbarYMetrics> {
        if !self.get_scroll_y() || self._contents_area_size.y >= self._required_contents_size.y {
            return None;
        }
        let total_h = self._required_contents_size.y;
        let visible_h = self._contents_area_size.y;
        let max_scroll = total_h - visible_h;
        if max_scroll <= 0.0 || visible_h <= 0.0 {
            return None;
        }
        let component_dpi_scale = if self._enable_dpi_scale { dpi_scale } else { 1.0 };
        let bar_w = SCROLLBAR_VISUAL_WIDTH * component_dpi_scale;
        let hit_w = (SCROLLBAR_HIT_WIDTH * component_dpi_scale).max(bar_w);
        let track_h = visible_h;
        let thumb_h =
            (visible_h / total_h * track_h).max(SCROLLBAR_MIN_THUMB_HEIGHT * component_dpi_scale).min(track_h);
        let scroll_ratio = (self.get_scroll_pos_y() / max_scroll).clamp(0.0, 1.0);
        let thumb_y = self._contents_area.y + scroll_ratio * (track_h - thumb_h);
        let thumb_x = self._contents_area.z - bar_w - SCROLLBAR_MARGIN_RIGHT * component_dpi_scale;
        let hit_right = self._contents_area.z;
        let hit_left = (hit_right - hit_w).min(thumb_x);
        Some(ScrollbarYMetrics {
            _track_area: Vector4::new(thumb_x, self._contents_area.y, thumb_x + bar_w, self._contents_area.w),
            _thumb_area: Vector4::new(thumb_x, thumb_y, thumb_x + bar_w, thumb_y + thumb_h),
            _hit_area: Vector4::new(hit_left, self._contents_area.y, hit_right, self._contents_area.w),
            _track_h: track_h,
            _thumb_h: thumb_h,
            _max_scroll: max_scroll,
            _component_dpi_scale: component_dpi_scale,
        })
    }
    pub fn get_pending_ancestor_scroll_delta(&self) -> Vector2<f32> {
        let mut delta = Vector2::zeros();
        let mut parent_ptr = self._parent;
        while !parent_ptr.is_null() {
            let parent = ptr_as_ref(parent_ptr);
            if parent.get_scroll_x() || parent.get_scroll_y() {
                delta += parent._ui_component_data._scroll_pos - parent._layout_scroll_pos;
            }
            parent_ptr = parent._parent;
        }
        delta
    }
    pub fn get_effective_render_area(&self) -> Vector4<f32> {
        let pending_delta = self.get_pending_ancestor_scroll_delta();
        let mut area = Vector4::new(
            self._render_area.x - pending_delta.x,
            self._render_area.y - pending_delta.y,
            self._render_area.z - pending_delta.x,
            self._render_area.w - pending_delta.y,
        );
        if !self._ignore_parent_renderable_area {
            let mut parent_ptr = self._parent;
            while !parent_ptr.is_null() {
                let parent = ptr_as_ref(parent_ptr);
                if parent._enable_renderable_area || parent.get_scroll_x() || parent.get_scroll_y() {
                    let clip = Vector4::new(
                        parent._contents_area.x.max(parent._renderable_area.x),
                        parent._contents_area.y.max(parent._renderable_area.y),
                        parent._contents_area.z.min(parent._renderable_area.z),
                        parent._contents_area.w.min(parent._renderable_area.w),
                    );
                    if clip.z > clip.x && clip.w > clip.y {
                        area.x = area.x.max(clip.x);
                        area.y = area.y.max(clip.y);
                        area.z = area.z.min(clip.z);
                        area.w = area.w.min(clip.w);
                    }
                }
                parent_ptr = parent._parent;
            }
        }
        area
    }
    pub fn scroll_into_view(&mut self, target: &UIComponentInstance) {
        let container_area = *self.get_contents_area();
        if container_area.z <= container_area.x || container_area.w <= container_area.y {
            return;
        }
        let raw_target = if target._ui_area.z > target._ui_area.x && target._ui_area.w > target._ui_area.y {
            *target.get_ui_area()
        } else if target._render_area.z > target._render_area.x && target._render_area.w > target._render_area.y {
            *target.get_render_area()
        } else {
            return;
        };
        let pending_scroll = self._ui_component_data._scroll_pos - self._layout_scroll_pos;
        let target_area = Vector4::new(
            raw_target.x - pending_scroll.x,
            raw_target.y - pending_scroll.y,
            raw_target.z - pending_scroll.x,
            raw_target.w - pending_scroll.y,
        );

        if self.get_scroll_y() {
            let max_scroll_y = (self._required_contents_size.y - self._contents_area_size.y).max(0.0);
            let current_scroll_y = self.get_scroll_pos_y();
            let mut next_scroll_y = current_scroll_y;
            if target_area.y < container_area.y {
                let delta = container_area.y - target_area.y;
                next_scroll_y = current_scroll_y - delta;
            } else if target_area.w > container_area.w {
                let delta = target_area.w - container_area.w;
                next_scroll_y = current_scroll_y + delta;
            }
            self.set_scroll_pos_y(next_scroll_y.clamp(0.0, max_scroll_y));
        }

        if self.get_scroll_x() {
            let max_scroll_x = (self._required_contents_size.x - self._contents_area_size.x).max(0.0);
            let current_scroll_x = self.get_scroll_pos_x();
            let mut next_scroll_x = current_scroll_x;
            if target_area.x < container_area.x {
                let delta = container_area.x - target_area.x;
                next_scroll_x = current_scroll_x - delta;
            } else if target_area.z > container_area.z {
                let delta = target_area.z - container_area.z;
                next_scroll_x = current_scroll_x + delta;
            }
            self.set_scroll_pos_x(next_scroll_x.clamp(0.0, max_scroll_x));
        }
    }
    pub fn get_expandable(&self) -> (bool, bool) {
        (
            self._ui_component_data._expandable_x,
            self._ui_component_data._expandable_y,
        )
    }
    pub fn set_expandable(&mut self, expandable: bool) {
        self.set_expandable_x(expandable);
        self.set_expandable_y(expandable);
    }
    pub fn get_expandable_x(&self) -> bool {
        self._ui_component_data._expandable_x
    }
    pub fn set_expandable_x(&mut self, expandable: bool) {
        if expandable != self._ui_component_data._expandable_x {
            self._ui_component_data._expandable_x = expandable;
            self._changed_layout = true;
        }
    }
    pub fn get_expandable_y(&self) -> bool {
        self._ui_component_data._expandable_y
    }
    pub fn set_expandable_y(&mut self, expandable: bool) {
        if expandable != self._ui_component_data._expandable_y {
            self._ui_component_data._expandable_y = expandable;
            self._changed_layout = true;
        }
    }
    pub fn get_resizable(&self) -> (bool, bool) {
        (
            self._ui_component_data._resizable_x,
            self._ui_component_data._resizable_y,
        )
    }
    pub fn set_resizable(&mut self, resizable: bool) {
        self.set_resizable_x(resizable);
        self.set_resizable_y(resizable);
    }
    pub fn get_resizable_x(&self) -> bool {
        self._ui_component_data._resizable_x
    }
    pub fn set_resizable_x(&mut self, resizable: bool) {
        if resizable != self._ui_component_data._resizable_x {
            self._ui_component_data._resizable_x = resizable;
            self._changed_layout = true;
        }
    }
    pub fn get_resizable_y(&self) -> bool {
        self._ui_component_data._resizable_y
    }
    pub fn set_resizable_y(&mut self, resizable: bool) {
        if resizable != self._ui_component_data._resizable_y {
            self._ui_component_data._resizable_y = resizable;
            self._changed_layout = true;
        }
    }
    pub fn get_wrap(&self) -> bool {
        self._ui_component_data._wrap
    }
    pub fn set_wrap(&mut self, wrap: bool) {
        if wrap != self._ui_component_data._wrap {
            self._ui_component_data._wrap = wrap;
            self._changed_text = true;
            self._changed_layout = true;
        }
    }
    pub fn add_ui_component(&mut self, child_ptr: *const UIComponentInstance<'a>) {
        let child = ptr_as_mut(child_ptr);
        if child.has_parent() {
            panic!("Widget already has parent");
        }

        if false == self._children.contains(&child_ptr) {
            self._children.push(child_ptr);
            child.set_parent(self);
            self.set_changed_layout(true);
            // log::info!("add_ui_component");
        }
    }

    pub fn remove_ui_component(&mut self, child: *const UIComponentInstance<'a>) {
        if let Some(index) = self._children.iter().position(|x| *x == child) {
            // if self._viewport_manager.focused_widget is widget {
            //     self._viewport_manager.focused_widget = None
            // }
            self._children.remove(index);
            ptr_as_mut(child).set_parent(std::ptr::null());
            self.set_changed_layout(true);
            // log::info!("remove_ui_component");
        }
    }

    pub fn set_text(&mut self, text: &str) {
        if text != self._original_text {
            self._original_text = String::from(text);
            self._text = String::from(text);
            self._changed_text = true;
            self._changed_render_data = true;
            self.set_changed_layout(true);
        }
    }
}

impl<'a> WidgetDefault<'a> {
    pub fn create_widget(widget_name: &str) -> Rc<WidgetDefault<'a>> {
        let widget = Rc::new(WidgetDefault {
            _ui_widget_name: String::from(widget_name),
            _ui_widget_type: UIWidgetTypes::Default,
            _ui_component: UIComponentInstance::default(),
            _parent: None,
            _widgets: Vec::new(),
        });

        ptr_as_mut(widget.as_ref())._ui_component._owner_widget = Some(widget.as_ref());
        widget
    }
    pub fn get_ui_widget_name(&self) -> &String {
        &self._ui_widget_name
    }
    pub fn get_ui_widget_type(&self) -> UIWidgetTypes {
        self._ui_widget_type
    }
    pub fn has_cursor(&self) -> bool {
        false
    }
    pub fn get_ui_component(&self) -> &UIComponentInstance<'a> {
        &self._ui_component
    }
    pub fn get_ui_component_mut(&mut self) -> &mut UIComponentInstance<'a> {
        &mut self._ui_component
    }
    pub fn get_changed_layout(&self) -> bool {
        self._ui_component._changed_layout
    }
    pub fn clear_parent(&mut self) {
        self._parent = None;
        self._ui_component._parent = std::ptr::null();
    }
    pub fn has_parent(&self) -> bool {
        self._parent.is_some()
    }
    pub fn get_parent(&self) -> &'a WidgetDefault<'a> {
        ptr_as_ref(self._parent.unwrap())
    }
    pub fn get_parent_mut(&self) -> &'a mut WidgetDefault<'a> {
        ptr_as_mut(self._parent.unwrap())
    }
    pub fn set_parent(&mut self, widget: *const WidgetDefault<'a>) {
        if self.has_parent() {
            ptr_as_mut(self._parent.unwrap()).remove_widget(self);
        }
        self._parent = Some(widget);
        self._ui_component._parent = ptr_as_ref(widget).get_ui_component();
        self._ui_component.set_changed_child_layout(true);
        self._ui_component.set_changed_layout(true);
    }
    pub fn add_widget(&mut self, widget: &Rc<WidgetDefault<'a>>) {
        let widget_instance = ptr_as_mut(widget.as_ref());
        widget_instance.set_parent(self);
        self._widgets.push(widget.clone());
        self._ui_component._children.push(widget_instance.get_ui_component());
        self._ui_component.set_changed_child_layout(true);
        self._ui_component.set_changed_layout(true);
        // log::info!("add_widget");
    }
    pub fn remove_widget(&mut self, widget: *const WidgetDefault<'a>) {
        self.inner_remove_widget(widget, false);
    }
    pub fn remove_widget_recursive(&mut self, widget: *const WidgetDefault<'a>) {
        self.inner_remove_widget(widget, true);
    }
    pub fn inner_remove_widget(&mut self, widget: *const WidgetDefault<'a>, recursive: bool) {
        for (i, child_widget) in self._widgets.iter().enumerate() {
            if std::ptr::addr_eq(child_widget.as_ref(), widget) {
                let widget_instance = ptr_as_mut(widget);
                widget_instance.clear_parent();
                if recursive {
                    widget_instance.clear_widgets();
                }
                self._widgets.remove(i);
                self._ui_component._children.remove(i);
                self._ui_component.set_changed_child_layout(true);
                self._ui_component.set_changed_layout(true);
                // log::info!("remove_widget");
                return;
            }
        }
    }
    pub fn clear_widgets(&mut self) {
        for child_widget in self._widgets.iter() {
            let child_mut = ptr_as_mut(child_widget.as_ref());
            child_mut.clear_parent();
            child_mut.clear_widgets();
        }
        self._widgets.clear();
        self._ui_component._children.clear();
        self._ui_component.set_changed_child_layout(true);
        self._ui_component.set_changed_layout(true);
    }
}

impl<'a> Drop for WidgetDefault<'a> {
    fn drop(&mut self) {
        // Detach all direct children so externally held child Rc handles never retain dangling parent pointers.
        for child_widget in self._widgets.iter() {
            let child_mut = ptr_as_mut(child_widget.as_ref());
            if child_mut._parent.is_some_and(|parent| std::ptr::addr_eq(parent, self)) {
                child_mut.clear_parent();
            }
        }
        self._ui_component._children.clear();
    }
}
