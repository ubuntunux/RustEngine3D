use bitflags::bitflags;
use serde::{Deserialize, Serialize};
use std::cmp::min;
use std::os::raw::c_void;
use std::rc::Rc;
use std::sync::atomic::{AtomicU32, Ordering};

const DEFAULT_UI_SCALE_BITS: u32 = 0x3f800000; // 1.0f32.to_bits()
const MIN_UI_DPI_SCALE: f32 = 0.1;
const SCROLLBAR_VISUAL_WIDTH: f32 = 6.0;
const SCROLLBAR_HIT_WIDTH: f32 = 14.0;
const SCROLLBAR_MARGIN_RIGHT: f32 = 2.0;
const SCROLLBAR_MIN_THUMB_HEIGHT: f32 = 20.0;
const SCROLLBAR_ROUND: f32 = 3.0;
const SCROLL_WHEEL_SPEED: f32 = 40.0;
const SCROLL_GAMEPAD_SPEED: f32 = 420.0;
const SCROLLBAR_TRACK_COLOR: u32 = get_color32(20, 20, 25, 120);
const SCROLLBAR_THUMB_COLOR: u32 = get_color32(140, 145, 160, 200);
const SCROLLBAR_THUMB_ACTIVE_COLOR: u32 = get_color32(205, 212, 230, 240);

struct ScrollbarYMetrics {
    _track_area: Vector4<f32>,
    _thumb_area: Vector4<f32>,
    _hit_area: Vector4<f32>,
    _track_h: f32,
    _thumb_h: f32,
    _max_scroll: f32,
    _component_dpi_scale: f32,
}

static GLOBAL_DPI_SCALE: AtomicU32 = AtomicU32::new(DEFAULT_UI_SCALE_BITS);
static GLOBAL_FONT_SCALE: AtomicU32 = AtomicU32::new(DEFAULT_UI_SCALE_BITS);
static GLOBAL_UI_SCALE: AtomicU32 = AtomicU32::new(DEFAULT_UI_SCALE_BITS);

pub fn get_global_dpi_scale() -> f32 {
    f32::from_bits(GLOBAL_DPI_SCALE.load(Ordering::Relaxed))
}

pub fn set_global_dpi_scale(scale: f32) {
    let scale = if 0.0 < scale { scale } else { 1.0 };
    GLOBAL_DPI_SCALE.store(scale.to_bits(), Ordering::Relaxed);
}

pub fn get_global_font_scale() -> f32 {
    f32::from_bits(GLOBAL_FONT_SCALE.load(Ordering::Relaxed))
}

pub fn set_global_font_scale(scale: f32) {
    let scale = if 0.0 < scale { scale } else { 1.0 };
    GLOBAL_FONT_SCALE.store(scale.to_bits(), Ordering::Relaxed);
}

pub fn get_global_ui_scale() -> f32 {
    f32::from_bits(GLOBAL_UI_SCALE.load(Ordering::Relaxed))
}

pub fn set_global_ui_scale(scale: f32) {
    let scale = if 0.0 < scale { scale } else { 1.0 };
    GLOBAL_UI_SCALE.store(scale.to_bits(), Ordering::Relaxed);
}

pub fn set_global_font_data_name(font_data_name: &str) {
    if is_engine_core_valid() {
        let renderer_context = get_renderer_context();
        renderer_context.device_wait_idle();
        let ui_manager = get_ui_manager_mut();
        ui_manager.set_font_data(font_data_name);
        let font_manager = get_font_manager_mut();
        let engine_resources = get_engine_resources();
        if engine_resources.has_font_data(font_data_name) {
            let font_data = engine_resources.get_font_data(font_data_name);
            font_manager.set_font_data(font_data);
        }
    }
}

use crate::constants;
use crate::core::engine_core::{EngineCore, TimeData};
use crate::core::engine_service_locator::{
    get_debug_line_manager_mut, get_engine_resources, get_engine_resources_mut, get_font_manager_mut,
    get_renderer_context, get_ui_manager_mut, is_engine_core_valid,
};
use crate::core::input::{ButtonState, JoystickInputData, KeyboardInputData, MouseInputData, MouseMoveData};
use crate::renderer::push_constants::{PushConstant, PushConstantName, PushConstantParameter};
use crate::renderer::renderer_context::RendererContext;
use crate::scene::bounding_box::BoundingBox;
use crate::scene::camera::CameraObjectData;
use crate::scene::dynamic_font_atlas::DynamicFontAtlas;
use crate::scene::font::FontData;
use crate::scene::material_instance::{MaterialInstanceData, PipelineBindingData};
use crate::scene::transform_object::TransformObjectData;
use crate::utilities::system::{self, RcRefCell, ptr_as_mut, ptr_as_ref};
use crate::vulkan_context::buffer;
use crate::vulkan_context::geometry_buffer::{self, GeometryData, VertexDataBase};
use crate::vulkan_context::render_pass::PipelineData;
use crate::vulkan_context::vulkan_context::get_color32;
use ash::ext;
use ash::{Device, vk};
use nalgebra::{Matrix4, Vector2, Vector3, Vector4};

pub type CallbackTouchEvent<'a> =
    fn(ui_component: &UIComponentInstance<'a>, touched_pos: &Vector2<f32>, touched_pos_delta: &Vector2<f32>) -> bool;

pub use crate::scene::font::UI_RENDER_FONT_PADDING_RATIO;

pub const UI_RENDER_FLAG_NONE: u32 = 0;
pub const UI_RENDER_FLAG_RENDER_TEXT: u32 = 1 << 0;
pub const UI_RENDER_FLAG_RENDER_TEXTURE: u32 = 1 << 1;
pub const UI_RENDER_FLAG_TOUCHED_OVER: u32 = 1 << 2;
pub const UI_RENDER_FLAG_TOUCHED: u32 = 1 << 3;
pub const UI_RENDER_FLAG_ENABLE_RENDERABLE_AREA: u32 = 1 << 4;
pub const UI_RENDER_FLAG_CLAMP_TEXTURE: u32 = 1 << 5;
pub const UI_RENDER_FLAG_ENABLE_NINE_SLICE: u32 = 1 << 6;

pub const UI_INDEX_LEFT: usize = 0; // x
pub const UI_INDEX_TOP: usize = 1; // y
pub const UI_INDEX_RIGHT: usize = 2; // z
pub const UI_INDEX_BOTTOM: usize = 3; // w

pub const DEFAULT_HORIZONTAL_ALIGN: HorizontalAlign = HorizontalAlign::LEFT;
pub const DEFAULT_VERTICAL_ALIGN: VerticalAlign = VerticalAlign::TOP;

// |--ui-size----------------------------------------------------------------------------|
// |--margin--|--border--|--padding--|--contents-size--|--padding--|--border--|--margin--|
//            |--render-size--------------------------------------------------|
pub const PIVOT_TOP_LEFT: Vector2<f32> = Vector2::new(0.0, 0.0);
pub const PIVOT_TOP_CENTER: Vector2<f32> = Vector2::new(0.5, 0.0);
pub const PIVOT_TOP_RIGHT: Vector2<f32> = Vector2::new(1.0, 0.0);
pub const PIVOT_CENTER_LEFT: Vector2<f32> = Vector2::new(0.0, 0.5);
pub const PIVOT_CENTER: Vector2<f32> = Vector2::new(0.5, 0.5);
pub const PIVOT_CENTER_RIGHT: Vector2<f32> = Vector2::new(1.0, 0.5);
pub const PIVOT_BOTTOM_LEFT: Vector2<f32> = Vector2::new(0.0, 1.0);
pub const PIVOT_BOTTOM_CENTER: Vector2<f32> = Vector2::new(0.5, 1.0);
pub const PIVOT_BOTTOM_RIGHT: Vector2<f32> = Vector2::new(1.0, 1.0);

#[repr(C)]
#[allow(non_camel_case_types)]
#[derive(Debug, Clone)]
pub struct PushConstant_RenderUI {
    pub _inv_canvas_size: Vector2<f32>,
    pub _uv_size: Vector2<f32>,
    pub _uv_offset: Vector2<f32>,
    pub _instance_id_offset: u32,
    pub _color: u32,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum UIWidgetTypes {
    Default,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum HorizontalAlign {
    LEFT,
    CENTER,
    RIGHT,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum VerticalAlign {
    BOTTOM,
    CENTER,
    TOP,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Orientation {
    HORIZONTAL,
    VERTICAL,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum UILayoutType {
    FloatLayout,
    BoxLayout,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum UILayoutState {
    Unknown,
    Complete,
}

bitflags! {
    #[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
    pub struct UICornerFlags: i32 {
        const NONE = 0;
        const LEFT = 1 << 0;
        const RIGHT = 1 << 1;
        const BOTTOM = 1 << 2;
        const TOP = 1 << 3;
    }
}

#[repr(C)]
#[derive(Serialize, Deserialize, Debug, Clone, Copy, PartialEq)]
#[serde(default)]
pub struct UIVertexData {
    pub _position: Vector3<f32>,
}

#[derive(Debug, Clone, Copy)]
pub struct UIRenderGroupData<'a> {
    pub _accumulated_render_count: u32,
    pub _material_instance: *const MaterialInstanceData<'a>,
}

#[repr(C)]
#[derive(Clone, Copy, Debug, Default)]
pub struct UILayoutUpdateCounts {
    pub total_prepare_layout_state: usize,
    pub total_compute_required_sizes: usize,
    pub total_component_bounds: usize,
    pub total_arrange_layout_tree: usize,
}

#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct UIRenderData {
    pub _ui_texcoord: Vector4<f32>,
    pub _ui_render_area: Vector4<f32>,
    pub _ui_renderable_area: Vector4<f32>,
    pub _ui_padding: Vector4<f32>,
    pub _ui_renderable_area_round: f32,
    pub _ui_renderable_area_border: f32,
    pub _ui_round: f32,
    pub _ui_border: f32,
    pub _ui_color: u32,
    pub _ui_touched_over_color: u32,
    pub _ui_touched_color: u32,
    pub _ui_border_color: u32,
    pub _ui_touched_over_border_color: u32,
    pub _ui_touched_border_color: u32,
    pub _ui_render_flags: u32,
    pub _ui_opacity: f32,
    pub _ui_rotation: f32,
    pub _ui_dpi_scale: f32,
    pub _reserved1: u32,
    pub _reserved2: u32,
}

pub struct UIComponentData<'a> {
    pub _layout_type: UILayoutType,
    pub _layout_orientation: Orientation,
    pub _pos: Vector2<f32>,
    pub _size: Vector2<f32>,
    pub _rotation: f32,
    pub _halign: HorizontalAlign,
    pub _valign: VerticalAlign,
    pub _pos_hint_x: Option<f32>,
    pub _pos_hint_y: Option<f32>,
    pub _pivot: Vector2<f32>,
    pub _size_hint_x: Option<f32>,
    pub _size_hint_y: Option<f32>,
    pub _padding: Vector4<f32>,
    pub _margin: Vector4<f32>,
    pub _texcoord: Vector4<f32>,
    pub _draggable: bool,
    pub _touchable: bool,
    pub _has_cursor: bool,
    pub _scroll_x: bool,
    pub _scroll_y: bool,
    pub _scroll_pos: Vector2<f32>,
    pub _expandable_x: bool,
    pub _expandable_y: bool,
    pub _resizable_x: bool,
    pub _resizable_y: bool,
    pub _wrap: bool,
    pub _color: u32,
    pub _touched_color: u32,
    pub _touched_over_color: u32,
    pub _round: f32,
    pub _border: f32,
    pub _border_color: u32,
    pub _touched_over_border_color: u32,
    pub _touched_border_color: u32,
    pub _font_size: f32,
    pub _font_color: u32,
    pub _material_instance: Option<RcRefCell<MaterialInstanceData<'a>>>,
}

pub struct UIComponentInstance<'a> {
    pub _ui_component_data: UIComponentData<'a>,
    pub _owner_widget: Option<*const WidgetDefault<'a>>,
    pub _parent: *const UIComponentInstance<'a>,
    pub _children: Vec<*const UIComponentInstance<'a>>,
    pub _changed_layout: bool,
    pub _changed_child_layout: bool,
    pub _changed_deep_child_layout: bool,
    pub _changed_render_data: bool,
    pub _changed_text: bool,
    pub _material_instance_ready: bool,
    pub _render_ui_index: u32,
    pub _transform: TransformObjectData,
    pub _world_to_local_matrix: Matrix4<f32>,
    pub _local_to_world_matrix: Matrix4<f32>,
    pub _spaces: Vector4<f32>, // margin + padding
    pub _contents_area: Vector4<f32>,
    pub _contents_area_size: Vector2<f32>, // ui_size - spaces
    pub _base_contents_area_size: Vector2<f32>,
    pub _base_ui_size: Vector2<f32>,
    pub _text_contents_size: Vector2<f32>, // just text contents size
    pub _required_contents_area: Vector4<f32>,
    pub _required_contents_size: Vector2<f32>, // required size of text_contents_size and sum of uisize of children
    pub _required_contents_size_hint: Vector2<f32>,
    pub _text_counts: Vec<usize>,       // text column count, text row count
    pub _text_line_widths: Vec<f32>,    // exact pixel width per wrapped line (dynamic raster fonts)
    pub _render_area: Vector4<f32>,     // border + _ui_component_data._size
    pub _renderable_area: Vector4<f32>, // inherit _render_area
    pub _parent_renderable_area: Vector4<f32>,
    pub _renderable_area_round: f32,  // parent round size
    pub _renderable_area_border: f32, // parent border size
    pub _ui_area: Vector4<f32>,
    pub _ui_size: Vector2<f32>, // margie + border + padding + _ui_component_data._size
    pub _ui_layout_state: UILayoutState,
    pub _opacity: f32,
    pub _renderable: bool,
    pub _visible: bool,
    pub _enable: bool,
    pub _enable_dpi_scale: bool,
    pub _enable_renderable_area: bool,
    pub _enable_nine_slice: bool,
    pub _ignore_parent_renderable_area: bool,
    pub _texture_wrap_mode: vk::SamplerAddressMode,
    pub _selected: bool,
    pub _touched: bool,
    pub _touched_middle: bool,
    pub _touched_over: bool,
    pub _touch_start_pos: Vector2<f32>,
    pub _touch_corner_flags: UICornerFlags,
    pub _layout_scroll_pos: Vector2<f32>,
    pub _enable_gamepad_hover_scroll: bool,
    pub _scrollbar_dragging_y: bool,
    pub _scrollbar_hovered_y: bool,
    pub _scrollbar_drag_offset_y: f32,
    pub _text: String,
    pub _original_text: String,
    pub _render_text_count: u32,
    pub _callback_touch_down: Option<Box<CallbackTouchEvent<'a>>>,
    pub _callback_touch_move: Option<Box<CallbackTouchEvent<'a>>>,
    pub _callback_touch_up: Option<Box<CallbackTouchEvent<'a>>>,
    pub _callback_touch_over: Option<Box<CallbackTouchEvent<'a>>>,
    pub _callback_touch_out: Option<Box<CallbackTouchEvent<'a>>>,
    pub _user_data: *const c_void,
}

pub struct WidgetDefault<'a> {
    pub _ui_widget_name: String,
    pub _ui_widget_type: UIWidgetTypes,
    pub _ui_component: UIComponentInstance<'a>,
    pub _parent: Option<*const WidgetDefault<'a>>,
    pub _widgets: Vec<Rc<WidgetDefault<'a>>>,
}

pub struct UIManager<'a> {
    pub _root: Rc<WidgetDefault<'a>>,
    pub _window_size: Vector2<i32>,
    pub _reference_window_size: Vector2<f32>,
    pub _dpi_scale: f32,
    pub _ui_scale: f32,
    pub _font_scale: f32,
    pub _quad_mesh: GeometryData,
    pub _font_data: RcRefCell<FontData>,
    pub _ui_render_data_list: Vec<UIRenderData>,
    pub _render_ui_count: u32,
    pub _render_ui_group: Vec<UIRenderGroupData<'a>>,
    pub _default_render_ui_material: Option<RcRefCell<MaterialInstanceData<'a>>>,
    pub _ui_world_axis: Option<UIWorldAxis<'a>>,
}

pub struct UIWorldAxis<'a> {
    pub _visible: bool,
    pub _widget_axis_x: Rc<WidgetDefault<'a>>,
    pub _widget_axis_y: Rc<WidgetDefault<'a>>,
    pub _widget_axis_z: Rc<WidgetDefault<'a>>,
}

// Implementations
impl Default for PushConstant_RenderUI {
    fn default() -> PushConstant_RenderUI {
        PushConstant_RenderUI {
            _inv_canvas_size: Vector2::new(1.0, 1.0),
            _uv_size: Vector2::new(1.0, 1.0),
            _uv_offset: Vector2::new(0.0, 0.0),
            _instance_id_offset: 0,
            _color: get_color32(255, 255, 255, 255),
        }
    }
}

impl PushConstantName for PushConstant_RenderUI {
    fn get_push_constant_name(&self) -> &str {
        "PushConstant_RenderUI"
    }
}

impl PushConstant for PushConstant_RenderUI {
    fn get_push_constant_parameter(&self, key: &str) -> PushConstantParameter {
        if "_uv_size" == key {
            return PushConstantParameter::Float2(self._uv_size);
        } else if "_uv_offset" == key {
            return PushConstantParameter::Float2(self._uv_offset);
        }
        PushConstantParameter::None
    }

    fn set_push_constant_parameter(&mut self, key: &str, value: &PushConstantParameter) -> bool {
        if "_uv_size" == key {
            if let PushConstantParameter::Float2(value) = value {
                self._uv_size = *value;
            }
        } else if "_uv_offset" == key {
            if let PushConstantParameter::Float2(value) = value {
                self._uv_offset = *value;
            }
        } else if "_color" == key {
            if let PushConstantParameter::Float4(value) = value {
                let r = min((value[0] * 255.0) as u32, 255);
                let g = min((value[1] * 255.0) as u32, 255);
                let b = min((value[2] * 255.0) as u32, 255);
                let a = min((value[3] * 255.0) as u32, 255);
                self._color = get_color32(r, g, b, a);
            }
        } else {
            // not found parameter
            return false;
        }
        true
    }
}

impl Default for UICornerFlags {
    fn default() -> UICornerFlags {
        UICornerFlags::NONE
    }
}

impl Default for UIVertexData {
    fn default() -> UIVertexData {
        UIVertexData {
            _position: Vector3::zeros(),
        }
    }
}

impl Default for UIRenderData {
    fn default() -> UIRenderData {
        UIRenderData {
            _ui_texcoord: Vector4::new(0.0, 0.0, 1.0, 1.0),
            _ui_render_area: Vector4::zeros(),
            _ui_renderable_area: Vector4::zeros(),
            _ui_padding: Vector4::zeros(),
            _ui_renderable_area_round: 0.0,
            _ui_renderable_area_border: 0.0,
            _ui_round: 0.0,
            _ui_border: 0.0,
            _ui_color: 0xFFFFFFFF,
            _ui_touched_over_color: 0xFFFFFFFF,
            _ui_touched_color: 0xFFFFFFFF,
            _ui_border_color: 0x00000000,
            _ui_touched_over_border_color: 0x00000000,
            _ui_touched_border_color: 0x00000000,
            _ui_render_flags: UI_RENDER_FLAG_NONE,
            _ui_opacity: 1.0,
            _ui_rotation: 0.0,
            _ui_dpi_scale: 1.0,
            _reserved1: 0,
            _reserved2: 0,
        }
    }
}

impl<'a> Default for UIComponentData<'a> {
    fn default() -> Self {
        Self {
            _layout_type: UILayoutType::FloatLayout,
            _layout_orientation: Orientation::HORIZONTAL,
            _pos: Vector2::new(0.0, 0.0),
            _size: Vector2::new(100.0, 100.0),
            _rotation: 0.0,
            _halign: DEFAULT_HORIZONTAL_ALIGN,
            _valign: DEFAULT_VERTICAL_ALIGN,
            _pos_hint_x: None,
            _pos_hint_y: None,
            _pivot: Vector2::new(0.0, 0.0),
            _size_hint_x: None,
            _size_hint_y: None,
            _padding: Vector4::zeros(),
            _margin: Vector4::zeros(),
            _round: 0.0,
            _border: 0.0,
            _border_color: get_color32(0, 0, 0, 255),
            _touched_over_border_color: get_color32(255, 255, 255, 255),
            _touched_border_color: get_color32(128, 128, 128, 255),
            _texcoord: Vector4::new(0.0, 0.0, 1.0, 1.0),
            _draggable: false,
            _touchable: false,
            _has_cursor: false,
            _scroll_x: false,
            _scroll_y: false,
            _scroll_pos: Vector2::new(0.0, 0.0),
            _expandable_x: false,
            _expandable_y: false,
            _resizable_x: false,
            _resizable_y: false,
            _wrap: false,
            _color: get_color32(255, 255, 255, 255),
            _touched_color: get_color32(200, 200, 255, 255),
            _touched_over_color: get_color32(150, 150, 200, 255),
            _font_size: 20.0,
            _font_color: get_color32(0, 0, 0, 255),
            _material_instance: None,
        }
    }
}

impl<'a> Default for UIComponentInstance<'a> {
    fn default() -> UIComponentInstance<'a> {
        UIComponentInstance {
            _ui_component_data: UIComponentData::default(),
            _owner_widget: None,
            _parent: std::ptr::null(),
            _children: Vec::new(),
            _changed_layout: true,
            _changed_child_layout: false,
            _changed_deep_child_layout: false,
            _changed_render_data: true,
            _changed_text: false,
            _material_instance_ready: false,
            _render_ui_index: u32::MAX,
            _transform: TransformObjectData::create_transform_object_data(),
            _world_to_local_matrix: Matrix4::identity(),
            _local_to_world_matrix: Matrix4::identity(),
            _spaces: Vector4::zeros(),
            _contents_area: Vector4::zeros(),
            _contents_area_size: Vector2::zeros(),
            _base_contents_area_size: Vector2::zeros(),
            _base_ui_size: Vector2::zeros(),
            _text_contents_size: Vector2::zeros(),
            _required_contents_area: Vector4::zeros(),
            _required_contents_size: Vector2::zeros(),
            _required_contents_size_hint: Vector2::zeros(),
            _render_area: Vector4::zeros(),
            _renderable_area: Vector4::zeros(),
            _parent_renderable_area: Vector4::zeros(),
            _renderable_area_round: 0.0,
            _renderable_area_border: 0.0,
            _ui_area: Vector4::zeros(),
            _ui_size: Vector2::zeros(),
            _ui_layout_state: UILayoutState::Unknown,
            _opacity: 1.0,
            _renderable: true,
            _visible: true,
            _enable: true,
            _enable_dpi_scale: true,
            _enable_renderable_area: false,
            _enable_nine_slice: false,
            _ignore_parent_renderable_area: false,
            _texture_wrap_mode: vk::SamplerAddressMode::REPEAT,
            _selected: false,
            _touched: false,
            _touched_middle: false,
            _touched_over: false,
            _touch_start_pos: Vector2::zeros(),
            _touch_corner_flags: UICornerFlags::NONE,
            _layout_scroll_pos: Vector2::zeros(),
            _enable_gamepad_hover_scroll: true,
            _scrollbar_dragging_y: false,
            _scrollbar_hovered_y: false,
            _scrollbar_drag_offset_y: 0.0,
            _text: String::new(),
            _original_text: String::new(),
            _text_counts: Vec::new(),
            _text_line_widths: Vec::new(),
            _render_text_count: 0,
            _callback_touch_down: None,
            _callback_touch_move: None,
            _callback_touch_up: None,
            _callback_touch_over: None,
            _callback_touch_out: None,
            _user_data: std::ptr::null(),
        }
    }
}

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
    fn compute_scrollbar_y_metrics(&self, dpi_scale: f32) -> Option<ScrollbarYMetrics> {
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

    pub fn is_fullwidth(ch: char) -> bool {
        FontData::is_fullwidth(ch)
    }

    fn measure_raster_str_width(font_data: &FontData, text: &str, px_size: u16, space_advance: f32) -> f32 {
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

            // collect ui render data
            if need_to_collect_render_data {
                let render_ui_instance_data = &mut render_ui_instance_data_list[render_ui_index as usize];
                render_ui_instance_data._ui_render_area.clone_from(&self._render_area);
                render_ui_instance_data._ui_renderable_area.clone_from(&self._renderable_area);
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

                let widget_restrict_renderable_area = if self._ignore_parent_renderable_area {
                    false
                } else {
                    restrict_renderable_area
                };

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

            let widget_restrict_renderable_area = if self._ignore_parent_renderable_area {
                false
            } else {
                restrict_renderable_area
            };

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

    fn recursive_update_layout_size(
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

    fn update_layout_area(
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

    fn recursive_update_layout(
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
                let inherit_renderable_area = if self._enable_renderable_area {
                    Vector4::new(
                        self._contents_area.x.max(self._renderable_area.x),
                        self._contents_area.y.max(self._renderable_area.y),
                        self._contents_area.z.min(self._renderable_area.z),
                        self._contents_area.w.min(self._renderable_area.w),
                    )
                } else {
                    self._parent_renderable_area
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
                            self.get_border() * if self._enable_dpi_scale { dpi_scale } else { 1.0 },
                            self.get_round() * if self._enable_dpi_scale { dpi_scale } else { 1.0 },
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

    fn recursive_update_ui_component(&mut self, counts: &mut UILayoutUpdateCounts) {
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

    fn recursive_touch_event(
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

#[allow(dead_code)]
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

impl UIVertexData {
    const POSITION: vk::Format = vk::Format::R32G32B32_SFLOAT;
}

impl VertexDataBase for UIVertexData {
    fn create_vertex_input_attribute_descriptions() -> Vec<vk::VertexInputAttributeDescription> {
        let mut vertex_input_attribute_descriptions = Vec::<vk::VertexInputAttributeDescription>::new();
        let binding = 0u32;
        geometry_buffer::add_vertex_input_attribute_description(
            &mut vertex_input_attribute_descriptions,
            binding,
            UIVertexData::POSITION,
        );
        vertex_input_attribute_descriptions
    }

    fn get_vertex_input_binding_descriptions() -> Vec<vk::VertexInputBindingDescription> {
        vec![vk::VertexInputBindingDescription {
            binding: 0,
            stride: size_of::<UIVertexData>() as u32,
            input_rate: vk::VertexInputRate::VERTEX,
        }]
    }
}

impl<'a> UIRenderGroupData<'a> {
    pub fn add_ui_render_group_data(
        render_ui_group: &mut Vec<UIRenderGroupData<'a>>,
        render_ui_count: u32,
        prev_render_group_data: &mut UIRenderGroupData<'a>,
        current_material_instance: *const MaterialInstanceData<'a>,
    ) {
        prev_render_group_data._accumulated_render_count = render_ui_count;
        render_ui_group.push(*prev_render_group_data);
        prev_render_group_data._material_instance = current_material_instance;
    }
}

impl<'a> UIManager<'a> {
    pub fn create_ui_manager() -> Box<UIManager<'a>> {
        log::info!("create_ui_manager");
        let mut ui_manager = UIManager {
            _root: UIManager::create_widget("root", UIWidgetTypes::Default),
            _window_size: Vector2::zeros(),
            _reference_window_size: Vector2::new(1920.0, 1080.0),
            _dpi_scale: 1.0,
            _ui_scale: get_global_ui_scale(),
            _font_scale: get_global_font_scale(),
            _quad_mesh: GeometryData::default(),
            _font_data: system::newRcRefCell(FontData::default()),
            _ui_render_data_list: Vec::new(),
            _render_ui_count: 0,
            _render_ui_group: Vec::new(),
            _default_render_ui_material: None,
            _ui_world_axis: None,
        };
        ui_manager._ui_render_data_list.resize(constants::MAX_UI_INSTANCE_COUNT, UIRenderData::default());
        let ui_component = ptr_as_mut(ui_manager._root.as_ref()).get_ui_component_mut();
        ui_component.set_layout_type(UILayoutType::FloatLayout);
        ui_component.set_size_hint_x(Some(1.0));
        ui_component.set_size_hint_y(Some(1.0));
        ui_component.set_renderable(false);
        Box::new(ui_manager)
    }

    pub fn initialize_ui_manager(&mut self) {
        let engine_resources = get_engine_resources();
        let renderer_context = get_renderer_context();
        self._font_data = engine_resources.get_default_font_data().clone();
        self._quad_mesh = self.create_ui_vertex_data(
            renderer_context.get_device(),
            renderer_context.get_debug_utils(),
            renderer_context.get_command_pool(),
            renderer_context.get_graphics_queue(),
            renderer_context.get_device_memory_properties(),
        );
        self.create_ui_graphics_data();

        // create widgets
        let root_widget_mut = ptr_as_mut(self.get_root_ptr());
        self._ui_world_axis = Some(UIWorldAxis::create_ui_world_axis(root_widget_mut));
    }

    pub fn get_root_ptr(&self) -> *const WidgetDefault<'a> {
        self._root.as_ref()
    }

    pub fn get_dpi_scale(&self) -> f32 {
        self._dpi_scale
    }

    pub fn get_dpi_scale_static() -> f32 {
        get_global_dpi_scale()
    }

    pub fn get_ui_scale(&self) -> f32 {
        self._ui_scale
    }

    pub fn get_ui_scale_static() -> f32 {
        get_global_ui_scale()
    }

    pub fn update_window_size(&mut self, window_size: &Vector2<i32>) {
        if window_size.x <= 0 || window_size.y <= 0 {
            return;
        }
        if *window_size != self._window_size {
            log::info!("changed window size: {:?} -> {:?}", self._window_size, window_size);
            self._window_size = *window_size;
            if 0.0 < self._reference_window_size.x && 0.0 < self._reference_window_size.y {
                let scale_x = self._window_size.x as f32 / self._reference_window_size.x;
                let scale_y = self._window_size.y as f32 / self._reference_window_size.y;
                self._dpi_scale = (scale_x.min(scale_y) * self._ui_scale).max(MIN_UI_DPI_SCALE);
                set_global_dpi_scale(self._dpi_scale);
            }
            let root_ui_component = ptr_as_mut(self._root.as_ref()).get_ui_component_mut();
            root_ui_component.recursive_mark_text_changed();
            root_ui_component.set_changed_layout(true);
        }
    }

    pub fn set_reference_window_size(&mut self, width: f32, height: f32) {
        self._reference_window_size.x = width;
        self._reference_window_size.y = height;
        if 0.0 < self._window_size.x as f32 && 0.0 < self._window_size.y as f32 && 0.0 < width && 0.0 < height {
            let scale_x = self._window_size.x as f32 / width;
            let scale_y = self._window_size.y as f32 / height;
            self._dpi_scale = (scale_x.min(scale_y) * self._ui_scale).max(MIN_UI_DPI_SCALE);
            set_global_dpi_scale(self._dpi_scale);
            let root_ui_component = ptr_as_mut(self._root.as_ref()).get_ui_component_mut();
            root_ui_component.recursive_mark_text_changed();
            root_ui_component.set_changed_layout(true);
        }
    }

    pub fn set_visible_world_axis(&mut self, visible: bool) {
        self._ui_world_axis.as_mut().unwrap().set_visible(visible);
    }

    pub fn create_ui_graphics_data(&mut self) {
        let engine_resources = get_engine_resources();
        self._default_render_ui_material = Some(engine_resources.get_material_instance_data("ui/render_ui").clone());
        let current_font_name = self._font_data.borrow()._font_data_name.clone();
        if !current_font_name.is_empty() && engine_resources.has_font_data(&current_font_name) {
            self.set_font_data(&current_font_name);
        }
    }

    pub fn destroy_ui_graphics_data(&mut self) {
        self._default_render_ui_material = None;
    }

    pub fn set_font_data(&mut self, font_data_name: &str) {
        let engine_resources = get_engine_resources_mut();
        if !engine_resources.has_font_data(font_data_name) {
            log::warn!("Font data not found: {}", font_data_name);
            return;
        }

        let renderer_context = get_renderer_context();
        renderer_context.device_wait_idle();

        let font_data = engine_resources.get_font_data(font_data_name).clone();
        self._font_data = font_data;

        let font_texture_name = format!("fonts/{}", font_data_name);
        engine_resources.pin_texture_data(&font_texture_name);

        if engine_resources.has_texture_data(&font_texture_name) {
            let texture_data = engine_resources.get_texture_data(&font_texture_name).borrow();
            let device = renderer_context.get_device();
            for material_instance in engine_resources._material_instance_data_map.values() {
                let mut mat_mut = material_instance.borrow_mut();
                if mat_mut
                    ._material_parameters
                    .contains_key(crate::resource::resource::TEXTURE_FONT_MATERIAL_PARAMETER_NAME)
                {
                    mat_mut.set_material_parameter(
                        crate::resource::resource::TEXTURE_FONT_MATERIAL_PARAMETER_NAME,
                        serde_json::Value::String(font_texture_name.clone()),
                    );
                    mat_mut.update_texture_descriptor_sets(device, &font_texture_name, &texture_data);
                }
            }

            if let Some(material_instance) = self._default_render_ui_material.as_ref() {
                let mut mat_mut = material_instance.borrow_mut();
                mat_mut.set_material_parameter(
                    crate::resource::resource::TEXTURE_FONT_MATERIAL_PARAMETER_NAME,
                    serde_json::Value::String(font_texture_name.clone()),
                );
                mat_mut.update_texture_descriptor_sets(device, &font_texture_name, &texture_data);
            }
        }

        if let Some(atlas) = &self._font_data.borrow()._dynamic_atlas {
            atlas.borrow_mut().mark_all_dirty();
        }
        self._font_data.borrow().sync_dynamic_font_atlas(renderer_context);

        let root_ui_component = ptr_as_mut(self._root.as_ref()).get_ui_component_mut();
        root_ui_component.recursive_mark_text_changed();
        root_ui_component.set_changed_layout(true);
        root_ui_component.set_changed_deep_child_layout(true);
    }

    #[allow(dropping_references)]
    pub fn destroy_ui_manager(&mut self, device: &Device) {
        log::info!("destroy_ui_manager");
        ptr_as_mut(self._root.as_ref()).clear_widgets();
        geometry_buffer::destroy_geometry_data(device, &self._quad_mesh);
    }

    pub fn create_ui_vertex_data(
        &mut self,
        device: &Device,
        debug_utils_device: &ext::debug_utils::Device,
        command_pool: vk::CommandPool,
        command_queue: vk::Queue,
        device_memory_properties: &vk::PhysicalDeviceMemoryProperties,
    ) -> GeometryData {
        log::debug!("create_ui_vertex_data");

        let positions: Vec<Vector3<f32>> = vec![
            Vector3::new(0.0, 0.0, 0.0),
            Vector3::new(1.0, 0.0, 0.0),
            Vector3::new(1.0, 1.0, 0.0),
            Vector3::new(0.0, 1.0, 0.0),
        ];

        let vertex_data_list = positions
            .iter()
            .map(|position| UIVertexData {
                _position: (*position).clone() as Vector3<f32>,
            })
            .collect();

        let indices: Vec<u32> = vec![0, 3, 2, 2, 1, 0];

        let quad_mesh_vertex_buffer = buffer::create_buffer_data_with_uploads(
            device,
            command_pool,
            command_queue,
            device_memory_properties,
            debug_utils_device,
            "ui_vertex_buffer",
            vk::BufferUsageFlags::VERTEX_BUFFER,
            &vertex_data_list,
        );

        let quad_mesh_index_buffer = buffer::create_buffer_data_with_uploads(
            device,
            command_pool,
            command_queue,
            device_memory_properties,
            debug_utils_device,
            "ui_index_buffer",
            vk::BufferUsageFlags::INDEX_BUFFER,
            &indices,
        );

        GeometryData {
            _geometry_name: String::from("quad_mesh"),
            _vertex_buffer_data: quad_mesh_vertex_buffer,
            _index_buffer_data: quad_mesh_index_buffer,
            _vertex_index_count: indices.len() as u32,
            _geometry_bounding_box: BoundingBox::calc_bounding_box(&positions),
        }
    }

    pub fn create_widget(widget_name: &str, widget_type: UIWidgetTypes) -> Rc<WidgetDefault<'a>> {
        match widget_type {
            UIWidgetTypes::Default => WidgetDefault::create_widget(widget_name),
        }
    }

    pub fn render_ui(
        &mut self,
        command_buffer: vk::CommandBuffer,
        swapchain_index: u32,
        renderer_context: &RendererContext,
    ) {
        self._font_data.borrow().sync_dynamic_font_atlas(renderer_context);
        let engine_resources = get_engine_resources();
        if 0 < self._render_ui_count {
            let framebuffer_data = engine_resources.get_framebuffer_data("render_ui").borrow();
            let mut push_constant_data = PushConstant_RenderUI {
                _inv_canvas_size: Vector2::new(
                    1.0 / framebuffer_data._framebuffer_info._framebuffer_width as f32,
                    1.0 / framebuffer_data._framebuffer_info._framebuffer_height as f32,
                ),
                _uv_size: Vector2::new(1.0, 1.0),
                _uv_offset: Vector2::new(0.0, 0.0),
                _instance_id_offset: 0,
                _color: get_color32(255, 255, 255, 255),
            };

            // upload storage buffer
            let upload_data = &self._ui_render_data_list[0..self._render_ui_count as usize];
            let shader_buffer_data = renderer_context.get_shader_buffer_data_from_str("UIRenderDataBuffer");
            renderer_context.upload_shader_buffer_data_list(
                command_buffer,
                swapchain_index,
                shader_buffer_data,
                upload_data,
            );

            // render ui
            let mut prev_material_instance_data: *const MaterialInstanceData = std::ptr::null();
            let mut prev_pipeline_data: *const PipelineData = std::ptr::null();
            let mut prev_pipeline_binding_data: *const PipelineBindingData = std::ptr::null();
            for render_group_data in self._render_ui_group.iter() {
                unsafe {
                    let render_count =
                        render_group_data._accumulated_render_count - push_constant_data._instance_id_offset;
                    let material_instance_data = if render_group_data._material_instance.is_null() {
                        self._default_render_ui_material.as_ref().unwrap().as_ptr()
                    } else {
                        render_group_data._material_instance
                    };

                    if prev_material_instance_data != material_instance_data {
                        let pipeline_binding_data: &PipelineBindingData =
                            (*material_instance_data).get_default_pipeline_binding_data();
                        let render_pass_data = pipeline_binding_data.get_render_pass_data().borrow();
                        let pipeline_data = pipeline_binding_data.get_pipeline_data();
                        let pipeline_data_ptr: *const PipelineData = pipeline_data.as_ptr();
                        let pipeline_data: &PipelineData = &pipeline_data.borrow();

                        if prev_pipeline_data != pipeline_data_ptr {
                            if false == prev_pipeline_data.is_null() {
                                renderer_context.end_render_pass(command_buffer);
                            }
                            renderer_context.begin_render_pass_pipeline(
                                command_buffer,
                                swapchain_index,
                                &render_pass_data,
                                pipeline_data,
                                None,
                            );
                            prev_pipeline_data = pipeline_data_ptr;
                        }

                        if prev_pipeline_binding_data != pipeline_binding_data {
                            prev_pipeline_binding_data = pipeline_binding_data;
                            let render_ui_descriptor_sets = Some(&pipeline_binding_data._descriptor_sets);
                            renderer_context.bind_descriptor_sets(
                                command_buffer,
                                swapchain_index,
                                &(*pipeline_binding_data),
                                render_ui_descriptor_sets,
                            );
                        }

                        let push_constant =
                            &pipeline_binding_data._push_constant_data_list.first().unwrap()._push_constant;
                        if let PushConstantParameter::Float2(uv_size) =
                            push_constant.get_push_constant_parameter("_uv_size")
                        {
                            push_constant_data._uv_size = uv_size;
                        }
                        if let PushConstantParameter::Float2(uv_offset) =
                            push_constant.get_push_constant_parameter("_uv_offset")
                        {
                            push_constant_data._uv_offset = uv_offset;
                        }
                        prev_material_instance_data = material_instance_data;
                    }

                    renderer_context.upload_push_constant_data(
                        command_buffer,
                        &(*prev_pipeline_data),
                        &push_constant_data,
                    );
                    renderer_context.draw_elements_instanced(command_buffer, &self._quad_mesh, &[], render_count);
                    push_constant_data._instance_id_offset = render_group_data._accumulated_render_count;
                }
            }
            renderer_context.end_render_pass(command_buffer);
        }
    }

    pub fn update_ui_manager(
        &mut self,
        delta_time: f64,
        engine_core: &EngineCore<'a>,
        window_size: &Vector2<i32>,
        _time_data: &TimeData,
        _keyboard_input_data: &KeyboardInputData,
        mouse_move_data: &MouseMoveData,
        mouse_input_data: &MouseInputData,
    ) {
        // update world axis
        let main_camera = engine_core._scene_manager.get_main_camera();
        self._ui_world_axis.as_mut().unwrap().update_world_axis(main_camera);

        // update ui components
        self.update_window_size(window_size);
        let root_ui_component = ptr_as_mut(self._root.as_ref()).get_ui_component_mut();
        let current_font_scale = get_global_font_scale();
        let current_ui_scale = get_global_ui_scale();
        let font_scale_changed = (current_font_scale - self._font_scale).abs() > f32::EPSILON;
        let ui_scale_changed = (current_ui_scale - self._ui_scale).abs() > f32::EPSILON;

        if font_scale_changed || ui_scale_changed {
            if font_scale_changed {
                self._font_scale = current_font_scale;
            }
            if ui_scale_changed {
                self._ui_scale = current_ui_scale;
                if 0.0 < self._reference_window_size.x
                    && 0.0 < self._reference_window_size.y
                    && 0 < self._window_size.x
                    && 0 < self._window_size.y
                {
                    let scale_x = self._window_size.x as f32 / self._reference_window_size.x;
                    let scale_y = self._window_size.y as f32 / self._reference_window_size.y;
                    self._dpi_scale = (scale_x.min(scale_y) * self._ui_scale).max(MIN_UI_DPI_SCALE);
                    set_global_dpi_scale(self._dpi_scale);
                }
            }
            root_ui_component.recursive_mark_text_changed();
            root_ui_component.set_changed_layout(true);
        }

        let mouse_pos: Vector2<f32> =
            Vector2::new(mouse_move_data._mouse_pos.x as f32, mouse_move_data._mouse_pos.y as f32);
        let mouse_pos_delta: Vector2<f32> = Vector2::new(
            mouse_move_data._mouse_pos_delta.x as f32,
            mouse_move_data._mouse_pos_delta.y as f32,
        );
        let mouse_moved: bool = 0 != mouse_move_data._mouse_pos_delta.x || 0 != mouse_move_data._mouse_pos_delta.y;
        let mut layout_counts = UILayoutUpdateCounts::default();

        // gather changed layout flags
        root_ui_component.recursive_update_ui_component(&mut layout_counts);

        // update ui layout
        let contents_area = Vector4::new(0.0, 0.0, window_size.x as f32, window_size.y as f32);
        let contents_area_size = Vector2::new(window_size.x as f32, window_size.y as f32);
        let required_contents_size = Vector2::<f32>::zeros();
        let mut child_ui_pos = Vector2::<f32>::zeros();
        let inherit_changed_layout: bool = false;
        let update_depth: u32 = 0;
        let border: f32 = 0.0;
        let round: f32 = 0.0;

        if root_ui_component.get_enable()
            && (root_ui_component.get_changed_layout() || root_ui_component.get_changed_deep_child_layout())
        {
            root_ui_component.recursive_update_layout_size(
                inherit_changed_layout,
                &contents_area_size,
                &self._font_data.borrow(),
                self._dpi_scale,
                &mut layout_counts,
            );

            root_ui_component.update_layout_area(
                UILayoutType::FloatLayout,
                Orientation::HORIZONTAL,
                DEFAULT_HORIZONTAL_ALIGN,
                DEFAULT_VERTICAL_ALIGN,
                &contents_area,
                &contents_area_size,
                &required_contents_size,
                &Vector2::<f32>::zeros(),
                &Vector2::<f32>::zeros(),
                &contents_area,
                border,
                round,
                &mut child_ui_pos,
                update_depth,
                self._dpi_scale,
                &mut layout_counts,
            );

            root_ui_component.recursive_update_layout(
                inherit_changed_layout,
                update_depth,
                &self._font_data.borrow(),
                self._dpi_scale,
                &mut layout_counts,
            );
        }

        // log::info!(
        //     "Total prepare_layout_state: {}, Total compute_required_sizes: {}, Total component_bounds: {}, Total arrange_layout_tree: {}",
        //     layout_counts.total_prepare_layout_state,
        //     layout_counts.total_compute_required_sizes,
        //     layout_counts.total_component_bounds,
        //     layout_counts.total_arrange_layout_tree
        // );

        let mut touch_event: bool = false;
        let mut wheel_scroll_consumed: bool = false;
        let mut gamepad_scroll_consumed: bool = false;
        root_ui_component.recursive_touch_event(
            delta_time as f32,
            self._dpi_scale,
            &mouse_pos,
            &mouse_pos_delta,
            mouse_moved,
            mouse_move_data,
            mouse_input_data,
            &engine_core._joystick_input_data,
            &mut touch_event,
            &mut wheel_scroll_consumed,
            &mut gamepad_scroll_consumed,
        );

        // collect_ui_render_data
        let font_data = self._font_data.borrow();
        let atlas_gen_before = font_data.get_atlas_generation();
        let need_to_collect_render_data: bool = false;
        let opacity: f32 = 1.0;
        let mut render_ui_count: u32 = 0;
        let mut render_ui_group: Vec<UIRenderGroupData> = Vec::new();
        let mut prev_render_group_data = UIRenderGroupData {
            _accumulated_render_count: 0,
            _material_instance: std::ptr::null(),
        };

        let restrict_renderable_area: bool = false;
        root_ui_component.collect_ui_render_data(
            &font_data,
            &mut render_ui_count,
            &mut render_ui_group,
            &mut prev_render_group_data,
            &mut self._ui_render_data_list,
            need_to_collect_render_data,
            opacity,
            self._dpi_scale,
            restrict_renderable_area,
        );

        // If the dynamic font atlas overflowed and reset mid-collection, re-collect once so all UVs are fresh
        if font_data.get_atlas_generation() != atlas_gen_before {
            render_ui_count = 0;
            render_ui_group.clear();
            prev_render_group_data = UIRenderGroupData {
                _accumulated_render_count: 0,
                _material_instance: std::ptr::null(),
            };
            root_ui_component.collect_ui_render_data(
                &font_data,
                &mut render_ui_count,
                &mut render_ui_group,
                &mut prev_render_group_data,
                &mut self._ui_render_data_list,
                true,
                opacity,
                self._dpi_scale,
                restrict_renderable_area,
            );
        }

        // last render count
        if 0 < render_ui_count {
            UIRenderGroupData::add_ui_render_group_data(
                &mut render_ui_group,
                render_ui_count,
                &mut prev_render_group_data,
                std::ptr::null(),
            );
        }
        self._render_ui_count = render_ui_count;
        self._render_ui_group = render_ui_group;
    }
}

impl<'a> UIWorldAxis<'a> {
    pub fn create_ui_world_axis(root_widget: &mut WidgetDefault<'a>) -> UIWorldAxis<'a> {
        let widget_axis_x = UIManager::create_widget("ui_axis_x", UIWidgetTypes::Default);
        let ui_component_axis_x = ptr_as_mut(widget_axis_x.as_ref()).get_ui_component_mut();
        ui_component_axis_x.set_enable_dpi_scale(false);
        ui_component_axis_x.set_text("X");
        ui_component_axis_x.set_size(10.0, 10.0);
        ui_component_axis_x.set_font_size(20.0);
        ui_component_axis_x.set_color(get_color32(255, 255, 255, 0));
        ui_component_axis_x.set_font_color(get_color32(255, 0, 0, 255));
        ui_component_axis_x.set_halign(HorizontalAlign::CENTER);
        ui_component_axis_x.set_valign(VerticalAlign::CENTER);
        ui_component_axis_x.set_pivot_preset(PIVOT_CENTER);
        root_widget.add_widget(&widget_axis_x);

        let widget_axis_y = UIManager::create_widget("ui_axis_y", UIWidgetTypes::Default);
        let ui_component_axis_y = ptr_as_mut(widget_axis_y.as_ref()).get_ui_component_mut();
        ui_component_axis_y.set_enable_dpi_scale(false);
        ui_component_axis_y.set_text("Y");
        ui_component_axis_y.set_size(10.0, 10.0);
        ui_component_axis_y.set_font_size(20.0);
        ui_component_axis_y.set_color(get_color32(255, 255, 255, 0));
        ui_component_axis_y.set_font_color(get_color32(0, 255, 0, 255));
        ui_component_axis_y.set_halign(HorizontalAlign::CENTER);
        ui_component_axis_y.set_valign(VerticalAlign::CENTER);
        ui_component_axis_y.set_pivot_preset(PIVOT_CENTER);
        root_widget.add_widget(&widget_axis_y);

        let widget_axis_z = UIManager::create_widget("ui_axis_z", UIWidgetTypes::Default);
        let ui_component_axis_z = ptr_as_mut(widget_axis_z.as_ref()).get_ui_component_mut();
        ui_component_axis_z.set_enable_dpi_scale(false);
        ui_component_axis_z.set_text("Z");
        ui_component_axis_z.set_size(10.0, 10.0);
        ui_component_axis_z.set_font_size(20.0);
        ui_component_axis_z.set_color(get_color32(255, 255, 255, 0));
        ui_component_axis_z.set_font_color(get_color32(0, 0, 255, 255));
        ui_component_axis_z.set_halign(HorizontalAlign::CENTER);
        ui_component_axis_z.set_valign(VerticalAlign::CENTER);
        ui_component_axis_z.set_pivot_preset(PIVOT_CENTER);
        root_widget.add_widget(&widget_axis_z);

        UIWorldAxis {
            _visible: true,
            _widget_axis_x: widget_axis_x,
            _widget_axis_y: widget_axis_y,
            _widget_axis_z: widget_axis_z,
        }
    }

    pub fn get_visible(&self) -> bool {
        self._visible
    }

    pub fn set_visible(&mut self, visible: bool) {
        self._visible = visible;
        ptr_as_mut(self._widget_axis_x.as_ref()).get_ui_component_mut().set_visible(visible);
        ptr_as_mut(self._widget_axis_y.as_ref()).get_ui_component_mut().set_visible(visible);
        ptr_as_mut(self._widget_axis_z.as_ref()).get_ui_component_mut().set_visible(visible);
    }

    pub fn update_world_axis(&mut self, main_camera: &CameraObjectData) {
        if false == self.get_visible() {
            return;
        }

        let debug_line_manager = get_debug_line_manager_mut();
        let window_height: f32 = main_camera._window_size.y as f32;
        let size: f32 = window_height * 0.05;
        let border: f32 = 20.0;
        let start_pos_x: f32 = size * 2.0 + border;
        let start_pos_y: f32 = window_height - (size * 2.0 + border);
        let camera_up = main_camera._transform_object.get_up();
        let camera_right = main_camera._transform_object.get_right();
        let axis_x: Vector2<f32> = Vector2::new(camera_right.x, -camera_up.x) * size;
        let axis_y: Vector2<f32> = Vector2::new(camera_right.y, -camera_up.y) * size;
        let axis_z: Vector2<f32> = Vector2::new(camera_right.z, -camera_up.z) * size;

        let ui_component_x = ptr_as_mut(self._widget_axis_x.as_ref()).get_ui_component_mut();
        ui_component_x.set_pos(start_pos_x + axis_x.x * 1.25, start_pos_y + axis_x.y * 1.25);

        let ui_component_y = ptr_as_mut(self._widget_axis_y.as_ref()).get_ui_component_mut();
        ui_component_y.set_pos(start_pos_x + axis_y.x * 1.25, start_pos_y + axis_y.y * 1.25);

        let ui_component_z = ptr_as_mut(self._widget_axis_z.as_ref()).get_ui_component_mut();
        ui_component_z.set_pos(start_pos_x + axis_z.x * 1.25, start_pos_y + axis_z.y * 1.25);

        // update debug line
        debug_line_manager.add_debug_line_2d(
            &Vector2::new(start_pos_x, start_pos_y),
            &Vector2::new(start_pos_x + axis_x.x, start_pos_y + axis_x.y),
            get_color32(255, 0, 0, 255),
        );

        debug_line_manager.add_debug_line_2d(
            &Vector2::new(start_pos_x, start_pos_y),
            &Vector2::new(start_pos_x + axis_y.x, start_pos_y + axis_y.y),
            get_color32(0, 255, 0, 255),
        );

        debug_line_manager.add_debug_line_2d(
            &Vector2::new(start_pos_x, start_pos_y),
            &Vector2::new(start_pos_x + axis_z.x, start_pos_y + axis_z.y),
            get_color32(0, 0, 255, 255),
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_dpi_scale_and_font_scale_isolation() {
        set_global_ui_scale(1.0);
        set_global_font_scale(1.0);
        let mut ui_manager = UIManager::create_ui_manager();
        ui_manager.update_window_size(&Vector2::new(1280, 720));

        let expected_dpi = 720.0_f32 / 1080.0_f32;
        assert!((ui_manager.get_dpi_scale() - expected_dpi).abs() < 1e-5);
        assert!((get_global_dpi_scale() - expected_dpi).abs() < 1e-5);

        // Changing font scale must never overwrite GLOBAL_DPI_SCALE
        set_global_font_scale(1.4);
        assert!((get_global_font_scale() - 1.4).abs() < 1e-5);
        assert!((get_global_dpi_scale() - expected_dpi).abs() < 1e-5);

        // Reset globals for cleanliness
        set_global_font_scale(1.0);
        set_global_dpi_scale(1.0);
    }

    #[test]
    fn test_ui_scale() {
        set_global_ui_scale(1.0);
        let mut ui_manager = UIManager::create_ui_manager();
        ui_manager.update_window_size(&Vector2::new(1920, 1080));
        assert!((ui_manager.get_dpi_scale() - 1.0).abs() < 1e-5);

        set_global_ui_scale(1.5);
        assert!((get_global_ui_scale() - 1.5).abs() < 1e-5);

        // Reset globals
        set_global_ui_scale(1.0);
        set_global_dpi_scale(1.0);
    }

    #[test]
    fn test_is_fullwidth() {
        // Hangul syllables
        assert!(UIComponentInstance::is_fullwidth('가'));
        assert!(UIComponentInstance::is_fullwidth('힣'));
        assert!(UIComponentInstance::is_fullwidth('한'));
        assert!(UIComponentInstance::is_fullwidth('글'));

        // Hangul jamo
        assert!(UIComponentInstance::is_fullwidth('ㄱ'));
        assert!(UIComponentInstance::is_fullwidth('ㅏ'));

        // Halfwidth ASCII
        assert!(!UIComponentInstance::is_fullwidth('A'));
        assert!(!UIComponentInstance::is_fullwidth('z'));
        assert!(!UIComponentInstance::is_fullwidth('0'));
        assert!(!UIComponentInstance::is_fullwidth('9'));
        assert!(!UIComponentInstance::is_fullwidth('!'));
        assert!(!UIComponentInstance::is_fullwidth(' '));
    }

    #[test]
    fn test_font_glyph_indexing() {
        // Test font data with _chars mapping
        let chars_str = " ABC가나다";
        let mut char_to_index = Vec::new();
        let mut max_cp = 0;
        for ch in chars_str.chars() {
            max_cp = max_cp.max(ch as usize);
        }
        char_to_index.resize(max_cp + 1, -1);
        for (idx, ch) in chars_str.chars().enumerate() {
            char_to_index[ch as usize] = idx as i32;
        }

        let font_data = FontData {
            _font_data_name: String::from("TestKoreanFont"),
            _font_size: Vector2::new(32.0, 32.0),
            _char_to_index: char_to_index,
            ..Default::default()
        };

        assert_eq!(font_data.get_glyph_index(' '), Some(0));
        assert_eq!(font_data.get_glyph_index('A'), Some(1));
        assert_eq!(font_data.get_glyph_index('B'), Some(2));
        assert_eq!(font_data.get_glyph_index('C'), Some(3));
        assert_eq!(font_data.get_glyph_index('가'), Some(4));
        assert_eq!(font_data.get_glyph_index('나'), Some(5));
        assert_eq!(font_data.get_glyph_index('다'), Some(6));
        assert_eq!(font_data.get_glyph_index('힣'), None); // Not in chars

        // Test fallback to range_min..range_max when _char_to_index is empty
        let ascii_font_data = FontData {
            _font_data_name: String::from("TestAsciiFont"),
            _range_min: 32,
            _range_max: 126,
            _font_size: Vector2::new(39.0, 83.0),
            ..Default::default()
        };
        assert_eq!(ascii_font_data.get_glyph_index(' '), Some(0));
        assert_eq!(ascii_font_data.get_glyph_index('!'), Some(1));
        assert_eq!(ascii_font_data.get_glyph_index('A'), Some(65 - 32));
        assert_eq!(ascii_font_data.get_glyph_index('가'), None);
    }

    #[test]
    fn test_korean_text_contents_size_calculation() {
        let cjk_font = FontData {
            _font_data_name: String::from("CJKFont"),
            _font_size: Vector2::new(32.0, 32.0),
            ..Default::default()
        };

        let mut comp = UIComponentInstance::default();
        comp.set_font_size(32.0);

        // "안녕" -> 2 fullwidth chars = 4 half-columns
        comp.set_text("안녕");
        let size_ko = comp.compute_text_contents_size(&cjk_font, 1.0);
        assert_eq!(comp._text_counts, vec![4]);

        // "Hi" -> 2 halfwidth chars = 2 half-columns
        comp.set_text("Hi");
        let size_en = comp.compute_text_contents_size(&cjk_font, 1.0);
        assert_eq!(comp._text_counts, vec![2]);

        // Fullwidth width must be exactly 2x halfwidth
        assert!((size_ko.x - size_en.x * 2.0).abs() < 1e-4);

        // "안녕 Hi!" -> 2 fullwidth (4) + space (1) + 'H'(1) + 'i'(1) + '!'(1) = 8 half-columns
        comp.set_text("안녕 Hi!");
        comp.compute_text_contents_size(&cjk_font, 1.0);
        assert_eq!(comp._text_counts, vec![8]);
    }

    #[test]
    fn test_scrollbar_indicator_drag_and_gamepad_hover_scroll() {
        let mut container = UIComponentInstance::default();
        container.set_scroll_y(true);
        container.set_enable_renderable_area(true);
        container._contents_area = Vector4::new(100.0, 100.0, 300.0, 300.0);
        container._renderable_area = Vector4::new(100.0, 100.0, 300.0, 300.0);
        container._contents_area_size = Vector2::new(200.0, 200.0);
        container._required_contents_size = Vector2::new(200.0, 600.0); // max_scroll = 400

        let metrics = container.compute_scrollbar_y_metrics(1.0).expect("scrollbar metrics");
        assert!((metrics._max_scroll - 400.0).abs() < 1e-4);

        // Grab thumb center and drag halfway down
        let mouse_move = crate::core::input::create_mouse_move_data(1280, 720);
        let mut mouse_input = MouseInputData::default();
        let joystick = JoystickInputData::new_for_test();
        mouse_input._btn_l_pressed = true;
        mouse_input._btn_l_hold = true;
        let thumb_cx = (metrics._thumb_area.x + metrics._thumb_area.z) * 0.5;
        let thumb_cy = (metrics._thumb_area.y + metrics._thumb_area.w) * 0.5;
        let mut touch_event = false;
        let mut wheel_consumed = false;
        let mut pad_consumed = false;
        container.recursive_touch_event(
            0.016,
            1.0,
            &Vector2::new(thumb_cx, thumb_cy),
            &Vector2::zeros(),
            false,
            &mouse_move,
            &mouse_input,
            &joystick,
            &mut touch_event,
            &mut wheel_consumed,
            &mut pad_consumed,
        );
        assert!(container._scrollbar_dragging_y);
        assert!(touch_event);

        // Drag down by half the travel distance
        mouse_input._btn_l_pressed = false;
        let half_travel = (metrics._track_h - metrics._thumb_h) * 0.5;
        touch_event = false;
        wheel_consumed = false;
        container.recursive_touch_event(
            0.016,
            1.0,
            &Vector2::new(thumb_cx + 40.0, thumb_cy + half_travel),
            &Vector2::new(40.0, half_travel),
            true,
            &mouse_move,
            &mouse_input,
            &joystick,
            &mut touch_event,
            &mut wheel_consumed,
            &mut pad_consumed,
        );
        assert!((container.get_scroll_pos_y() - 200.0).abs() < 1.0);

        // Release drag, then hover inside container and press gamepad DPadDown
        mouse_input._btn_l_hold = false;
        let mut pad_joystick = JoystickInputData::new_for_test();
        pad_joystick._btn_down = ButtonState::Hold;
        touch_event = false;
        wheel_consumed = false;
        pad_consumed = false;
        container.recursive_touch_event(
            0.1,
            1.0,
            &Vector2::new(150.0, 150.0),
            &Vector2::zeros(),
            false,
            &mouse_move,
            &mouse_input,
            &pad_joystick,
            &mut touch_event,
            &mut wheel_consumed,
            &mut pad_consumed,
        );
        assert!(!container._scrollbar_dragging_y);
        // Next frame applies gamepad hover scroll
        touch_event = false;
        wheel_consumed = false;
        pad_consumed = false;
        let before = container.get_scroll_pos_y();
        container.recursive_touch_event(
            0.1,
            1.0,
            &Vector2::new(150.0, 150.0),
            &Vector2::zeros(),
            false,
            &mouse_move,
            &mouse_input,
            &pad_joystick,
            &mut touch_event,
            &mut wheel_consumed,
            &mut pad_consumed,
        );
        assert!(pad_consumed);
        assert!(container.get_scroll_pos_y() > before);
    }

    #[test]
    fn test_scroll_into_view_and_effective_render_area_prevent_out_of_bounds_snap() {
        let mut container = UIComponentInstance::default();
        container.set_scroll_y(true);
        container.set_enable_renderable_area(true);
        container._contents_area = Vector4::new(100.0, 200.0, 400.0, 500.0);
        container._renderable_area = Vector4::new(100.0, 200.0, 400.0, 500.0);
        container._contents_area_size = Vector2::new(300.0, 300.0);
        container._required_contents_size = Vector2::new(300.0, 700.0);
        container._layout_scroll_pos = Vector2::new(0.0, 0.0);

        let mut child = UIComponentInstance::default();
        child._parent = &container as *const UIComponentInstance;
        child._render_area = Vector4::new(110.0, 520.0, 380.0, 560.0);
        child._ui_area = Vector4::new(110.0, 516.0, 380.0, 564.0);

        container.scroll_into_view(&child);
        assert!((container.get_scroll_pos_y() - 64.0).abs() < 1e-4);

        // Even before layout pass updates child._render_area, effective_render_area is inside container [200..500]
        let effective = child.get_effective_render_area();
        assert!(effective.y >= 200.0);
        assert!(effective.w <= 500.0);
        assert!((effective.w - 496.0).abs() < 1e-4);

        // Unlaid-out zero-sized target must not snap scroll_pos back to 0.0
        let unlaid_target = UIComponentInstance::default();
        container.scroll_into_view(&unlaid_target);
        assert!((container.get_scroll_pos_y() - 64.0).abs() < 1e-4);
    }

    #[test]
    fn test_clear_widgets_clears_child_parent_pointers() {
        let root = WidgetDefault::create_widget("root");
        let row = WidgetDefault::create_widget("row");
        let button = WidgetDefault::create_widget("button");
        ptr_as_mut(row.as_ref()).add_widget(&button);
        ptr_as_mut(root.as_ref()).add_widget(&row);
        assert!(row.has_parent());
        assert!(button.has_parent());
        assert!(!button.get_ui_component()._parent.is_null());

        ptr_as_mut(root.as_ref()).clear_widgets();
        assert!(!row.has_parent());
        assert!(row.get_ui_component()._parent.is_null());
        assert!(!button.has_parent());
        assert!(button.get_ui_component()._parent.is_null());
        // Calling get_effective_render_area on a retained detached Rc must never dereference freed parents
        let _ = button.get_ui_component().get_effective_render_area();
    }

    #[test]
    fn test_recursive_touch_event_survives_self_clearing_callback() {
        let parent = WidgetDefault::create_widget("parent");
        let child = WidgetDefault::create_widget("child");
        {
            let p_ui = ptr_as_mut(parent.as_ref()).get_ui_component_mut();
            p_ui._contents_area = Vector4::new(0.0, 0.0, 200.0, 200.0);
            p_ui._renderable_area = Vector4::new(0.0, 0.0, 200.0, 200.0);
        }
        let parent_ptr = parent.as_ref() as *const WidgetDefault;
        {
            let c_ui = ptr_as_mut(child.as_ref()).get_ui_component_mut();
            c_ui.set_touchable(true);
            c_ui._ui_area = Vector4::new(10.0, 10.0, 100.0, 100.0);
            c_ui._render_area = Vector4::new(10.0, 10.0, 100.0, 100.0);
            c_ui._renderable_area = Vector4::new(0.0, 0.0, 200.0, 200.0);
            c_ui.set_user_data(parent_ptr as *const c_void);
            c_ui.set_callback_touch_down(Some(Box::new(|widget, _, _| {
                let p = widget.get_user_data() as *const WidgetDefault;
                ptr_as_mut(p).clear_widgets();
                true
            })));
        }
        ptr_as_mut(parent.as_ref()).add_widget(&child);
        // Drop external Rc so parent._widgets holds the sole remaining strong reference
        drop(child);

        let mouse_move = crate::core::input::create_mouse_move_data(200, 200);
        let mut mouse_input = MouseInputData::default();
        mouse_input._btn_l_pressed = true;
        mouse_input._btn_l_hold = true;
        let joystick = JoystickInputData::new_for_test();
        let mut touch_event = false;
        let mut wheel_consumed = false;
        let mut pad_consumed = false;
        ptr_as_mut(parent.as_ref()).get_ui_component_mut().recursive_touch_event(
            0.016,
            1.0,
            &Vector2::new(50.0, 50.0),
            &Vector2::zeros(),
            false,
            &mouse_move,
            &mouse_input,
            &joystick,
            &mut touch_event,
            &mut wheel_consumed,
            &mut pad_consumed,
        );
        assert!(touch_event);
        assert!(parent._widgets.is_empty());
    }

    #[test]
    fn test_scroll_blocked_by_foreground_modal_but_allowed_over_child_button() {
        let root = WidgetDefault::create_widget("root");
        let bg_scroll = WidgetDefault::create_widget("bg_scroll");
        let row_btn = WidgetDefault::create_widget("row_btn");
        let modal = WidgetDefault::create_widget("modal");

        for w in [&root, &bg_scroll, &row_btn, &modal] {
            let ui = ptr_as_mut(w.as_ref()).get_ui_component_mut();
            ui._ui_area = Vector4::new(0.0, 0.0, 300.0, 300.0);
            ui._render_area = Vector4::new(0.0, 0.0, 300.0, 300.0);
            ui._contents_area = Vector4::new(0.0, 0.0, 300.0, 300.0);
            ui._renderable_area = Vector4::new(0.0, 0.0, 300.0, 300.0);
            ui._contents_area_size = Vector2::new(300.0, 300.0);
        }
        {
            let s_ui = ptr_as_mut(bg_scroll.as_ref()).get_ui_component_mut();
            s_ui.set_scroll_y(true);
            s_ui._required_contents_size = Vector2::new(300.0, 900.0);
        }
        ptr_as_mut(row_btn.as_ref()).get_ui_component_mut().set_touchable(true);
        ptr_as_mut(modal.as_ref()).get_ui_component_mut().set_touchable(true);

        ptr_as_mut(bg_scroll.as_ref()).add_widget(&row_btn);
        ptr_as_mut(root.as_ref()).add_widget(&bg_scroll);
        ptr_as_mut(root.as_ref()).add_widget(&modal);

        let mut mouse_move = crate::core::input::create_mouse_move_data(300, 300);
        mouse_move._scroll_delta.y = -2;
        let mouse_input = MouseInputData::default();
        let joystick = JoystickInputData::new_for_test();

        // 1. Foreground modal active: background scroll must NOT move
        let mut touch_event = false;
        let mut wheel_consumed = false;
        let mut pad_consumed = false;
        ptr_as_mut(root.as_ref()).get_ui_component_mut().recursive_touch_event(
            0.016,
            1.0,
            &Vector2::new(150.0, 150.0),
            &Vector2::zeros(),
            false,
            &mouse_move,
            &mouse_input,
            &joystick,
            &mut touch_event,
            &mut wheel_consumed,
            &mut pad_consumed,
        );
        assert!(touch_event);
        assert_eq!(bg_scroll.get_ui_component().get_scroll_pos_y(), 0.0);

        // 2. Modal hidden: hovering touchable child row_btn must STILL allow bg_scroll to wheel-scroll
        ptr_as_mut(modal.as_ref()).get_ui_component_mut().set_visible(false);
        touch_event = false;
        wheel_consumed = false;
        pad_consumed = false;
        ptr_as_mut(root.as_ref()).get_ui_component_mut().recursive_touch_event(
            0.016,
            1.0,
            &Vector2::new(150.0, 150.0),
            &Vector2::zeros(),
            false,
            &mouse_move,
            &mouse_input,
            &joystick,
            &mut touch_event,
            &mut wheel_consumed,
            &mut pad_consumed,
        );
        assert!(wheel_consumed);
        assert!(bg_scroll.get_ui_component().get_scroll_pos_y() > 0.0);
    }

    #[test]
    fn test_dropping_parent_widget_clears_child_parent_pointer() {
        let parent = WidgetDefault::create_widget("parent");
        let child = WidgetDefault::create_widget("child");
        ptr_as_mut(parent.as_ref()).add_widget(&child);
        assert!(child.has_parent());
        assert!(!child.get_ui_component()._parent.is_null());

        drop(parent);

        assert!(!child.has_parent());
        assert!(child.get_ui_component()._parent.is_null());
    }

    #[test]
    fn test_touch_callback_rebuilding_children_does_not_dispatch_to_new_children() {
        use std::sync::atomic::{AtomicUsize, Ordering};

        struct RebuildState<'a> {
            _parent: *mut WidgetDefault<'a>,
            _old_hits: AtomicUsize,
            _new_hits: AtomicUsize,
        }

        fn on_new_child_touch_down(_ui: &UIComponentInstance, _pos: &Vector2<f32>, _delta: &Vector2<f32>) -> bool {
            let state = ptr_as_ref(_ui.get_user_data() as *const RebuildState);
            state._new_hits.fetch_add(1, Ordering::SeqCst);
            true
        }

        fn on_old_child_touch_down(ui: &UIComponentInstance, _pos: &Vector2<f32>, _delta: &Vector2<f32>) -> bool {
            let state_ptr = ui.get_user_data() as *const RebuildState;
            let state = ptr_as_ref(state_ptr);
            state._old_hits.fetch_add(1, Ordering::SeqCst);
            let parent = ptr_as_mut(state._parent);
            parent.clear_widgets();

            let spawned = WidgetDefault::create_widget("spawned_child");
            let spawned_ui = ptr_as_mut(spawned.as_ref()).get_ui_component_mut();
            spawned_ui._ui_area = Vector4::new(0.0, 0.0, 100.0, 100.0);
            spawned_ui._render_area = Vector4::new(0.0, 0.0, 100.0, 100.0);
            spawned_ui._contents_area = Vector4::new(0.0, 0.0, 100.0, 100.0);
            spawned_ui._renderable_area = Vector4::new(0.0, 0.0, 100.0, 100.0);
            spawned_ui.set_touchable(true);
            spawned_ui.set_user_data(state_ptr as *const c_void);
            spawned_ui.set_callback_touch_down(Some(Box::new(on_new_child_touch_down as CallbackTouchEvent)));
            parent.add_widget(&spawned);
            true
        }

        let parent = WidgetDefault::create_widget("parent");
        let old_child = WidgetDefault::create_widget("old_child");
        let state = Box::new(RebuildState {
            _parent: parent.as_ref() as *const WidgetDefault as *mut WidgetDefault,
            _old_hits: AtomicUsize::new(0),
            _new_hits: AtomicUsize::new(0),
        });
        for w in [&parent, &old_child] {
            let ui = ptr_as_mut(w.as_ref()).get_ui_component_mut();
            ui._ui_area = Vector4::new(0.0, 0.0, 100.0, 100.0);
            ui._render_area = Vector4::new(0.0, 0.0, 100.0, 100.0);
            ui._contents_area = Vector4::new(0.0, 0.0, 100.0, 100.0);
            ui._renderable_area = Vector4::new(0.0, 0.0, 100.0, 100.0);
        }
        {
            let ui = ptr_as_mut(old_child.as_ref()).get_ui_component_mut();
            ui.set_touchable(true);
            ui.set_user_data(&*state as *const RebuildState as *const c_void);
            ui.set_callback_touch_down(Some(Box::new(on_old_child_touch_down as CallbackTouchEvent)));
        }
        ptr_as_mut(parent.as_ref()).add_widget(&old_child);

        let mouse_move = crate::core::input::create_mouse_move_data(200, 200);
        let mut mouse_input = MouseInputData::default();
        mouse_input._btn_l_pressed = true;
        mouse_input._btn_l_hold = true;
        let joystick = JoystickInputData::new_for_test();
        let mut touch_event = false;
        let mut wheel_consumed = false;
        let mut pad_consumed = false;
        ptr_as_mut(parent.as_ref()).get_ui_component_mut().recursive_touch_event(
            0.016,
            1.0,
            &Vector2::new(50.0, 50.0),
            &Vector2::zeros(),
            false,
            &mouse_move,
            &mouse_input,
            &joystick,
            &mut touch_event,
            &mut wheel_consumed,
            &mut pad_consumed,
        );
        assert!(touch_event);
        assert_eq!(state._old_hits.load(Ordering::SeqCst), 1);
        assert_eq!(state._new_hits.load(Ordering::SeqCst), 0);
        assert_eq!(parent._widgets.len(), 1);
    }

    #[test]
    fn test_dynamic_raster_proportional_layout_and_pixel_snap() {
        let root = if std::path::PathBuf::from("resources").exists() {
            std::path::PathBuf::from(".")
        } else {
            std::path::PathBuf::from("..")
        };
        let ttf_path = root.join("resources/engine_resources/externals/fonts/Pretendard-Regular.ttf");
        if !ttf_path.exists() {
            return;
        }
        let font_bytes = std::fs::read(&ttf_path).expect("Failed to read Pretendard");
        let texture = system::newRcRefCell(crate::vulkan_context::texture::TextureData::default());
        let font_data = FontData::create_dynamic_font_data("Pretendard-Regular_Korean", font_bytes, texture);

        let mut comp_narrow = UIComponentInstance::default();
        comp_narrow.set_enable_dpi_scale(false);
        comp_narrow.set_font_size(20.0);
        comp_narrow.set_text("iiiiiiiiii");
        let size_narrow = comp_narrow.compute_text_contents_size(&font_data, 1.0);

        let mut comp_wide = UIComponentInstance::default();
        comp_wide.set_enable_dpi_scale(false);
        comp_wide.set_font_size(20.0);
        comp_wide.set_text("WWWWWWWWWW");
        let size_wide = comp_wide.compute_text_contents_size(&font_data, 1.0);

        assert!(
            size_wide.x > size_narrow.x * 2.0,
            "Proportional width must reflect real glyph advances: narrow={} wide={}",
            size_narrow.x,
            size_wide.x
        );

        // Verify emitted quads snap to exact integer screen pixels matching atlas texel dimensions
        let mut comp = UIComponentInstance::default();
        comp.set_enable_dpi_scale(false);
        comp.set_font_size(20.0);
        comp.set_text("Hello 한글");
        comp._contents_area = Vector4::new(10.3, 20.7, 300.3, 80.7);
        comp._contents_area_size = Vector2::new(290.0, 60.0);
        comp._renderable_area = comp._contents_area;
        comp.compute_text_contents_size(&font_data, 1.0);

        let mut group = Vec::new();
        let mut prev_group = UIRenderGroupData {
            _accumulated_render_count: 0,
            _material_instance: std::ptr::null(),
        };
        let mut instances = vec![UIRenderData::default(); 32];
        comp.collect_ui_font_render_data(
            &font_data,
            0,
            &mut group,
            &mut prev_group,
            &mut instances,
            1.0,
            1.0,
            false,
        );
        assert!(comp._render_text_count >= 7);
        for i in 0..comp._render_text_count as usize {
            let area = instances[i]._ui_render_area;
            assert_eq!(area.x.fract(), 0.0, "quad x1 must snap to integer pixel");
            assert_eq!(area.y.fract(), 0.0, "quad y1 must snap to integer pixel");
            assert_eq!(area.z.fract(), 0.0, "quad x2 must snap to integer pixel");
            assert_eq!(area.w.fract(), 0.0, "quad y2 must snap to integer pixel");
            let uv = instances[i]._ui_texcoord;
            let atlas_px_w = ((uv.z - uv.x) * crate::scene::dynamic_font_atlas::DYNAMIC_FONT_ATLAS_SIZE as f32).round();
            let atlas_px_h = ((uv.w - uv.y) * crate::scene::dynamic_font_atlas::DYNAMIC_FONT_ATLAS_SIZE as f32).round();
            assert_eq!(
                area.z - area.x,
                atlas_px_w,
                "quad width must match atlas texel width 1:1"
            );
            assert_eq!(
                area.w - area.y,
                atlas_px_h,
                "quad height must match atlas texel height 1:1"
            );
        }
    }
}
