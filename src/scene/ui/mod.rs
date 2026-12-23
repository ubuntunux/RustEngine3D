mod component;
mod layout;
mod manager;
mod text_layout;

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
    pub _parent_renderable_area_border: f32,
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
            _parent_renderable_area_border: 0.0,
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

    #[test]
    fn test_parent_rounded_renderable_area_preserves_full_mask_for_partial_child() {
        let font_data = FontData::default();
        let mut counts = UILayoutUpdateCounts::default();

        // Case 1: Parent with rounded renderable_area and partial-width child progress bar.
        let mut root = UIComponentInstance::default();
        root.set_enable_dpi_scale(false);
        root.set_layout_type(UILayoutType::FloatLayout);
        root.set_size(400.0, 200.0);
        root._contents_area = Vector4::new(0.0, 0.0, 400.0, 200.0);
        root._contents_area_size = Vector2::new(400.0, 200.0);
        root._render_area = Vector4::new(0.0, 0.0, 400.0, 200.0);
        root._renderable_area = Vector4::new(0.0, 0.0, 400.0, 200.0);
        root._parent_renderable_area = Vector4::new(0.0, 0.0, 400.0, 200.0);

        let mut clip_parent = UIComponentInstance::default();
        clip_parent.set_enable_dpi_scale(false);
        clip_parent.set_layout_type(UILayoutType::FloatLayout);
        clip_parent.set_size(246.0, 36.0);
        clip_parent.set_round(13.0);
        clip_parent.set_border(0.0);
        clip_parent.set_enable_renderable_area(true);
        clip_parent.set_renderable(false);

        let mut partial_bar = UIComponentInstance::default();
        partial_bar.set_enable_dpi_scale(false);
        partial_bar.set_size_hint_x(Some(0.25));
        partial_bar.set_size_hint_y(Some(1.0));
        partial_bar.set_renderable(true);

        clip_parent._parent = &root;
        partial_bar._parent = &clip_parent;
        clip_parent._children.push(&partial_bar);
        root._children.push(&clip_parent);

        root.recursive_update_layout_size(true, &Vector2::new(400.0, 200.0), &font_data, 1.0, &mut counts);
        root.recursive_update_layout(true, 0, &font_data, 1.0, &mut counts);

        let mut render_count = 0u32;
        let mut group = Vec::new();
        let mut prev_group = UIRenderGroupData {
            _accumulated_render_count: 0,
            _material_instance: std::ptr::null(),
        };
        let mut instances = vec![UIRenderData::default(); 8];
        root.collect_ui_render_data(
            &font_data,
            &mut render_count,
            &mut group,
            &mut prev_group,
            &mut instances,
            true,
            1.0,
            1.0,
            false,
        );

        assert_eq!(render_count, 2, "Expected root and partial_bar render instances");
        let bar_data = &instances[1];
        let bar_width = bar_data._ui_render_area.z - bar_data._ui_render_area.x;
        let mask_width = bar_data._ui_renderable_area.z - bar_data._ui_renderable_area.x;
        assert!(
            (bar_width - 61.5).abs() < 1e-3,
            "Partial bar render width should be 25% of 246 (61.5), got {bar_width}"
        );
        assert!(
            (mask_width - 246.0).abs() < 1e-3,
            "Parent rounded clip mask must stay full parent width (246.0), got {mask_width}"
        );
        assert_eq!(bar_data._ui_renderable_area_round, 13.0);
        assert_ne!(
            bar_data._ui_render_flags & UI_RENDER_FLAG_ENABLE_RENDERABLE_AREA,
            0,
            "Child of enable_renderable_area parent must have renderable area flag"
        );

        // Case 2: Intermediate container with enable_renderable_area == false must forward round & border.
        let mut mid = UIComponentInstance::default();
        mid.set_enable_dpi_scale(false);
        mid.set_layout_type(UILayoutType::FloatLayout);
        mid.set_size_hint_x(Some(1.0));
        mid.set_size_hint_y(Some(1.0));
        mid.set_enable_renderable_area(false);
        mid.set_renderable(false);

        let mut leaf = UIComponentInstance::default();
        leaf.set_enable_dpi_scale(false);
        leaf.set_size_hint_x(Some(0.3));
        leaf.set_size_hint_y(Some(1.0));
        leaf.set_renderable(true);

        clip_parent._children.clear();
        clip_parent.set_border(4.0);
        clip_parent.set_changed_layout(true);
        mid._parent = &clip_parent;
        leaf._parent = &mid;
        mid._children.push(&leaf);
        clip_parent._children.push(&mid);
        root.set_changed_layout(true);

        root.recursive_update_layout_size(true, &Vector2::new(400.0, 200.0), &font_data, 1.0, &mut counts);
        root.recursive_update_layout(true, 0, &font_data, 1.0, &mut counts);

        let mut render_count2 = 0u32;
        let mut group2 = Vec::new();
        let mut prev_group2 = UIRenderGroupData {
            _accumulated_render_count: 0,
            _material_instance: std::ptr::null(),
        };
        let mut instances2 = vec![UIRenderData::default(); 8];
        root.collect_ui_render_data(
            &font_data,
            &mut render_count2,
            &mut group2,
            &mut prev_group2,
            &mut instances2,
            true,
            1.0,
            1.0,
            false,
        );

        assert_eq!(render_count2, 2);
        let leaf_data = &instances2[1];
        assert_eq!(leaf_data._ui_renderable_area_round, 13.0);
        assert_eq!(leaf_data._ui_renderable_area_border, 2.0);
        assert!(
            ((leaf_data._ui_renderable_area.z - leaf_data._ui_renderable_area.x) - 242.0).abs() < 1e-3,
            "Forwarded clip mask should apply border inset (246 - 2*2 = 242)"
        );
        assert_ne!(leaf_data._ui_render_flags & UI_RENDER_FLAG_ENABLE_RENDERABLE_AREA, 0);
    }
}
