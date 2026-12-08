use std::collections::HashMap;

use crate::constants::JOYSTICK_SENSOR_DEAD_ZONE;
use nalgebra::Vector2;
use sdl2::controller::{Axis, Button, GameController};
use sdl2::{GameControllerSubsystem, Sdl};
use winit::keyboard::KeyCode;

pub type KeyMap = HashMap<KeyCode, bool>;

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum ButtonState {
    None,
    Pressed,
    Hold,
    Released,
}

#[derive(Clone, Debug)]
pub struct KeyboardInputData {
    pub _keyboard_down: bool,
    pub _keyboard_pressed: bool,
    pub _keyboard_up: bool,
    pub _key_pressed_map: KeyMap,
    pub _key_hold_map: KeyMap,
    pub _key_released_map: KeyMap,
    pub _modifier_keys_shift: bool,
    pub _modifier_keys_control: bool,
    pub _modifier_keys_alt: bool,
    pub _modifier_keys_super: bool,
    pub _typed_text: String,
    pub _repeated_keys: Vec<KeyCode>,
}

#[derive(Clone, Debug)]
pub struct MouseMoveData {
    pub _mouse_pos: Vector2<i32>,
    pub _mouse_pos_delta: Vector2<i32>,
    pub _mouse_move_remainder: Vector2<f64>,
    pub _scroll_delta: Vector2<i32>,
    pub _touch_pos: Vector2<i32>,
    pub _primary_touch_id: Option<u64>,
    pub _is_touch_active: bool,
}

#[derive(Clone, Debug)]
pub struct MouseInputData {
    pub _btn_l_pressed: bool,
    pub _btn_m_pressed: bool,
    pub _btn_r_pressed: bool,
    pub _btn_l_hold: bool,
    pub _btn_m_hold: bool,
    pub _btn_r_hold: bool,
    pub _btn_l_released: bool,
    pub _btn_m_released: bool,
    pub _btn_r_released: bool,
}

impl Default for MouseInputData {
    fn default() -> MouseInputData {
        MouseInputData {
            _btn_l_pressed: false,
            _btn_m_pressed: false,
            _btn_r_pressed: false,
            _btn_l_hold: false,
            _btn_m_hold: false,
            _btn_r_hold: false,
            _btn_l_released: false,
            _btn_m_released: false,
            _btn_r_released: false,
        }
    }
}

pub struct JoystickInputData {
    pub _stick_left_direction: Vector2<i16>,
    pub _stick_right_direction: Vector2<i16>,
    pub _btn_left_stick: ButtonState,
    pub _btn_right_stick: ButtonState,
    pub _btn_left: ButtonState,
    pub _btn_right: ButtonState,
    pub _btn_up: ButtonState,
    pub _btn_down: ButtonState,
    pub _btn_a: ButtonState,
    pub _btn_b: ButtonState,
    pub _btn_x: ButtonState,
    pub _btn_y: ButtonState,
    pub _btn_left_shoulder: ButtonState,
    pub _btn_left_trigger: ButtonState,
    pub _btn_left_trigger_value: u16,
    pub _btn_right_shoulder: ButtonState,
    pub _btn_right_trigger: ButtonState,
    pub _btn_right_trigger_value: u16,
    pub _btn_back: ButtonState,
    pub _btn_start: ButtonState,
    pub _btn_guide: ButtonState,
    pub _is_any_button_pressed: bool,
    pub _is_any_button_hold: bool,
    pub _game_controller_subsystem: Option<GameControllerSubsystem>,
    pub _game_controllers: HashMap<u32, GameController>,
    pub _active_controller_id: Option<u32>,
}

// Implementation
pub fn create_keyboard_input_data() -> Box<KeyboardInputData> {
    Box::new(KeyboardInputData {
        _keyboard_down: false,
        _keyboard_pressed: false,
        _keyboard_up: false,
        _key_pressed_map: KeyMap::new(),
        _key_hold_map: KeyMap::new(),
        _key_released_map: KeyMap::new(),
        _modifier_keys_shift: false,
        _modifier_keys_control: false,
        _modifier_keys_alt: false,
        _modifier_keys_super: false,
        _typed_text: String::new(),
        _repeated_keys: Vec::new(),
    })
}

pub fn create_mouse_move_data(width: i32, height: i32) -> Box<MouseMoveData> {
    let mouse_pos = Vector2::new(width, height);
    Box::new(MouseMoveData {
        _mouse_pos: mouse_pos.clone(),
        _mouse_pos_delta: Vector2::new(0, 0),
        _mouse_move_remainder: Vector2::zeros(),
        _scroll_delta: Vector2::new(0, 0),
        _touch_pos: mouse_pos.clone(),
        _primary_touch_id: None,
        _is_touch_active: false,
    })
}

pub fn create_mouse_input_data() -> Box<MouseInputData> {
    Box::new(MouseInputData::default())
}

impl MouseMoveData {
    pub fn clear_mouse_move_delta(&mut self) {
        self._mouse_pos_delta.x = 0;
        self._mouse_pos_delta.y = 0;
        self._scroll_delta.x = 0;
        self._scroll_delta.y = 0;
    }

    pub fn clamp_mouse_pos(pos: i32, limit_pos: i32) -> i32 {
        if limit_pos <= 0 || pos < 0 {
            0
        } else if limit_pos <= pos {
            limit_pos - 1
        } else {
            pos
        }
    }

    pub fn update_mouse_pos(&mut self, position: &(i32, i32), window_size: &Vector2<i32>, update_mouse_pos: bool) {
        self._mouse_pos_delta.x += position.0 - self._mouse_pos.x;
        self._mouse_pos_delta.y += position.1 - self._mouse_pos.y;
        self._mouse_move_remainder = Vector2::zeros();
        if update_mouse_pos {
            self._mouse_pos.x = MouseMoveData::clamp_mouse_pos(position.0, window_size.x);
            self._mouse_pos.y = MouseMoveData::clamp_mouse_pos(position.1, window_size.y);
        }
    }

    pub fn update_mouse_move(&mut self, delta: &(i32, i32), window_size: &Vector2<i32>, update_mouse_pos: bool) {
        self._mouse_pos_delta.x += delta.0;
        self._mouse_pos_delta.y += delta.1;
        if update_mouse_pos {
            self._mouse_pos.x = MouseMoveData::clamp_mouse_pos(self._mouse_pos.x + delta.0, window_size.x);
            self._mouse_pos.y = MouseMoveData::clamp_mouse_pos(self._mouse_pos.y + delta.1, window_size.y);
        }
    }

    pub fn update_mouse_move_f64(&mut self, delta: &(f64, f64), window_size: &Vector2<i32>, update_mouse_pos: bool) {
        let total_x = self._mouse_move_remainder.x + delta.0;
        let total_y = self._mouse_move_remainder.y + delta.1;
        let step_x = total_x.trunc() as i32;
        let step_y = total_y.trunc() as i32;
        self._mouse_move_remainder.x = total_x - step_x as f64;
        self._mouse_move_remainder.y = total_y - step_y as f64;
        if step_x != 0 || step_y != 0 {
            self.update_mouse_move(&(step_x, step_y), window_size, update_mouse_pos);
        }
    }

    pub fn set_mouse_pos(&mut self, pos: &Vector2<i32>, window_size: &Vector2<i32>) {
        self._mouse_pos.x = MouseMoveData::clamp_mouse_pos(pos.x, window_size.x);
        self._mouse_pos.y = MouseMoveData::clamp_mouse_pos(pos.y, window_size.y);
        self._mouse_move_remainder = Vector2::zeros();
    }

    pub fn rescale_mouse_pos(&mut self, old_window_size: &Vector2<i32>, new_window_size: &Vector2<i32>) {
        if new_window_size.x <= 0 || new_window_size.y <= 0 {
            return;
        }
        let scaled_x = if old_window_size.x > 0 {
            (((self._mouse_pos.x as f64 + 0.5) * new_window_size.x as f64) / old_window_size.x as f64).floor() as i32
        } else {
            new_window_size.x / 2
        };
        let scaled_y = if old_window_size.y > 0 {
            (((self._mouse_pos.y as f64 + 0.5) * new_window_size.y as f64) / old_window_size.y as f64).floor() as i32
        } else {
            new_window_size.y / 2
        };
        self._mouse_pos.x = MouseMoveData::clamp_mouse_pos(scaled_x, new_window_size.x);
        self._mouse_pos.y = MouseMoveData::clamp_mouse_pos(scaled_y, new_window_size.y);
        self._mouse_move_remainder = Vector2::zeros();
    }

    pub fn update_scroll_move(&mut self, delta: &(i32, i32)) {
        self._scroll_delta.x += delta.0;
        self._scroll_delta.y += delta.1;
    }

    pub fn begin_touch(&mut self, touch_id: u64, position: &(i32, i32), window_size: &Vector2<i32>) {
        self._primary_touch_id = Some(touch_id);
        self._is_touch_active = true;
        self._touch_pos = Vector2::new(position.0, position.1);
        self._mouse_pos_delta.x = 0;
        self._mouse_pos_delta.y = 0;
        self._mouse_move_remainder = Vector2::zeros();
        self.set_mouse_pos(&self._touch_pos.clone(), window_size);
    }

    pub fn update_touch_move(&mut self, position: &(i32, i32), window_size: &Vector2<i32>) {
        self._mouse_pos_delta.x += position.0 - self._touch_pos.x;
        self._mouse_pos_delta.y += position.1 - self._touch_pos.y;
        self._touch_pos = Vector2::new(position.0, position.1);
        self.set_mouse_pos(&self._touch_pos.clone(), window_size);
    }

    pub fn end_touch(&mut self) {
        self._primary_touch_id = None;
        self._is_touch_active = false;
        self._mouse_pos_delta.x = 0;
        self._mouse_pos_delta.y = 0;
        self._mouse_move_remainder = Vector2::zeros();
    }
}

impl MouseInputData {
    pub fn clear_mouse_input(&mut self) {
        self._btn_l_pressed = false;
        self._btn_m_pressed = false;
        self._btn_r_pressed = false;
        self._btn_l_released = false;
        self._btn_m_released = false;
        self._btn_r_released = false;
    }

    pub fn btn_l_pressed(&mut self, pressed: bool) {
        self._btn_l_pressed = pressed;
        self._btn_l_hold = pressed;
        self._btn_l_released = !pressed;
    }

    pub fn btn_r_pressed(&mut self, pressed: bool) {
        self._btn_r_pressed = pressed;
        self._btn_r_hold = pressed;
        self._btn_r_released = !pressed;
    }

    pub fn btn_m_pressed(&mut self, pressed: bool) {
        self._btn_m_pressed = pressed;
        self._btn_m_hold = pressed;
        self._btn_m_released = !pressed;
    }

    pub fn is_any_button_pressed(&self) -> bool {
        self._btn_l_pressed || self._btn_m_pressed || self._btn_r_pressed
    }

    pub fn is_any_button_hold(&self) -> bool {
        self._btn_l_hold || self._btn_m_hold || self._btn_r_hold
    }
}

impl KeyboardInputData {
    pub fn is_any_key_hold(&self) -> bool {
        false == self._key_hold_map.is_empty()
    }

    pub fn get_key_hold(&self, key: KeyCode) -> bool {
        match self._key_hold_map.get(&key) {
            Some(a) => *a,
            _ => false,
        }
    }

    pub fn set_key_hold(&mut self, key: KeyCode, hold: bool) {
        if hold {
            self._key_hold_map.insert(key, hold);
        } else {
            self._key_hold_map.remove(&key);
        }
    }

    pub fn clear_key_hold(&mut self) {
        self._key_hold_map.clear();
    }

    pub fn is_any_key_pressed(&self) -> bool {
        false == self._key_pressed_map.is_empty()
    }

    pub fn get_key_pressed(&self, key: KeyCode) -> bool {
        match self._key_pressed_map.get(&key) {
            Some(a) => *a,
            _ => false,
        }
    }

    pub fn set_key_pressed(&mut self, key: KeyCode) {
        if false == self.get_key_hold(key) {
            self._key_pressed_map.insert(key, true);
            self.set_key_hold(key, true);
        }
    }

    pub fn clear_key_pressed(&mut self) {
        self._key_pressed_map.clear();
        self._typed_text.clear();
        self._repeated_keys.clear();
    }

    pub fn push_typed_text(&mut self, text: &str) {
        for ch in text.chars() {
            if !ch.is_control() {
                self._typed_text.push(ch);
            }
        }
    }

    pub fn get_typed_text(&self) -> &str {
        self._typed_text.as_str()
    }

    pub fn push_repeated_key(&mut self, key: KeyCode) {
        self._repeated_keys.push(key);
    }

    pub fn get_repeated_keys(&self) -> &[KeyCode] {
        self._repeated_keys.as_slice()
    }

    pub fn is_key_pressed_or_repeated(&self, key: KeyCode) -> bool {
        self.get_key_pressed(key) || self._repeated_keys.contains(&key)
    }

    pub fn get_key_released(&self, key: KeyCode) -> bool {
        match self._key_released_map.get(&key) {
            Some(a) => *a,
            _ => false,
        }
    }

    pub fn set_key_released(&mut self, key: KeyCode) {
        self._key_released_map.insert(key, true);
        self.set_key_hold(key, false);
    }

    pub fn clear_key_released(&mut self) {
        self._key_released_map.clear();
    }
}

// Joystick Input Data
impl JoystickInputData {
    fn open_controller_by_index(subsystem: &GameControllerSubsystem, device_index: u32) -> Option<GameController> {
        if !subsystem.is_game_controller(device_index) {
            log::info!("{} is not a game controller", device_index);
            return None;
        }

        log::info!("Attempting to open controller {}", device_index);
        match subsystem.open(device_index) {
            Ok(controller) => {
                log::info!(
                    "Success: opened \"{}\" (instance_id: {}, mapping: {})",
                    controller.name(),
                    controller.instance_id(),
                    controller.mapping()
                );
                Some(controller)
            }
            Err(e) => {
                log::info!("failed to open controller {}: {:?}", device_index, e);
                None
            }
        }
    }

    fn open_all_available_controllers(
        subsystem: &GameControllerSubsystem,
    ) -> (HashMap<u32, GameController>, Option<u32>) {
        let available_joystick_count = match subsystem.num_joysticks() {
            Ok(count) => count,
            Err(e) => {
                log::warn!("can't enumerate joysticks: {}", e);
                return (HashMap::new(), None);
            }
        };
        log::info!("{} joysticks available", available_joystick_count);
        let mut controllers = HashMap::new();
        let mut active_id = None;
        for id in 0..available_joystick_count {
            if let Some(controller) = Self::open_controller_by_index(subsystem, id) {
                let instance_id = controller.instance_id();
                if active_id.is_none() {
                    active_id = Some(instance_id);
                }
                controllers.insert(instance_id, controller);
            }
        }
        (controllers, active_id)
    }

    pub fn create_joystick_input_data(sdl: &Sdl) -> Box<JoystickInputData> {
        let game_controller_subsystem = match sdl.game_controller() {
            Ok(subsystem) => Some(subsystem),
            Err(e) => {
                log::warn!("failed to initialize SDL game_controller subsystem: {}", e);
                None
            }
        };
        let (controllers, active_id) =
            game_controller_subsystem.as_ref().map(Self::open_all_available_controllers).unwrap_or_default();

        Box::new(JoystickInputData {
            _stick_left_direction: Vector2::zeros(),
            _stick_right_direction: Vector2::zeros(),
            _btn_left_stick: ButtonState::None,
            _btn_right_stick: ButtonState::None,
            _btn_left: ButtonState::None,
            _btn_right: ButtonState::None,
            _btn_up: ButtonState::None,
            _btn_down: ButtonState::None,
            _btn_a: ButtonState::None,
            _btn_b: ButtonState::None,
            _btn_x: ButtonState::None,
            _btn_y: ButtonState::None,
            _btn_left_shoulder: ButtonState::None,
            _btn_left_trigger: ButtonState::None,
            _btn_left_trigger_value: 0,
            _btn_right_shoulder: ButtonState::None,
            _btn_right_trigger: ButtonState::None,
            _btn_right_trigger_value: 0,
            _btn_back: ButtonState::None,
            _btn_start: ButtonState::None,
            _btn_guide: ButtonState::None,
            _is_any_button_pressed: false,
            _is_any_button_hold: false,
            _game_controller_subsystem: game_controller_subsystem,
            _game_controllers: controllers,
            _active_controller_id: active_id,
        })
    }

    #[cfg(test)]
    pub fn new_for_test() -> Self {
        Self {
            _stick_left_direction: Vector2::zeros(),
            _stick_right_direction: Vector2::zeros(),
            _btn_left_stick: ButtonState::None,
            _btn_right_stick: ButtonState::None,
            _btn_left: ButtonState::None,
            _btn_right: ButtonState::None,
            _btn_up: ButtonState::None,
            _btn_down: ButtonState::None,
            _btn_a: ButtonState::None,
            _btn_b: ButtonState::None,
            _btn_x: ButtonState::None,
            _btn_y: ButtonState::None,
            _btn_left_shoulder: ButtonState::None,
            _btn_left_trigger: ButtonState::None,
            _btn_left_trigger_value: 0,
            _btn_right_shoulder: ButtonState::None,
            _btn_right_trigger: ButtonState::None,
            _btn_right_trigger_value: 0,
            _btn_back: ButtonState::None,
            _btn_start: ButtonState::None,
            _btn_guide: ButtonState::None,
            _is_any_button_pressed: false,
            _is_any_button_hold: false,
            _game_controller_subsystem: None,
            _game_controllers: HashMap::new(),
            _active_controller_id: None,
        }
    }

    pub fn clear_all_input_states(&mut self) {
        self._stick_left_direction = Vector2::zeros();
        self._stick_right_direction = Vector2::zeros();
        self._btn_left_stick = ButtonState::None;
        self._btn_right_stick = ButtonState::None;
        self._btn_left = ButtonState::None;
        self._btn_right = ButtonState::None;
        self._btn_up = ButtonState::None;
        self._btn_down = ButtonState::None;
        self._btn_a = ButtonState::None;
        self._btn_b = ButtonState::None;
        self._btn_x = ButtonState::None;
        self._btn_y = ButtonState::None;
        self._btn_left_shoulder = ButtonState::None;
        self._btn_left_trigger = ButtonState::None;
        self._btn_left_trigger_value = 0;
        self._btn_right_shoulder = ButtonState::None;
        self._btn_right_trigger = ButtonState::None;
        self._btn_right_trigger_value = 0;
        self._btn_back = ButtonState::None;
        self._btn_start = ButtonState::None;
        self._btn_guide = ButtonState::None;
        self._is_any_button_pressed = false;
        self._is_any_button_hold = false;
    }

    pub fn is_active_controller(&self, instance_id: u32) -> bool {
        self._active_controller_id == Some(instance_id)
    }

    pub fn activate_controller_on_input(&mut self, instance_id: u32) -> bool {
        if !self._game_controllers.contains_key(&instance_id) {
            return false;
        }
        if self._active_controller_id != Some(instance_id) {
            self.clear_all_input_states();
            self._active_controller_id = Some(instance_id);
        }
        true
    }

    pub fn on_controller_device_added(&mut self, device_index: u32) -> bool {
        let Some(subsystem) = self._game_controller_subsystem.as_ref() else {
            return false;
        };
        let Some(controller) = Self::open_controller_by_index(subsystem, device_index) else {
            return false;
        };
        let instance_id = controller.instance_id();
        if self._game_controllers.contains_key(&instance_id) {
            return false;
        }
        self.clear_all_input_states();
        self._game_controllers.insert(instance_id, controller);
        self._active_controller_id = Some(instance_id);
        true
    }

    pub fn on_controller_device_removed(&mut self, instance_id: u32) -> bool {
        let Some(controller) = self._game_controllers.remove(&instance_id) else {
            return false;
        };
        log::info!(
            "Game controller disconnected: \"{}\" (instance_id: {})",
            controller.name(),
            controller.instance_id()
        );
        if self._active_controller_id == Some(instance_id) {
            self.clear_all_input_states();
            self._active_controller_id = self._game_controllers.keys().next().copied();
        }
        true
    }

    pub fn reset_button_state(button: &mut ButtonState) {
        match button {
            ButtonState::Pressed => *button = ButtonState::Hold,
            ButtonState::Released => *button = ButtonState::None,
            _ => (),
        }
    }

    pub fn update_joystick_button_state(&mut self) {
        JoystickInputData::reset_button_state(&mut self._btn_left_stick);
        JoystickInputData::reset_button_state(&mut self._btn_right_stick);
        JoystickInputData::reset_button_state(&mut self._btn_left);
        JoystickInputData::reset_button_state(&mut self._btn_right);
        JoystickInputData::reset_button_state(&mut self._btn_up);
        JoystickInputData::reset_button_state(&mut self._btn_down);
        JoystickInputData::reset_button_state(&mut self._btn_a);
        JoystickInputData::reset_button_state(&mut self._btn_b);
        JoystickInputData::reset_button_state(&mut self._btn_x);
        JoystickInputData::reset_button_state(&mut self._btn_y);
        JoystickInputData::reset_button_state(&mut self._btn_left_shoulder);
        JoystickInputData::reset_button_state(&mut self._btn_right_shoulder);
        JoystickInputData::reset_button_state(&mut self._btn_left_trigger);
        JoystickInputData::reset_button_state(&mut self._btn_right_trigger);
        JoystickInputData::reset_button_state(&mut self._btn_back);
        JoystickInputData::reset_button_state(&mut self._btn_start);
        JoystickInputData::reset_button_state(&mut self._btn_guide);
        self._is_any_button_pressed = false;

        self._is_any_button_hold = self._btn_left_stick == ButtonState::Hold
            || self._btn_right_stick == ButtonState::Hold
            || self._btn_left == ButtonState::Hold
            || self._btn_right == ButtonState::Hold
            || self._btn_up == ButtonState::Hold
            || self._btn_down == ButtonState::Hold
            || self._btn_a == ButtonState::Hold
            || self._btn_b == ButtonState::Hold
            || self._btn_x == ButtonState::Hold
            || self._btn_y == ButtonState::Hold
            || self._btn_left_shoulder == ButtonState::Hold
            || self._btn_right_shoulder == ButtonState::Hold
            || self._btn_left_trigger == ButtonState::Hold
            || self._btn_right_trigger == ButtonState::Hold
            || self._btn_back == ButtonState::Hold
            || self._btn_start == ButtonState::Hold
            || self._btn_guide == ButtonState::Hold;
    }

    pub fn is_any_button_pressed(&self) -> bool {
        self._is_any_button_pressed
    }

    pub fn is_any_button_hold(&self) -> bool {
        self._is_any_button_hold
    }

    pub fn has_game_controller(&self) -> bool {
        !self._game_controllers.is_empty()
    }

    pub fn set_rumble(&mut self, low_frequency_rumble: u16, high_frequency_rumble: u16, duration_ms: u32) {
        if let Some(active_id) = self._active_controller_id
            && let Some(controller) = self._game_controllers.get_mut(&active_id)
        {
            let _ = controller.set_rumble(low_frequency_rumble, high_frequency_rumble, duration_ms);
        }
    }

    pub fn update_controller_axis_motion(&mut self, axis: Axis, value: i16) {
        if self.has_game_controller() {
            let prev_left_trigger_value = self._btn_left_trigger_value;
            let prev_right_trigger_value = self._btn_right_trigger_value;

            match axis {
                Axis::TriggerLeft => {
                    self._btn_left_trigger_value = (value as u16) * 2; // Trigger axes go from 0 to 32767, so this should be okay
                    self.set_rumble(self._btn_left_trigger_value, self._btn_right_trigger_value, 15000);
                }
                Axis::TriggerRight => {
                    self._btn_right_trigger_value = (value as u16) * 2; // Trigger axes go from 0 to 32767, so this should be okay
                    self.set_rumble(self._btn_left_trigger_value, self._btn_right_trigger_value, 15000);
                }
                Axis::LeftX => {
                    if value < -JOYSTICK_SENSOR_DEAD_ZONE || JOYSTICK_SENSOR_DEAD_ZONE < value {
                        // Axis motion is an absolin the range [-32768, 32767]. Let's simulate a very rough dead zone to ignore spurious events.
                        self._stick_left_direction.x = value.max(-i16::MAX);
                    } else {
                        self._stick_left_direction.x = 0;
                    }
                }
                Axis::LeftY => {
                    if value < -JOYSTICK_SENSOR_DEAD_ZONE || JOYSTICK_SENSOR_DEAD_ZONE < value {
                        self._stick_left_direction.y = value.max(-i16::MAX);
                    } else {
                        self._stick_left_direction.y = 0;
                    }
                }
                Axis::RightX => {
                    if value < -JOYSTICK_SENSOR_DEAD_ZONE || JOYSTICK_SENSOR_DEAD_ZONE < value {
                        self._stick_right_direction.x = value.max(-i16::MAX);
                    } else {
                        self._stick_right_direction.x = 0;
                    }
                }
                Axis::RightY => {
                    if value < -JOYSTICK_SENSOR_DEAD_ZONE || JOYSTICK_SENSOR_DEAD_ZONE < value {
                        self._stick_right_direction.y = value.max(-i16::MAX);
                    } else {
                        self._stick_right_direction.y = 0;
                    }
                }
            }
            //_ => log::info!("unknown axis: {:?}, value: {:?}", axis, value)

            // update trigger buttons
            if prev_left_trigger_value == 0 && self._btn_left_trigger_value != 0 {
                self._btn_left_trigger = ButtonState::Pressed;
            } else if prev_left_trigger_value != 0 && self._btn_left_trigger_value == 0 {
                self._btn_left_trigger = ButtonState::Released;
            }

            if prev_right_trigger_value == 0 && self._btn_right_trigger_value != 0 {
                self._btn_right_trigger = ButtonState::Pressed;
            } else if prev_right_trigger_value != 0 && self._btn_right_trigger_value == 0 {
                self._btn_right_trigger = ButtonState::Released;
            }
        }
    }

    pub fn update_controller_button_state(&mut self, button: Button, button_state: ButtonState) {
        if button_state == ButtonState::Pressed {
            self._is_any_button_pressed = true;
        }

        match button {
            Button::A => self._btn_a = button_state,
            Button::B => self._btn_b = button_state,
            Button::X => self._btn_x = button_state,
            Button::Y => self._btn_y = button_state,
            Button::Back => self._btn_back = button_state,
            Button::Guide => self._btn_guide = button_state,
            Button::Start => self._btn_start = button_state,
            Button::LeftStick => self._btn_left_stick = button_state,
            Button::RightStick => self._btn_right_stick = button_state,
            Button::LeftShoulder => self._btn_left_shoulder = button_state,
            Button::RightShoulder => self._btn_right_shoulder = button_state,
            Button::DPadUp => self._btn_up = button_state,
            Button::DPadDown => self._btn_down = button_state,
            Button::DPadLeft => self._btn_left = button_state,
            Button::DPadRight => self._btn_right = button_state,
            _ => log::debug!("unknown button: {:?}", button),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_mouse_move_rescale_and_clamp() {
        let mut mouse = create_mouse_move_data(960, 540);
        mouse.rescale_mouse_pos(&Vector2::new(1920, 1080), &Vector2::new(1280, 720));
        assert_eq!(mouse._mouse_pos, Vector2::new(640, 360));

        // Near bottom-right edge must clamp safely inside new bounds
        mouse.set_mouse_pos(&Vector2::new(1919, 1079), &Vector2::new(1920, 1080));
        mouse.rescale_mouse_pos(&Vector2::new(1920, 1080), &Vector2::new(1280, 720));
        assert_eq!(mouse._mouse_pos, Vector2::new(1279, 719));
    }

    #[test]
    fn test_subpixel_mouse_motion_accumulation() {
        let mut mouse = create_mouse_move_data(100, 100);
        let window_size = Vector2::new(800, 600);
        mouse.update_mouse_move_f64(&(0.4, -0.4), &window_size, true);
        assert_eq!(mouse._mouse_pos, Vector2::new(100, 100));
        assert_eq!(mouse._mouse_pos_delta, Vector2::new(0, 0));

        mouse.update_mouse_move_f64(&(0.4, -0.4), &window_size, true);
        assert_eq!(mouse._mouse_pos, Vector2::new(100, 100));

        mouse.update_mouse_move_f64(&(0.4, -0.4), &window_size, true);
        assert_eq!(mouse._mouse_pos, Vector2::new(101, 99));
        assert_eq!(mouse._mouse_pos_delta, Vector2::new(1, -1));
    }

    #[test]
    fn test_joystick_clear_and_disconnect_safety() {
        let mut joystick = JoystickInputData {
            _stick_left_direction: Vector2::new(12000, -15000),
            _stick_right_direction: Vector2::new(8000, 9000),
            _btn_left_stick: ButtonState::Hold,
            _btn_right_stick: ButtonState::Pressed,
            _btn_left: ButtonState::Hold,
            _btn_right: ButtonState::None,
            _btn_up: ButtonState::None,
            _btn_down: ButtonState::None,
            _btn_a: ButtonState::Hold,
            _btn_b: ButtonState::Pressed,
            _btn_x: ButtonState::Hold,
            _btn_y: ButtonState::None,
            _btn_left_shoulder: ButtonState::Hold,
            _btn_left_trigger: ButtonState::Hold,
            _btn_left_trigger_value: 20000,
            _btn_right_shoulder: ButtonState::None,
            _btn_right_trigger: ButtonState::Hold,
            _btn_right_trigger_value: 30000,
            _btn_back: ButtonState::None,
            _btn_start: ButtonState::None,
            _btn_guide: ButtonState::None,
            _is_any_button_pressed: true,
            _is_any_button_hold: true,
            _game_controller_subsystem: None,
            _game_controllers: HashMap::new(),
            _active_controller_id: None,
        };

        // Must not panic when no controller is attached
        joystick.set_rumble(1000, 1000, 100);
        assert!(!joystick.is_active_controller(0));
        assert!(!joystick.activate_controller_on_input(0));
        assert!(!joystick.on_controller_device_added(0));
        assert!(!joystick.on_controller_device_removed(0));

        joystick.clear_all_input_states();
        assert_eq!(joystick._stick_left_direction, Vector2::zeros());
        assert_eq!(joystick._stick_right_direction, Vector2::zeros());
        assert_eq!(joystick._btn_a, ButtonState::None);
        assert_eq!(joystick._btn_b, ButtonState::None);
        assert_eq!(joystick._btn_x, ButtonState::None);
        assert_eq!(joystick._btn_left_trigger_value, 0);
        assert_eq!(joystick._btn_right_trigger_value, 0);
        assert!(!joystick._is_any_button_pressed);
        assert!(!joystick._is_any_button_hold);
    }
}
