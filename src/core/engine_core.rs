use std::sync::atomic::{AtomicU64, Ordering};
use std::time;

use log;
use nalgebra::Vector2;
use sdl2::Sdl;
use sdl2::event;
use winit::application::ApplicationHandler;
use winit::dpi;
use winit::event::{
    DeviceEvent, DeviceId, ElementState, MouseButton, MouseScrollDelta, StartCause, Touch, TouchPhase, WindowEvent,
};
use winit::event_loop::{ActiveEventLoop, ControlFlow, EventLoop};
use winit::keyboard::{KeyCode, PhysicalKey};
use winit::monitor::{MonitorHandle, VideoModeHandle};
use winit::platform::run_on_demand::EventLoopExtRunOnDemand;
use winit::raw_window_handle::{HasDisplayHandle, RawDisplayHandle};
use winit::window::{CursorGrabMode, Fullscreen, Window, WindowAttributes, WindowId};

use crate::audio::audio_manager::AudioManager;
use crate::constants;
use crate::core::engine_service_locator;
use crate::core::engine_service_locator::get_scene_manager_mut;
use crate::core::input::{self, ButtonState};
use crate::effect::effect_manager::EffectManager;
use crate::renderer::renderer_context::RendererContext;
use crate::renderer::renderer_data::RenderOption;
use crate::resource::resource::{CallbackLoadRenderPassCreateInfo, EngineResources, MinimalStartupConfig};
use crate::scene::debug_line::DebugLineManager;
use crate::scene::font::FontManager;
use crate::scene::scene_manager::SceneManager;
use crate::scene::ui::UIManager;
use crate::utilities::scope_profiler::{
    TIME_PROFILER, cpu_profile_scope, cpu_profiler_begin_frame, cpu_profiler_end_frame, cpu_profiler_format_report,
};
use crate::utilities::system::{ptr_as_mut, ptr_as_ref};

use serde::{Deserialize, Serialize};
use strum_macros::{Display, EnumCount, EnumIter, FromRepr};

static CURRENT_FRAME: AtomicU64 = AtomicU64::new(0);

pub fn get_current_frame() -> u64 {
    CURRENT_FRAME.load(Ordering::Relaxed)
}

pub fn set_current_frame(frame: u64) {
    CURRENT_FRAME.store(frame, Ordering::Relaxed);
}

const DEFAULT_FALLBACK_WIDTH: u32 = 1920;
const DEFAULT_FALLBACK_HEIGHT: u32 = 1080;

fn is_wayland_window(window: &Window) -> bool {
    window.display_handle().map(|handle| matches!(handle.as_raw(), RawDisplayHandle::Wayland(_))).unwrap_or(false)
}

fn is_wayland_event_loop(event_loop: &ActiveEventLoop) -> bool {
    event_loop.display_handle().map(|handle| matches!(handle.as_raw(), RawDisplayHandle::Wayland(_))).unwrap_or(false)
}

fn dedup_monitors<I: IntoIterator<Item = MonitorHandle>>(iter: I) -> Vec<MonitorHandle> {
    let mut monitors: Vec<MonitorHandle> = Vec::new();
    for monitor in iter {
        let is_duplicate = monitors.iter().any(|existing| {
            existing == &monitor
                || (existing.name().is_some()
                    && existing.name() == monitor.name()
                    && existing.position() == monitor.position()
                    && existing.size() == monitor.size())
        });
        if !is_duplicate {
            monitors.push(monitor);
        }
    }
    monitors
}

fn find_best_video_mode(
    monitor: &MonitorHandle,
    desired_size: Option<dpi::PhysicalSize<u32>>,
) -> Option<VideoModeHandle> {
    let monitor_refresh = monitor.refresh_rate_millihertz();
    if let Some(target_size) = desired_size {
        if let Some(refresh_hz) = monitor_refresh {
            if let Some(exact) =
                monitor.video_modes().find(|vm| vm.size() == target_size && vm.refresh_rate_millihertz() == refresh_hz)
            {
                return Some(exact);
            }
        }
        if let Some(best_for_size) = monitor
            .video_modes()
            .filter(|vm| vm.size() == target_size)
            .max_by_key(|vm| (vm.refresh_rate_millihertz(), vm.bit_depth()))
        {
            return Some(best_for_size);
        }
    }

    let native_size = monitor.size();
    if let Some(refresh_hz) = monitor_refresh {
        if let Some(native_exact) =
            monitor.video_modes().find(|vm| vm.size() == native_size && vm.refresh_rate_millihertz() == refresh_hz)
        {
            return Some(native_exact);
        }
    }

    monitor
        .video_modes()
        .filter(|vm| vm.size() == native_size)
        .max_by_key(|vm| (vm.refresh_rate_millihertz(), vm.bit_depth()))
        .or_else(|| monitor.video_modes().next())
}

fn compute_centered_window_pos(monitor: &MonitorHandle, resolution: Vector2<u32>) -> dpi::PhysicalPosition<i32> {
    let mon_pos = monitor.position();
    let mon_size = monitor.size();
    if mon_size.width == 0 || mon_size.height == 0 {
        return mon_pos;
    }
    let win_w = resolution.x.min(mon_size.width) as i32;
    let win_h = resolution.y.min(mon_size.height) as i32;
    let offset_x = (mon_size.width as i32 - win_w).max(0) / 2;
    let offset_y = (mon_size.height as i32 - win_h).max(0) / 2;
    dpi::PhysicalPosition::new(mon_pos.x + offset_x, mon_pos.y + offset_y)
}

fn apply_window_cursor_grab(window: &Window, is_grab_mode: bool) {
    if is_grab_mode {
        // Reset cached grab state first so X11/Wayland re-grabs reliably after fullscreen/monitor transitions.
        let _ = window.set_cursor_grab(CursorGrabMode::None);
        if window.set_cursor_grab(CursorGrabMode::Locked).is_err() {
            let _ = window.set_cursor_grab(CursorGrabMode::Confined);
        }
        window.set_cursor_visible(false);
    } else {
        let _ = window.set_cursor_grab(CursorGrabMode::None);
        window.set_cursor_visible(true);
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Serialize, Deserialize, Display, EnumCount, EnumIter, FromRepr)]
pub enum WindowMode {
    WindowMode,
    FullScreenExclusiveMode,
    FullScreenBorderlessMode,
}

impl WindowMode {
    pub fn display_name(&self) -> &'static str {
        match self {
            WindowMode::WindowMode => "Windowed",
            WindowMode::FullScreenExclusiveMode => "Full Screen (Exclusive)",
            WindowMode::FullScreenBorderlessMode => "Full Screen (Borderless)",
        }
    }
}

const STANDARD_REFRESH_RATES: [f64; 8] = [30.0, 60.0, 75.0, 90.0, 120.0, 144.0, 165.0, 240.0];
const SNAP_THRESHOLD_FPS: f64 = 2.0;
const DEADBAND_THRESHOLD_FPS: f64 = 0.5;

fn snap_to_standard_refresh_rate(fps: f64) -> f64 {
    for &rate in &STANDARD_REFRESH_RATES {
        if (fps - rate).abs() <= SNAP_THRESHOLD_FPS {
            return rate;
        }
    }
    fps
}

#[derive(Debug, Clone)]
pub struct TimeData {
    pub _time_instance: time::Instant,
    pub _last_time_instance: time::Instant,
    pub _current_time: f64,
    pub _acc_frame_time: f64,
    pub _real_acc_frame_time: f64,
    pub _acc_render_time: f64,
    pub _acc_present_time: f64,
    pub _acc_frame_count: i32,
    pub _average_frame_time: f64,
    pub _average_fps: f64,
    pub _target_fps: f64,
    pub _average_render_time: f64,
    pub _average_present_time: f64,
    pub _elapsed_frame: u64,
    pub _elapsed_time_prev: f64,
    pub _elapsed_time: f64,
    pub _delta_time: f64,
    pub _delta_time_with_scale: f64,
    pub _fixed_delta_time: f64,
    pub _fixed_time_accumulator: f64,
    pub _fixed_interpolation_alpha: f64,
    pub _max_fixed_steps_per_frame: u32,
    pub _fixed_step_count_this_frame: u32,
    pub _elapsed_fixed_steps: u64,
}

pub fn create_time_data() -> TimeData {
    let time_instance = time::Instant::now();
    let current_time = time_instance.elapsed().as_secs_f64();
    TimeData {
        _time_instance: time_instance,
        _last_time_instance: time_instance,
        _current_time: current_time,
        _acc_frame_time: 0.0,
        _real_acc_frame_time: 0.0,
        _acc_render_time: 0.0,
        _acc_present_time: 0.0,
        _acc_frame_count: 0,
        _average_frame_time: 0.0,
        _average_fps: 0.0,
        _target_fps: 60.0,
        _average_render_time: 0.0,
        _average_present_time: 0.0,
        _elapsed_frame: 0,
        _elapsed_time_prev: 0.0,
        _elapsed_time: 0.0,
        _delta_time: 0.0,
        _delta_time_with_scale: 0.0,
        _fixed_delta_time: constants::DEFAULT_FIXED_TIMESTEP,
        _fixed_time_accumulator: 0.0,
        _fixed_interpolation_alpha: 0.0,
        _max_fixed_steps_per_frame: constants::DEFAULT_MAX_FIXED_STEPS_PER_FRAME,
        _fixed_step_count_this_frame: 0,
        _elapsed_fixed_steps: 0,
    }
}

impl TimeData {
    pub fn reset_time_data(&mut self) {
        let now = time::Instant::now();
        self._last_time_instance = now;
        self._real_acc_frame_time = 0.0;
        self._acc_frame_time = 0.0;
        self._acc_frame_count = 0;
        self._acc_render_time = 0.0;
        self._acc_present_time = 0.0;
        self._fixed_time_accumulator = 0.0;
        self._fixed_interpolation_alpha = 0.0;
        self._fixed_step_count_this_frame = 0;
    }

    pub fn set_fixed_delta_time(&mut self, fixed_delta_time: f64) {
        if fixed_delta_time > 0.0 && fixed_delta_time.is_finite() {
            self._fixed_delta_time = fixed_delta_time;
        }
    }

    pub fn get_fixed_delta_time(&self) -> f64 {
        self._fixed_delta_time
    }

    pub fn set_max_fixed_steps_per_frame(&mut self, max_steps: u32) {
        self._max_fixed_steps_per_frame = max_steps.max(1);
    }

    pub fn get_fixed_interpolation_alpha(&self) -> f64 {
        self._fixed_interpolation_alpha
    }

    pub fn accumulate_fixed_time(&mut self, delta_time: f64) -> u32 {
        let fixed_dt = if self._fixed_delta_time > 0.0 {
            self._fixed_delta_time
        } else {
            constants::DEFAULT_FIXED_TIMESTEP
        };
        let max_steps = self._max_fixed_steps_per_frame.max(1);

        if delta_time > 0.0 && delta_time.is_finite() {
            self._fixed_time_accumulator += delta_time;
        }

        let mut steps: u32 = 0;
        while self._fixed_time_accumulator >= fixed_dt && steps < max_steps {
            self._fixed_time_accumulator -= fixed_dt;
            steps += 1;
            self._elapsed_fixed_steps += 1;
        }

        // Prevent spiral of death if frame time persistently exceeds max_steps * fixed_dt.
        if steps == max_steps && self._fixed_time_accumulator >= fixed_dt {
            self._fixed_time_accumulator = self._fixed_time_accumulator.min(fixed_dt);
        }

        self._fixed_step_count_this_frame = steps;
        self._fixed_interpolation_alpha = (self._fixed_time_accumulator / fixed_dt).clamp(0.0, 1.0);
        steps
    }

    pub fn update_time_data(&mut self, delta_time_scale: f64, monitor_refresh_rate: Option<f64>) {
        let now = time::Instant::now();
        let mut delta_duration = now.saturating_duration_since(self._last_time_instance);
        let mut delta_time = delta_duration.as_secs_f64();

        let (explicit_target, ignore_monitor_refresh, enable_dynamic_fps) = {
            let cfg = constants::get_engine_config();
            (
                cfg._target_frame_rate,
                cfg._ignore_monitor_refresh_rate,
                cfg._enable_dynamic_target_fps,
            )
        };
        let max_target_fps: f64 = if explicit_target > 0 {
            explicit_target as f64
        } else if !ignore_monitor_refresh && monitor_refresh_rate.is_some() {
            monitor_refresh_rate.unwrap().clamp(30.0, 240.0)
        } else {
            240.0
        };

        let dynamic_target_fps: f64 = if enable_dynamic_fps {
            self._target_fps.min(max_target_fps)
        } else if explicit_target > 0 {
            explicit_target as f64
        } else {
            0.0
        };

        let real_acc_frame_time = self._real_acc_frame_time + delta_time;

        if dynamic_target_fps > 0.0 {
            let target_frame_duration = std::time::Duration::from_secs_f64(1.0 / dynamic_target_fps);
            if delta_duration < target_frame_duration {
                let sleep_duration = target_frame_duration - delta_duration;
                if sleep_duration.as_micros() > 2000 {
                    std::thread::sleep(sleep_duration.saturating_sub(std::time::Duration::from_micros(1500)));
                }
                while self._last_time_instance.elapsed() < target_frame_duration {
                    std::hint::spin_loop();
                }
                let after_sleep = time::Instant::now();
                delta_duration = after_sleep.saturating_duration_since(self._last_time_instance);
                delta_time = delta_duration.as_secs_f64();
            }
        }
        self._elapsed_time_prev = self._elapsed_time;
        let elapsed_time = self._elapsed_time + delta_time;
        let acc_frame_time = self._acc_frame_time + delta_time;
        let acc_frame_count = self._acc_frame_count + 1;
        self._elapsed_frame += 1;
        set_current_frame(self._elapsed_frame);

        if 1.0 < acc_frame_time {
            let average_frame_time = acc_frame_time / (acc_frame_count as f64) * 1000.0;
            let average_fps = 1000.0 / average_frame_time;

            let real_average_frame_time = if acc_frame_count > 0 {
                (real_acc_frame_time / (acc_frame_count as f64)) * 1000.0
            } else {
                0.0
            };
            let real_average_fps = if real_average_frame_time > 0.0 {
                1000.0 / real_average_frame_time
            } else {
                max_target_fps
            };

            let average_render_time = self._acc_render_time / (acc_frame_count as f64) * 1000.0;
            let average_present_time = self._acc_present_time / (acc_frame_count as f64) * 1000.0;

            let raw_candidate_fps = if dynamic_target_fps > 0.0 {
                let target_frame_time_ms = 1000.0 / self._target_fps;
                if real_average_frame_time < target_frame_time_ms * 0.85 {
                    real_average_fps.min(max_target_fps)
                } else if real_average_frame_time > target_frame_time_ms * 0.98
                    || average_fps < self._target_fps - SNAP_THRESHOLD_FPS
                {
                    real_average_fps.min(average_fps).clamp(10.0, max_target_fps)
                } else {
                    self._target_fps
                }
            } else {
                average_fps.clamp(10.0, max_target_fps)
            };

            let snapped_fps = snap_to_standard_refresh_rate(raw_candidate_fps).min(max_target_fps);

            if self._elapsed_frame == acc_frame_count as u64 {
                self._target_fps = snapped_fps;
            } else if (snapped_fps - self._target_fps).abs() > DEADBAND_THRESHOLD_FPS {
                let is_standard = (snapped_fps - raw_candidate_fps).abs() > 0.0;
                let alpha = if snapped_fps > self._target_fps {
                    0.6
                } else if is_standard {
                    0.5
                } else {
                    0.3
                };
                let smoothed_fps = self._target_fps * (1.0 - alpha) + snapped_fps * alpha;
                self._target_fps = snap_to_standard_refresh_rate(smoothed_fps).clamp(10.0, max_target_fps);
            }

            self._real_acc_frame_time = 0.0;
            self._acc_frame_time = 0.0;
            self._acc_frame_count = 0;
            self._average_frame_time = average_frame_time;
            self._average_fps = average_fps;
            self._average_render_time = average_render_time;
            self._acc_render_time = 0.0;
            self._average_present_time = average_present_time;
            self._acc_present_time = 0.0;

            // debug text
            // log::info!("{}", format!("{:.2}fps / {:.3}ms", self._average_fps, self._average_frame_time));
        } else {
            self._real_acc_frame_time = real_acc_frame_time;
            self._acc_frame_time = acc_frame_time;
            self._acc_frame_count = acc_frame_count;
        }

        let now_end = time::Instant::now();
        self._last_time_instance = now_end;
        self._current_time = now_end.saturating_duration_since(self._time_instance).as_secs_f64();
        self._elapsed_time = elapsed_time;
        self._delta_time = delta_time;
        // prevent lower fps.
        self._delta_time_with_scale = 0.1f64.min(delta_time) * delta_time_scale;
    }

    pub fn get_current_time(&self) -> f64 {
        self._time_instance.elapsed().as_secs_f64()
    }
}

pub trait ApplicationBase<'a> {
    fn initialize_application(&'a mut self, window_size: &Vector2<i32>);
    fn will_terminate_application(&self) -> bool;
    fn terminate_application(&mut self);
    fn get_render_pass_create_info_callback(&self) -> *const CallbackLoadRenderPassCreateInfo;
    fn get_minimal_startup_config(&self) -> Option<MinimalStartupConfig> {
        None
    }
    fn is_visible_cursor(&self) -> bool;
    fn focused(&mut self, focused: bool);
    fn update_event(&mut self);
    fn fixed_update_application(&mut self, _fixed_delta_time: f64) {}
    fn update_application(&mut self, delta_time: f64);
}

pub struct EngineCore<'a> {
    pub _window: *const Window,
    pub _window_size: Vector2<i32>,
    pub _is_grab_mode: bool,
    pub _is_grab_mode_backup: bool,
    pub _time_data: TimeData,
    pub _camera_move_speed: f32,
    pub _is_keyboard_input_mode: bool,
    pub _keyboard_input_data: Box<input::KeyboardInputData>,
    pub _mouse_move_data: Box<input::MouseMoveData>,
    pub _mouse_input_data: Box<input::MouseInputData>,
    pub _joystick_input_data: Box<input::JoystickInputData>,
    pub _audio_manager: Box<AudioManager>,
    pub _effect_manager: Box<EffectManager<'a>>,
    pub _debug_line_manager: Box<DebugLineManager>,
    pub _font_manager: Box<FontManager>,
    pub _renderer_context: Box<RendererContext<'a>>,
    pub _ui_manager: Box<UIManager<'a>>,
    pub _scene_manager: Box<SceneManager<'a>>,
    pub _engine_resources: Box<EngineResources<'a>>,
    pub _application: *const dyn ApplicationBase<'a>,
    pub _window_mode: WindowMode,
    pub _monitor_index: Option<usize>,
    pub _resolution: Vector2<u32>,
    pub _pending_window_size: Option<dpi::PhysicalSize<u32>>,
    pub _is_minimized: bool,
    pub _is_terminated: bool,
}

impl<'a> EngineCore<'a> {
    pub fn get_application(&self) -> &dyn ApplicationBase<'a> {
        ptr_as_ref(self._application)
    }
    pub fn get_application_mut(&self) -> &mut dyn ApplicationBase<'a> {
        ptr_as_mut(self._application)
    }
    pub fn get_window(&self) -> &Window {
        ptr_as_ref(self._window)
    }
    pub fn get_window_mode(&self) -> WindowMode {
        self._window_mode
    }
    pub fn get_monitor_index(&self) -> Option<usize> {
        self._monitor_index
    }
    pub fn get_resolution(&self) -> Vector2<u32> {
        self._resolution
    }
    pub fn get_current_monitor_refresh_rate(&self) -> Option<f64> {
        let window = self.get_window();
        let monitor = window.current_monitor().or_else(|| window.primary_monitor())?;
        monitor.refresh_rate_millihertz().map(|mhz| (mhz as f64) / 1000.0)
    }
    pub fn set_window_mode(&mut self, window_mode: WindowMode) {
        self.set_display_options(window_mode, self._monitor_index, self._resolution);
    }
    pub fn set_monitor_index(&mut self, monitor_index: Option<usize>) {
        self.set_display_options(self._window_mode, monitor_index, self._resolution);
    }
    pub fn set_resolution(&mut self, resolution: Vector2<u32>) {
        self.set_display_options(self._window_mode, self._monitor_index, resolution);
    }
    pub fn set_display_options(
        &mut self,
        window_mode: WindowMode,
        monitor_index: Option<usize>,
        resolution: Vector2<u32>,
    ) {
        let mode_changed = self._window_mode != window_mode;
        let monitor_changed = self._monitor_index != monitor_index;
        let resolution_changed = self._resolution != resolution;
        if !mode_changed && !monitor_changed && !resolution_changed {
            return;
        }

        self._window_mode = window_mode;
        self._monitor_index = monitor_index;
        self._resolution = resolution;
        self._time_data.reset_time_data();

        let target_size = dpi::PhysicalSize::new(resolution.x.max(1), resolution.y.max(1));

        match window_mode {
            WindowMode::WindowMode => {
                let was_fullscreen = mode_changed || self.get_window().fullscreen().is_some();
                if was_fullscreen {
                    let window = self.get_window();
                    window.set_fullscreen(None);
                    window.set_decorations(true);
                }

                if monitor_changed || mode_changed {
                    if let Some(monitor) = self.get_target_monitor(monitor_index) {
                        let centered_pos = compute_centered_window_pos(&monitor, resolution);
                        self.get_window().set_outer_position(dpi::Position::Physical(centered_pos));
                    }
                }

                if mode_changed || resolution_changed {
                    let returned_size = self.get_window().request_inner_size(dpi::Size::Physical(target_size));
                    if self.get_window().fullscreen().is_some() {
                        // Wayland defers exiting fullscreen until the compositor configure arrives.
                        self._pending_window_size = Some(target_size);
                    } else if let Some(actual_size) = returned_size {
                        self._pending_window_size = None;
                        if actual_size.width > 0 && actual_size.height > 0 {
                            self.resized_window(actual_size);
                        }
                    } else if was_fullscreen {
                        self._pending_window_size = Some(target_size);
                    } else {
                        self._pending_window_size = None;
                    }
                }
            }
            WindowMode::FullScreenExclusiveMode => {
                self._pending_window_size = None;
                if mode_changed || monitor_changed || self.get_window().fullscreen().is_none() {
                    let target_monitor = self
                        .get_target_monitor(monitor_index)
                        .or_else(|| self.get_window().current_monitor())
                        .or_else(|| self.get_window().primary_monitor());
                    if let Some(mon) = target_monitor {
                        let window = self.get_window();
                        if !is_wayland_window(window) {
                            if let Some(vm) = find_best_video_mode(&mon, None) {
                                window.set_fullscreen(Some(Fullscreen::Exclusive(vm)));
                            } else {
                                window.set_fullscreen(Some(Fullscreen::Borderless(Some(mon))));
                            }
                        } else {
                            // Wayland ignores Fullscreen::Exclusive; fallback to Borderless on the selected monitor.
                            window.set_fullscreen(Some(Fullscreen::Borderless(Some(mon))));
                        }
                    }
                }
            }
            WindowMode::FullScreenBorderlessMode => {
                self._pending_window_size = None;
                if mode_changed || monitor_changed || self.get_window().fullscreen().is_none() {
                    let target_monitor = self
                        .get_target_monitor(monitor_index)
                        .or_else(|| self.get_window().current_monitor())
                        .or_else(|| self.get_window().primary_monitor());
                    self.get_window().set_fullscreen(Some(Fullscreen::Borderless(target_monitor)));
                }
            }
        }

        if self._is_grab_mode {
            apply_window_cursor_grab(self.get_window(), true);
        }
    }
    pub fn center_mouse_pos(&mut self) {
        let center_x = self._window_size.x / 2;
        let center_y = self._window_size.y / 2;
        let window = self.get_window();
        if !self._is_grab_mode || is_wayland_window(window) {
            let position = dpi::PhysicalPosition::new(center_x, center_y);
            let _ = window.set_cursor_position(dpi::Position::Physical(position));
        }
        let window_size = self._window_size.clone();
        self._mouse_move_data.set_mouse_pos(&Vector2::new(center_x, center_y), &window_size);
        self._mouse_move_data._mouse_pos_delta = Vector2::zeros();
    }
    pub fn get_available_monitors(&self) -> Vec<MonitorHandle> {
        dedup_monitors(self.get_window().available_monitors())
    }
    pub fn get_primary_monitor(&self) -> Option<MonitorHandle> {
        let window = self.get_window();
        let available_monitors: Vec<MonitorHandle> = dedup_monitors(window.available_monitors());
        window
            .primary_monitor()
            .or_else(|| {
                available_monitors
                    .iter()
                    .find(|monitor| monitor.position().x == 0 && monitor.position().y == 0)
                    .cloned()
            })
            .or_else(|| available_monitors.into_iter().next())
    }
    pub fn get_primary_monitor_index(&self) -> usize {
        let monitors: Vec<MonitorHandle> = self.get_available_monitors();
        if let Some(primary) = self.get_primary_monitor() {
            monitors.iter().position(|m| m.name() == primary.name() && m.position() == primary.position()).unwrap_or(0)
        } else {
            0
        }
    }
    pub fn get_target_monitor(&self, monitor_index: Option<usize>) -> Option<MonitorHandle> {
        let monitors: Vec<MonitorHandle> = self.get_available_monitors();
        if let Some(index) = monitor_index {
            monitors.get(index).cloned().or_else(|| self.get_primary_monitor())
        } else {
            self.get_primary_monitor()
        }
    }
    pub fn get_monitor_names(&self) -> Vec<String> {
        let monitors: Vec<MonitorHandle> = self.get_available_monitors();
        let primary = self.get_primary_monitor();
        if monitors.is_empty() {
            vec!["Primary Monitor".to_string()]
        } else {
            monitors
                .iter()
                .enumerate()
                .map(|(i, m)| {
                    let size = m.size();
                    let is_primary =
                        primary.as_ref().map(|p| p.name() == m.name() && p.position() == m.position()).unwrap_or(false);
                    let primary_tag = if is_primary { " (Primary)" } else { "" };
                    if let Some(name) = m.name() {
                        format!("{}: {}{} ({}x{})", i, name, primary_tag, size.width, size.height)
                    } else {
                        format!("Monitor {}{} ({}x{})", i, primary_tag, size.width, size.height)
                    }
                })
                .collect()
        }
    }
    pub fn get_available_resolutions(&self, monitor_index: Option<usize>) -> Vec<Vector2<u32>> {
        let mut resolutions = Vec::new();
        let mut monitor_size = None;

        if let Some(monitor) = self.get_target_monitor(monitor_index) {
            let s = monitor.size();
            if s.width > 0 && s.height > 0 {
                monitor_size = Some(s);
                let native = Vector2::new(s.width, s.height);
                if !resolutions.contains(&native) {
                    resolutions.push(native);
                }
            }
            for vm in monitor.video_modes() {
                let vm_size = vm.size();
                let res = Vector2::new(vm_size.width, vm_size.height);
                if !resolutions.contains(&res) {
                    resolutions.push(res);
                }
            }
        }

        let common_resolutions = [
            Vector2::new(3840, 2160),
            Vector2::new(2560, 1440),
            Vector2::new(1920, 1080),
            Vector2::new(1600, 900),
            Vector2::new(1366, 768),
            Vector2::new(1280, 720),
            Vector2::new(1024, 768),
        ];

        for &res in &common_resolutions {
            let fits_monitor = monitor_size.map(|s| res.x <= s.width && res.y <= s.height).unwrap_or(true);
            if fits_monitor && !resolutions.contains(&res) {
                resolutions.push(res);
            }
        }

        if resolutions.is_empty() {
            resolutions.extend_from_slice(&common_resolutions);
        }

        resolutions.sort_by(|a, b| (b.x * b.y).cmp(&(a.x * a.y)));
        resolutions.dedup();
        resolutions
    }
    pub fn create_application(
        app_name: &str,
        app_version: u32,
        window: &Window,
        window_mode: WindowMode,
        initial_monitor_index: Option<usize>,
        initial_window_size: Option<Vector2<u32>>,
        sdl: &Sdl,
        application: *const dyn ApplicationBase<'a>,
    ) -> Box<EngineCore<'a>> {
        let inner_size = window.inner_size();
        let fallback_resolution =
            initial_window_size.unwrap_or_else(|| Vector2::new(DEFAULT_FALLBACK_WIDTH, DEFAULT_FALLBACK_HEIGHT));
        let window_size: Vector2<i32> = if inner_size.width > 0 && inner_size.height > 0 {
            Vector2::new(inner_size.width as i32, inner_size.height as i32)
        } else {
            Vector2::new(fallback_resolution.x.max(1) as i32, fallback_resolution.y.max(1) as i32)
        };
        let initial_resolution =
            initial_window_size.unwrap_or_else(|| Vector2::new(window_size.x as u32, window_size.y as u32));

        // create managers
        let startup_timer = std::time::Instant::now();
        let step_timer = std::time::Instant::now();
        let callback_load_render_pass_create_info: *const CallbackLoadRenderPassCreateInfo =
            ptr_as_ref(application).get_render_pass_create_info_callback();
        let engine_resources = EngineResources::create_engine_resources(callback_load_render_pass_create_info);
        log::info!(
            "[StartupTimer] EngineResources::create_engine_resources: {:.2}ms",
            step_timer.elapsed().as_secs_f64() * 1000.0
        );
        let debug_line_manager = DebugLineManager::create_debug_line_manager();
        let font_manager = FontManager::create_font_manager();
        let ui_manager = UIManager::create_ui_manager();
        let step_timer = std::time::Instant::now();
        let renderer_context = RendererContext::create_renderer_context(app_name, app_version, &window_size, window);
        log::info!(
            "[StartupTimer] RendererContext::create_renderer_context: {:.2}ms",
            step_timer.elapsed().as_secs_f64() * 1000.0
        );
        let effect_manager = EffectManager::create_effect_manager();
        let audio_manager = AudioManager::create_audio_manager(&sdl);
        let scene_manager = SceneManager::create_scene_manager();
        let keyboard_input_data = input::create_keyboard_input_data();
        let mouse_move_data = input::create_mouse_move_data(&window_size.x / 2, &window_size.y / 2);
        let mouse_input_data = input::create_mouse_input_data();
        let joystick_input_data = input::JoystickInputData::create_joystick_input_data(sdl);
        let mut engine_core = Box::new(EngineCore {
            _window: window,
            _window_size: window_size.into(),
            _is_grab_mode: false,
            _is_grab_mode_backup: false,
            _time_data: create_time_data(),
            _camera_move_speed: 1.0,
            _is_keyboard_input_mode: true,
            _keyboard_input_data: keyboard_input_data,
            _mouse_move_data: mouse_move_data,
            _mouse_input_data: mouse_input_data,
            _joystick_input_data: joystick_input_data,
            _audio_manager: audio_manager,
            _debug_line_manager: debug_line_manager,
            _font_manager: font_manager,
            _ui_manager: ui_manager,
            _renderer_context: renderer_context,
            _effect_manager: effect_manager,
            _scene_manager: scene_manager,
            _engine_resources: engine_resources,
            _application: application,
            _window_mode: window_mode,
            _monitor_index: initial_monitor_index,
            _resolution: initial_resolution,
            _pending_window_size: None,
            _is_minimized: false,
            _is_terminated: false,
        });

        // register engine service locator
        engine_service_locator::set_engine_core(engine_core.as_ref() as *const EngineCore);

        let step_timer = std::time::Instant::now();
        engine_core._renderer_context.initialize_renderer_context(engine_core._effect_manager.as_ref());
        log::info!(
            "[StartupTimer] RendererContext::initialize_renderer_context: {:.2}ms",
            step_timer.elapsed().as_secs_f64() * 1000.0
        );

        let step_timer = std::time::Instant::now();
        let minimal_startup_config = ptr_as_ref(application).get_minimal_startup_config();
        if let Some(ref config) = minimal_startup_config {
            engine_core._engine_resources.load_minimal_engine_resources(config);
            log::info!(
                "[StartupTimer] EngineResources::load_minimal_engine_resources (total): {:.2}ms",
                step_timer.elapsed().as_secs_f64() * 1000.0
            );
        } else {
            engine_core._engine_resources.load_engine_resources();
            log::info!(
                "[StartupTimer] EngineResources::load_engine_resources (total): {:.2}ms",
                step_timer.elapsed().as_secs_f64() * 1000.0
            );
        }
        engine_core._renderer_context.save_pipeline_cache();

        let step_timer = std::time::Instant::now();
        engine_core._debug_line_manager.initialize_debug_line_manager();
        engine_core._font_manager.initialize_font_manager();
        engine_core._ui_manager.initialize_ui_manager();
        engine_core._ui_manager.update_window_size(&window_size);
        engine_core._audio_manager.initialize_audio_manager();
        engine_core._effect_manager.initialize_effect_manager();
        log::info!(
            "[StartupTimer] Managers initialize (debug_line/font/ui/audio/effect): {:.2}ms",
            step_timer.elapsed().as_secs_f64() * 1000.0
        );

        // initialize graphics data
        let step_timer = std::time::Instant::now();
        engine_core._renderer_context.prepare_framebuffer_and_descriptors();
        log::info!(
            "[StartupTimer] RendererContext::prepare_framebuffer_and_descriptors: {:.2}ms",
            step_timer.elapsed().as_secs_f64() * 1000.0
        );

        // center mouse pos on application creation
        engine_core.center_mouse_pos();

        log::info!(
            "[StartupTimer] EngineCore::create_application (total): {:.2}ms",
            startup_timer.elapsed().as_secs_f64() * 1000.0
        );

        engine_core
    }

    pub fn terminate_application(&mut self) {
        if self._is_terminated {
            return;
        }
        self._is_terminated = true;

        let renderer_context = self._renderer_context.as_ref();
        renderer_context.device_wait_idle();

        // destroy managers
        self.get_application_mut().terminate_application();
        self._audio_manager.destroy_audio_manager();
        self._effect_manager.destroy_effect_manager();
        self._ui_manager.destroy_ui_manager(renderer_context.get_device());
        self._debug_line_manager.destroy_debug_line_manager(renderer_context.get_device());
        self._font_manager.destroy_font_manager(renderer_context.get_device());
        self._engine_resources.destroy_engine_resources(renderer_context);
    }

    pub fn handle_window_resized(&mut self, size: dpi::PhysicalSize<u32>) {
        if self._window_mode == WindowMode::WindowMode && self.get_window().fullscreen().is_none() {
            if let Some(pending_size) = self._pending_window_size.take() {
                if size != pending_size {
                    if let Some(actual_size) = self.get_window().request_inner_size(dpi::Size::Physical(pending_size)) {
                        if actual_size.width > 0 && actual_size.height > 0 {
                            self.resized_window(actual_size);
                            return;
                        }
                    }
                }
            }
        }
        self.resized_window(size);
    }

    pub fn resized_window(&mut self, size: dpi::PhysicalSize<u32>) {
        if size.width == 0 || size.height == 0 {
            log::info!("Window minimized or zero size: {:?}", size);
            self._is_minimized = true;
            return;
        }

        self._is_minimized = false;
        let old_window_size = self._window_size;
        let new_window_size = Vector2::new(size.width as i32, size.height as i32);
        if old_window_size == new_window_size {
            return;
        }
        self._window_size = new_window_size;

        self._mouse_move_data.rescale_mouse_pos(&old_window_size, &new_window_size);

        get_scene_manager_mut().update_window_size(new_window_size.x, new_window_size.y);
        self._ui_manager.update_window_size(&new_window_size);

        if self._is_grab_mode {
            apply_window_cursor_grab(self.get_window(), true);
        }

        let swapchain_extent = self._renderer_context.get_swap_chain_data()._swapchain_extent;
        let need_recreate_swapchain = swapchain_extent.width != size.width
            || swapchain_extent.height != size.height
            || self._renderer_context.get_need_recreate_render_targets();
        log::info!(
            "need_recreate_swapchain: {}, swapchain_extent: {:?}, window_size: {:?}",
            need_recreate_swapchain,
            swapchain_extent,
            new_window_size
        );
        if need_recreate_swapchain != self._renderer_context.get_need_recreate_swapchain() {
            self._renderer_context.set_need_recreate_swapchain(need_recreate_swapchain);
        }
    }

    pub fn clear_and_update_input_data_list(&mut self) {
        self._mouse_move_data.clear_mouse_move_delta();
        self._mouse_input_data.clear_mouse_input();
        self._keyboard_input_data.clear_key_pressed();
        self._keyboard_input_data.clear_key_released();
        self._joystick_input_data.update_joystick_button_state();
    }

    pub fn clear_key_hold(&mut self) {
        self._keyboard_input_data.clear_key_hold();
    }

    pub fn is_keyboard_input_mode(&self) -> bool {
        self._is_keyboard_input_mode
    }

    pub fn set_keyboard_input_mode(&mut self, keyboard_input_mode: bool) {
        self._is_keyboard_input_mode = keyboard_input_mode;
    }

    pub fn update_mouse_motion(&mut self, delta: &(f64, f64)) {
        if self._is_grab_mode {
            if self._mouse_move_data._is_touch_active {
                return;
            }
            let update_mouse_pos = self.get_application().is_visible_cursor();
            let window_size = self._window_size.clone();
            self._mouse_move_data.update_mouse_move_f64(delta, &window_size, update_mouse_pos);
        }
    }

    pub fn update_mouse_input(&mut self, button: MouseButton, state: ElementState) {
        let mouse_input_data = &mut self._mouse_input_data;
        let pressed = ElementState::Pressed == state;
        match button {
            MouseButton::Left => mouse_input_data.btn_l_pressed(pressed),
            MouseButton::Middle => mouse_input_data.btn_m_pressed(pressed),
            MouseButton::Right => mouse_input_data.btn_r_pressed(pressed),
            _ => (),
        }
    }

    pub fn update_mouse_wheel(&mut self, scroll_x: f32, scroll_y: f32) {
        self._mouse_move_data.update_scroll_move(&(scroll_x as i32, scroll_y as i32));
    }

    pub fn update_cursor_moved(&mut self, position: dpi::PhysicalPosition<f64>) {
        if false == self._is_grab_mode {
            if self._mouse_move_data._is_touch_active {
                return;
            }
            let update_mouse_pos = true;
            let window_size = self._window_size.clone();
            self._mouse_move_data.update_mouse_pos(&position.into(), &window_size, update_mouse_pos);
        }
    }

    pub fn set_grab_mode(&mut self, is_grab_mode: bool) {
        let was_grabbed = self._is_grab_mode;
        self._is_grab_mode = is_grab_mode;
        let target_pos =
            dpi::PhysicalPosition::new(self._mouse_move_data._mouse_pos.x, self._mouse_move_data._mouse_pos.y);
        let window = self.get_window();

        if was_grabbed && !is_grab_mode && is_wayland_window(window) {
            let _ = window.set_cursor_position(dpi::Position::Physical(target_pos));
        }

        apply_window_cursor_grab(window, is_grab_mode);

        if was_grabbed && !is_grab_mode && !is_wayland_window(window) {
            let _ = window.set_cursor_position(dpi::Position::Physical(target_pos));
        }
    }

    pub fn update_keyboard_input(&mut self, input_physical_key: PhysicalKey, input_key_state: ElementState) {
        match input_physical_key {
            PhysicalKey::Code(key) => {
                if ElementState::Pressed == input_key_state {
                    self._keyboard_input_data.set_key_pressed(key);
                } else {
                    self._keyboard_input_data.set_key_released(key);
                }
            }
            _ => {
                log::info!("Unknown key: {:?}", input_physical_key);
            }
        }
    }

    pub fn update_touch(&mut self, touch: &Touch) {
        let touch_pos: (i32, i32) = touch.location.into();
        let window_size = self._window_size.clone();

        match touch.phase {
            TouchPhase::Started => {
                if self._mouse_move_data._primary_touch_id.is_none() {
                    self._mouse_move_data.begin_touch(touch.id, &touch_pos, &window_size);
                    self._mouse_input_data.btn_l_pressed(true);
                }
            }
            TouchPhase::Moved => {
                if self._mouse_move_data._primary_touch_id == Some(touch.id) {
                    self._mouse_move_data.update_touch_move(&touch_pos, &window_size);
                }
            }
            TouchPhase::Ended | TouchPhase::Cancelled => {
                if self._mouse_move_data._primary_touch_id == Some(touch.id) {
                    self._mouse_move_data.end_touch();
                    self._mouse_input_data.btn_l_pressed(false);
                }
            }
        }
    }

    pub fn update_event_and_render_scene(&mut self) {
        let renderer_context = ptr_as_mut(self._renderer_context.as_ref());
        let ui_manager = ptr_as_mut(self._ui_manager.as_ref());
        let debug_line_manager = ptr_as_mut(self._debug_line_manager.as_ref());
        let font_manager = ptr_as_mut(self._font_manager.as_ref());
        let audio_manager = engine_service_locator::get_audio_manager_mut();
        let effect_manager = ptr_as_mut(self._effect_manager.as_ref());
        let scene_manager = ptr_as_mut(self._scene_manager.as_ref());

        // update timer
        let delta_time_scale: f64 =
            if constants::is_development() && self._keyboard_input_data.get_key_hold(KeyCode::Tab) {
                10.0
            } else {
                1.0
            };
        let monitor_refresh_rate = self.get_current_monitor_refresh_rate();
        self._time_data.update_time_data(delta_time_scale, monitor_refresh_rate);

        // update application event
        self.get_application_mut().update_event();

        // If window is minimized or zero-sized, skip swapchain recreation and rendering.
        let is_window_minimized = self._is_minimized || self.get_window().is_minimized().unwrap_or(false);
        if is_window_minimized || self._window_size.x <= 0 || self._window_size.y <= 0 {
            return;
        }

        let delta_time = self._time_data._delta_time_with_scale;
        if renderer_context.get_need_recreate_swapchain() {
            #[cfg(not(target_os = "android"))]
            {
                if !renderer_context.can_recreate_swapchain() {
                    return;
                }

                log::info!("<<begin recreate_swapchain>>");

                let swapchain_extent = renderer_context.get_swap_chain_data()._swapchain_extent;
                let is_window_size_changed = swapchain_extent.width != self._window_size.x as u32
                    || swapchain_extent.height != self._window_size.y as u32;
                let need_recreate_render_targets = renderer_context.get_need_recreate_render_targets();

                if is_window_size_changed || need_recreate_render_targets {
                    log::info!(
                        "Full resize_window (swapchain: {:?}, window: {:?}, recreate_render_targets: {}).",
                        swapchain_extent,
                        self._window_size,
                        need_recreate_render_targets
                    );
                    // destroy
                    ui_manager.destroy_ui_graphics_data();
                    font_manager.destroy_font_descriptor_sets();
                    renderer_context.resize_window(self._window_size.x as u32, self._window_size.y as u32);

                    // recreate
                    font_manager.create_font_descriptor_sets(renderer_context);
                    ui_manager.create_ui_graphics_data();
                } else {
                    log::info!(
                        "Window size unchanged ({:?}), fast recreate_swapchain_only.",
                        self._window_size
                    );
                    renderer_context.recreate_swapchain_only(self._window_size.x as u32, self._window_size.y as u32);
                }

                renderer_context.set_need_recreate_render_targets(false);
                renderer_context.set_need_recreate_swapchain(false);

                self._time_data.reset_time_data();

                log::info!("<<end recreate_swapchain>>");
            }
        } else {
            // update & render, If the resized event has not yet occurred, the window size may be 0.
            if 0 < self._window_size.x && 0 < self._window_size.y {
                cpu_profiler_begin_frame(constants::is_show_cpu_profiler());
                {
                    let _prof = cpu_profile_scope("AsyncLoading");
                    let is_scene_loading = !scene_manager.are_all_render_objects_ready()
                        || !scene_manager.get_capture_height_map().is_capture_height_map_complete();
                    engine_service_locator::get_engine_resources_mut().update_async_loading_with_mode(is_scene_loading);
                }
                {
                    let main_camera = scene_manager.get_main_camera();
                    audio_manager.set_listener(
                        main_camera.get_camera_position(),
                        main_camera.get_camera_front(),
                        main_camera.get_camera_right(),
                    );
                }
                let fixed_steps = self._time_data.accumulate_fixed_time(delta_time);
                let fixed_dt = self._time_data._fixed_delta_time;
                for _ in 0..fixed_steps {
                    {
                        let _prof = cpu_profile_scope("FixedUpdate");
                        self.fixed_update_application(fixed_dt);
                    }
                    if self.get_application().will_terminate_application() {
                        cpu_profiler_end_frame();
                        return;
                    }
                }
                self.update_application(delta_time);
                if self.get_application().will_terminate_application() {
                    cpu_profiler_end_frame();
                    return;
                }
                scene_manager.update_scene_manager(delta_time);
                {
                    let _prof = cpu_profile_scope("Audio");
                    let main_camera = scene_manager.get_main_camera();
                    audio_manager.set_listener(
                        main_camera.get_camera_position(),
                        main_camera.get_camera_front(),
                        main_camera.get_camera_right(),
                    );
                    audio_manager.update_audio_manager();
                }
                {
                    let _prof = cpu_profile_scope("Effects");
                    effect_manager.update_effects(delta_time);
                }
                {
                    let _prof = cpu_profile_scope("FontAndDebugLine");
                    debug_line_manager.update_debug_line();
                    font_manager.update_font_manager();
                }
                {
                    let _prof = cpu_profile_scope("ResourceGC");
                    engine_service_locator::get_engine_resources_mut().update_garbage_collection(delta_time);
                }
                {
                    let _prof = cpu_profile_scope("EngineUI");
                    ui_manager.update_ui_manager(
                        delta_time,
                        self,
                        &self._window_size,
                        &self._time_data,
                        &self._keyboard_input_data,
                        &self._mouse_move_data,
                        &self._mouse_input_data,
                    );
                }

                // debug text
                if constants::is_show_debug_text() {
                    font_manager.log(format!(
                        "{:.2}fps / {:.3}ms",
                        self._time_data._average_fps, self._time_data._average_frame_time
                    ));
                    font_manager.log(format!(
                        "Game Time: {:.3}ms",
                        self._time_data._average_frame_time - self._time_data._average_render_time
                    ));
                    font_manager.log(format!(
                        "Render Time: {:.3}ms",
                        self._time_data._average_render_time - self._time_data._average_present_time
                    ));
                    font_manager.log(format!("Present Time: {:.3}ms", self._time_data._average_present_time));
                    if constants::is_enable_dynamic_target_fps() {
                        font_manager.log(format!("Target FPS: {:.2}", self._time_data._target_fps));
                    } else {
                        font_manager.log("Dynamic Target FPS: OFF".to_string());
                    }
                    let camera_position = scene_manager.get_main_camera()._transform_object.get_position();
                    let camera_rotation = scene_manager.get_main_camera()._transform_object.get_rotation();
                    font_manager.log(format!(
                        "Camera Position: [{:.2}, {:.2}, {:.2}], Rotation: [{:.2}, {:.2}, {:.2}]",
                        camera_position.x,
                        camera_position.y,
                        camera_position.z,
                        camera_rotation.x,
                        camera_rotation.y,
                        camera_rotation.z,
                    ));
                    font_manager.log(format!(
                        "StaticObjects: {}, SkeletalObjects: {}, DynamicUpdateObjects: {}, CollisionObjects: {}, InstancingRenderObjects: {}",
                        scene_manager._static_render_object_map.len(),
                        scene_manager._skeletal_render_object_map.len(),
                        scene_manager._dynamic_update_object_map.len(),
                        scene_manager._collision_object_key_map.len(),
                        scene_manager._static_render_object_instancing_map.len()
                    ));
                    font_manager.log(format!(
                        "RenderStaticMesh(Instancing): {}({}), RenderStaticShadow(Instancing): {}({})",
                        scene_manager._static_render_elements.len(),
                        scene_manager
                            ._static_render_elements
                            .iter()
                            .map(|element| element._num_render_instances)
                            .sum::<u32>(),
                        scene_manager._static_shadow_render_elements.len(),
                        scene_manager
                            ._static_shadow_render_elements
                            .iter()
                            .map(|element| element._num_render_instances)
                            .sum::<u32>()
                    ));
                    font_manager.log(format!(
                        "RenderSkeletalMesh(Instancing): {}({}), RenderSkeletalShadow(Instancing): {}({})",
                        scene_manager._skeletal_render_elements.len(),
                        scene_manager
                            ._skeletal_render_elements
                            .iter()
                            .map(|element| element._num_render_instances)
                            .sum::<u32>(),
                        scene_manager._skeletal_shadow_render_elements.len(),
                        scene_manager
                            ._skeletal_shadow_render_elements
                            .iter()
                            .map(|element| element._num_render_instances)
                            .sum::<u32>(),
                    ));
                    font_manager.log(format!(
                        "PointLight: {:?}, Render PointLight: {:?}",
                        scene_manager._point_light_object_map.len(),
                        scene_manager.get_render_point_light_count()
                    ));
                    let (rt_count, rt_total_bytes) = renderer_context.get_render_target_memory_usage();
                    let debug_rt_name = renderer_context._renderer_data._debug_render_target;
                    let debug_rt_info = if let Some(tex) =
                        renderer_context._renderer_data._render_target_data_map.get(&debug_rt_name)
                    {
                        format!(
                            "({}x{}, {:.2}MB)",
                            tex._image_width,
                            tex._image_height,
                            tex.get_memory_usage_bytes() as f32 / (1024.0 * 1024.0)
                        )
                    } else {
                        String::new()
                    };
                    font_manager.log(format!(
                        "RenderTarget: {:?} {} | Total RTs: {} ({:.1}MB)",
                        debug_rt_name,
                        debug_rt_info,
                        rt_count,
                        rt_total_bytes as f32 / (1024.0 * 1024.0)
                    ));
                    font_manager.log(format!(
                        "RenderQualityLevel: {:?}, Upscale: {:?}, RenderSSR: {:?}, RenderOcean: {:?}, RenderAtmosphere: {:?}, RenderSky: {:?}, RenderShadow: {:?}, RenderSSAO: {:?}, RenderSSGI: {:?}, HalfLambert: {:?}, ToneMap: {:?}, Exp: {:.2}, LUT: {:?}",
                        constants::get_render_quality_level(),
                        constants::is_enable_upscale(),
                        renderer_context._renderer_data.has_render_option(RenderOption::RenderSSR),
                        renderer_context._renderer_data.has_render_option(RenderOption::RenderOcean),
                        renderer_context._renderer_data.has_render_option(RenderOption::RenderAtmosphere),
                        renderer_context._renderer_data.has_render_option(RenderOption::RenderAtmosphere)
                            && renderer_context._renderer_data.has_render_option(RenderOption::RenderSky),
                        renderer_context._renderer_data.has_render_option(RenderOption::RenderShadow),
                        renderer_context._renderer_data.has_render_option(RenderOption::RenderShadow)
                            && renderer_context._renderer_data.has_render_option(RenderOption::RenderSSAO),
                        renderer_context._renderer_data.has_render_option(RenderOption::RenderSSGI),
                        renderer_context._renderer_data.has_render_option(RenderOption::RenderHalfLambert),
                        renderer_context._renderer_data._tone_mapping_mode,
                        renderer_context._renderer_data._exposure,
                        renderer_context._renderer_data._color_grading_lut,
                    ));

                    let metrics = self._engine_resources.get_resource_metrics();
                    let total_gpu_vram_bytes = metrics._total_vram_bytes + rt_total_bytes;
                    font_manager.log(format!(
                        "VRAM Total: {:.1}MB (RT: {:.1}MB, Asset: {:.1}MB) / Budget: {:.0}MB",
                        total_gpu_vram_bytes as f32 / (1024.0 * 1024.0),
                        rt_total_bytes as f32 / (1024.0 * 1024.0),
                        metrics._total_vram_bytes as f32 / (1024.0 * 1024.0),
                        metrics._vram_budget_bytes as f32 / (1024.0 * 1024.0),
                    ));
                    font_manager.log(format!(
                            "Streaming: Tex {}/{} ({:.1}MB) | Mesh {}/{} ({:.1}MB) | Model {}/{} | Queue: {} ({:.2}ms) | GC: {}",
                            metrics._loaded_textures,
                            metrics._total_textures,
                            metrics._texture_memory_bytes as f32 / (1024.0 * 1024.0),
                            metrics._loaded_meshes,
                            metrics._total_meshes,
                            metrics._mesh_memory_bytes as f32 / (1024.0 * 1024.0),
                            metrics._loaded_models,
                            metrics._total_models,
                            metrics._pending_async_requests,
                            metrics._last_async_process_duration_ms,
                            metrics._total_gc_evicted_count,
                        ));

                    if let Some(time_profiler_mutex) = TIME_PROFILER.get() {
                        let mut time_profiler = time_profiler_mutex.lock().unwrap();
                        let mut keys: Vec<&String> = time_profiler.keys().collect();
                        keys.sort();
                        for key in keys {
                            let value = time_profiler.get(key).unwrap();
                            font_manager.log(format!("{}: {:.3}ms", key, value));
                        }
                        time_profiler.clear(); // Clear the HashMap for the next frame
                    }
                }

                let show_cpu = constants::is_show_cpu_profiler();
                let show_gpu = constants::is_show_gpu_profiler();
                if show_cpu || show_gpu {
                    if !constants::is_show_debug_text() {
                        font_manager.log(format!(
                            "{:.2}fps / {:.3}ms (CPU Game: {:.2}ms | Render: {:.2}ms | Present: {:.2}ms)",
                            self._time_data._average_fps,
                            self._time_data._average_frame_time,
                            self._time_data._average_frame_time - self._time_data._average_render_time,
                            self._time_data._average_render_time - self._time_data._average_present_time,
                            self._time_data._average_present_time,
                        ));
                    }
                    let max_rows_per_section = if show_cpu && show_gpu { 14 } else { 20 };
                    if show_cpu {
                        for line in
                            cpu_profiler_format_report(self._time_data._average_frame_time, max_rows_per_section)
                        {
                            font_manager.log(line);
                        }
                    }
                    if show_gpu {
                        for line in renderer_context
                            ._gpu_profiler
                            .format_report(self._time_data._average_frame_time, max_rows_per_section)
                        {
                            font_manager.log(line);
                        }
                    }
                }

                // render scene
                let is_first_frame = renderer_context.is_first_rendering();
                let first_frame_timer = if is_first_frame {
                    log::info!("[StartupTimer] First frame render_scene started (drawing intro_image)");
                    Some(std::time::Instant::now())
                } else {
                    None
                };
                let render_time = self._time_data.get_current_time();
                renderer_context.render_scene(
                    scene_manager,
                    debug_line_manager,
                    font_manager,
                    ui_manager,
                    delta_time,
                    &mut self._time_data,
                );
                self._time_data._acc_render_time += self._time_data.get_current_time() - render_time;
                cpu_profiler_end_frame();
                if let Some(timer) = first_frame_timer {
                    log::info!(
                        "[StartupTimer] First frame render_scene finished (intro_image presented): {:.2}ms",
                        timer.elapsed().as_secs_f64() * 1000.0
                    );
                }
            }
        }
    }

    pub fn fixed_update_application(&self, fixed_delta_time: f64) {
        self.get_application_mut().fixed_update_application(fixed_delta_time);
    }

    pub fn update_application(&self, delta_time: f64) {
        self.get_application_mut().update_application(delta_time);
    }
}

impl<'a> Drop for EngineCore<'a> {
    fn drop(&mut self) {
        self.terminate_application();
        self._renderer_context.destroy_renderer_context();
        engine_service_locator::clear_engine_core(self as *const EngineCore);
    }
}

struct EngineAppHandler<'a> {
    _app_name: String,
    _app_version: u32,
    _initial_window_size: Option<Vector2<u32>>,
    _initial_monitor_index: Option<usize>,
    _window_mode: WindowMode,
    _application: *const dyn ApplicationBase<'a>,
    _sdl: Sdl,
    _sdl_event_pump: Option<sdl2::EventPump>,
    _maybe_engine_core: Option<Box<EngineCore<'a>>>,
    _window: Option<Window>,
    _initialize_done: bool,
    _run_application: bool,
}

impl<'a> EngineAppHandler<'a> {
    fn select_primary_monitor(event_loop: &ActiveEventLoop) -> MonitorHandle {
        let available_monitors: Vec<MonitorHandle> = dedup_monitors(event_loop.available_monitors());
        event_loop
            .primary_monitor()
            .or_else(|| {
                available_monitors
                    .iter()
                    .find(|monitor| monitor.position().x == 0 && monitor.position().y == 0)
                    .cloned()
            })
            .or_else(|| available_monitors.into_iter().next())
            .expect("No available monitor found")
    }

    fn select_target_monitor(event_loop: &ActiveEventLoop, monitor_index: Option<usize>) -> MonitorHandle {
        if let Some(index) = monitor_index {
            let available_monitors: Vec<MonitorHandle> = dedup_monitors(event_loop.available_monitors());
            if let Some(monitor) = available_monitors.get(index) {
                return monitor.clone();
            }
        }
        Self::select_primary_monitor(event_loop)
    }

    fn init_engine_core(&mut self) {
        let init_timer = std::time::Instant::now();
        if self._maybe_engine_core.is_some() {
            let engine_core = self._maybe_engine_core.as_mut().unwrap().as_mut();
            engine_core.terminate_application();
        }

        let window = self._window.as_ref().unwrap();
        let mut engine_core = EngineCore::create_application(
            self._app_name.as_str(),
            self._app_version,
            window,
            self._window_mode,
            self._initial_monitor_index,
            self._initial_window_size,
            &self._sdl,
            self._application,
        );
        let window_size = engine_core._window_size;
        let app_init_timer = std::time::Instant::now();
        let application_mut = ptr_as_mut(engine_core._application);
        application_mut.initialize_application(&window_size);
        log::info!(
            "[StartupTimer] Application::initialize_application (total): {:.2}ms",
            app_init_timer.elapsed().as_secs_f64() * 1000.0
        );

        if constants::is_development() {
            engine_core._engine_resources.update_resource_list_file();
        }

        self._maybe_engine_core = Some(engine_core);
        self._run_application = true;
        self._initialize_done = true;
        log::info!(
            "[StartupTimer] EngineAppHandler::init_engine_core (total blocking before event loop redraw): {:.2}ms",
            init_timer.elapsed().as_secs_f64() * 1000.0
        );
    }
}

impl<'a> ApplicationHandler for EngineAppHandler<'a> {
    fn resumed(&mut self, event_loop: &ActiveEventLoop) {
        log::info!("Application was resumed");
        if self._window.is_none() {
            // show display infos
            for (monitor_index, monitor) in dedup_monitors(event_loop.available_monitors()).into_iter().enumerate() {
                log::debug!("Monitor[{}]: {:?}", monitor_index, monitor.name());
                for (video_index, video_mode) in monitor.video_modes().enumerate() {
                    log::debug!(
                        "    Video Mode[{}]: {:?}, {:?} bit, {:?} hz",
                        video_index,
                        video_mode.size(),
                        video_mode.bit_depth(),
                        video_mode.refresh_rate_millihertz()
                    );
                }
            }

            let target_monitor = Self::select_target_monitor(event_loop, self._initial_monitor_index);
            log::info!(
                "Target Monitor: {:?}, pos: {:?}, size: {:?}, {:?}hz",
                target_monitor.name(),
                target_monitor.position(),
                target_monitor.size(),
                target_monitor.refresh_rate_millihertz()
            );

            let monitor_size = target_monitor.size();
            let fallback_size = if monitor_size.width > 0 && monitor_size.height > 0 {
                monitor_size
            } else {
                find_best_video_mode(&target_monitor, None)
                    .map(|vm| vm.size())
                    .unwrap_or(dpi::PhysicalSize::new(DEFAULT_FALLBACK_WIDTH, DEFAULT_FALLBACK_HEIGHT))
            };

            let requested_size = self
                ._initial_window_size
                .map(|req_size| dpi::PhysicalSize::new(req_size.x.max(1), req_size.y.max(1)))
                .unwrap_or(fallback_size);

            let (window_size, initial_fullscreen) = match self._window_mode {
                WindowMode::WindowMode => (requested_size, None),
                WindowMode::FullScreenExclusiveMode => {
                    if !is_wayland_event_loop(event_loop) {
                        if let Some(video_mode) = find_best_video_mode(&target_monitor, None) {
                            (video_mode.size(), Some(Fullscreen::Exclusive(video_mode)))
                        } else {
                            (
                                fallback_size,
                                Some(Fullscreen::Borderless(Some(target_monitor.clone()))),
                            )
                        }
                    } else {
                        (
                            fallback_size,
                            Some(Fullscreen::Borderless(Some(target_monitor.clone()))),
                        )
                    }
                }
                WindowMode::FullScreenBorderlessMode => (
                    fallback_size,
                    Some(Fullscreen::Borderless(Some(target_monitor.clone()))),
                ),
            };

            let initial_position = if self._window_mode == WindowMode::WindowMode {
                compute_centered_window_pos(&target_monitor, Vector2::new(window_size.width, window_size.height))
            } else {
                target_monitor.position()
            };

            // create window
            log::info!("Window Mode: {:?}, Initial Size: {:?}", self._window_mode, window_size);
            let window_attributes = WindowAttributes::default()
                .with_title(self._app_name.clone())
                .with_position(initial_position)
                .with_inner_size(dpi::Size::Physical(window_size))
                .with_fullscreen(initial_fullscreen.clone());

            let window: Window = event_loop.create_window(window_attributes).expect("failed to create window");
            window.set_ime_allowed(false);

            match self._window_mode {
                WindowMode::WindowMode => {}
                WindowMode::FullScreenExclusiveMode | WindowMode::FullScreenBorderlessMode => {
                    if !is_wayland_window(&window) {
                        window.set_fullscreen(initial_fullscreen);
                    }
                }
            }

            self._window = Some(window);
        }

        if !self._initialize_done {
            self.init_engine_core();
        }
    }

    fn suspended(&mut self, _event_loop: &ActiveEventLoop) {
        log::info!("Application was suspended");
        #[cfg(target_os = "android")]
        if self._initialize_done {
            self._run_application = false;
            self._initialize_done = false;
        }
    }

    fn new_events(&mut self, event_loop: &ActiveEventLoop, _cause: StartCause) {
        event_loop.set_control_flow(ControlFlow::Poll);

        let Some(engine_core) = self._maybe_engine_core.as_mut() else {
            return;
        };

        // reset input states on new frame
        if self._run_application {
            engine_core.clear_and_update_input_data_list();

            // process sdl event
            if let Some(event_pump) = self._sdl_event_pump.as_mut() {
                for event in event_pump.poll_iter() {
                    match event {
                        event::Event::ControllerDeviceAdded { which, .. } => {
                            if engine_core._joystick_input_data.on_controller_device_added(which) {
                                engine_core.set_keyboard_input_mode(false);
                            }
                        }
                        event::Event::ControllerDeviceRemoved { which, .. } => {
                            if engine_core._joystick_input_data.on_controller_device_removed(which)
                                && !engine_core._joystick_input_data.has_game_controller()
                            {
                                engine_core.set_keyboard_input_mode(true);
                            }
                        }
                        event::Event::ControllerDeviceRemapped { which, .. } => {
                            log::info!("Game controller remapped (instance_id: {})", which);
                        }
                        event::Event::ControllerAxisMotion { which, axis, value, .. } => {
                            let is_active_motion = match axis {
                                sdl2::controller::Axis::TriggerLeft | sdl2::controller::Axis::TriggerRight => value > 0,
                                _ => value.saturating_abs() > constants::JOYSTICK_SENSOR_DEAD_ZONE,
                            };
                            let should_apply = if is_active_motion {
                                engine_core._joystick_input_data.activate_controller_on_input(which)
                            } else {
                                engine_core._joystick_input_data.is_active_controller(which)
                            };
                            if should_apply {
                                engine_core._joystick_input_data.update_controller_axis_motion(axis, value);
                                if is_active_motion {
                                    engine_core.set_keyboard_input_mode(false);
                                }
                            }
                        }
                        event::Event::ControllerButtonDown { which, button, .. } => {
                            if engine_core._joystick_input_data.activate_controller_on_input(which) {
                                engine_core
                                    ._joystick_input_data
                                    .update_controller_button_state(button, ButtonState::Pressed);
                                engine_core.set_keyboard_input_mode(false);
                            }
                        }
                        event::Event::ControllerButtonUp { which, button, .. } => {
                            if engine_core._joystick_input_data.is_active_controller(which) {
                                engine_core
                                    ._joystick_input_data
                                    .update_controller_button_state(button, ButtonState::Released);
                                engine_core.set_keyboard_input_mode(false);
                            }
                        }
                        event::Event::Quit { .. } => break,
                        _ => (),
                    }
                }
            }
        }

        if !self._run_application {
            engine_core.terminate_application();
            event_loop.exit();
        }
    }

    fn device_event(&mut self, _event_loop: &ActiveEventLoop, _device_id: DeviceId, event: DeviceEvent) {
        let Some(engine_core) = self._maybe_engine_core.as_mut() else {
            return;
        };
        match event {
            DeviceEvent::MouseMotion { delta } => {
                engine_core.update_mouse_motion(&delta);
            }
            DeviceEvent::Key(_raw_key) => {
                // Handled in WindowEvent::KeyboardInput for Wayland & X11 compatibility
            }
            _ => {}
        }
    }

    fn window_event(&mut self, event_loop: &ActiveEventLoop, _window_id: WindowId, event: WindowEvent) {
        let Some(engine_core) = self._maybe_engine_core.as_mut() else {
            return;
        };
        match event {
            WindowEvent::CloseRequested => {
                self._run_application = false;
                event_loop.exit();
            }
            WindowEvent::RedrawRequested => {
                if self._run_application {
                    engine_core.update_event_and_render_scene();
                    if engine_core.get_application().will_terminate_application() {
                        self._run_application = false;
                        event_loop.exit();
                    }
                }
            }
            WindowEvent::Occluded(occluded) => {
                log::info!("WindowEvent::Occluded: {}", occluded);
                engine_core._is_minimized = occluded;
            }
            WindowEvent::Resized(size) => {
                log::info!(
                    "WindowEvent::Resized: {:?}, initialize_done: {}",
                    size,
                    self._initialize_done
                );
                if self._initialize_done {
                    engine_core.handle_window_resized(size);
                }
            }
            WindowEvent::MouseInput { button, state, .. } => {
                engine_core.update_mouse_input(button, state);
            }
            WindowEvent::CursorMoved { position, .. } => {
                engine_core.update_cursor_moved(position);
            }
            WindowEvent::MouseWheel {
                delta: MouseScrollDelta::LineDelta(scroll_x, scroll_y),
                ..
            } => {
                engine_core.update_mouse_wheel(scroll_x, scroll_y);
                engine_core.set_keyboard_input_mode(true);
            }
            WindowEvent::Focused(focused) => {
                engine_core.get_application_mut().focused(focused);
                if focused == false {
                    engine_core.clear_key_hold();
                }
            }
            WindowEvent::CursorEntered {
                device_id: _device_id, ..
            } => {}
            WindowEvent::CursorLeft {
                device_id: _device_id, ..
            } => {}
            WindowEvent::Ime(_event) => {
                // nothing
            }
            WindowEvent::KeyboardInput {
                event: raw_key,
                is_synthetic: _,
                ..
            } => {
                if self._run_application {
                    if !raw_key.repeat {
                        engine_core.update_keyboard_input(raw_key.physical_key, raw_key.state);
                        engine_core.set_keyboard_input_mode(true);
                    }
                }

                // Global CPU/GPU profiler shortcuts (F3: toggle HUD, F4: dump full timings to log)
                if !raw_key.repeat && raw_key.state == winit::event::ElementState::Pressed {
                    match raw_key.physical_key {
                        winit::keyboard::PhysicalKey::Code(KeyCode::F3) => {
                            let next = !(constants::is_show_cpu_profiler() || constants::is_show_gpu_profiler());
                            constants::set_show_cpu_profiler(next);
                            constants::set_show_gpu_profiler(next);
                            log::info!("CPU & GPU Profiler HUD: {}", if next { "ON" } else { "OFF" });
                        }
                        winit::keyboard::PhysicalKey::Code(KeyCode::F4) => {
                            let frame_ms = engine_core._time_data._average_frame_time;
                            for line in cpu_profiler_format_report(frame_ms, usize::MAX) {
                                log::info!("{}", line);
                            }
                            for line in engine_core._renderer_context._gpu_profiler.format_report(frame_ms, usize::MAX)
                            {
                                log::info!("{}", line);
                            }
                        }
                        _ => {}
                    }
                }

                // exit
                if engine_core._is_grab_mode == false {
                    if engine_core._keyboard_input_data.get_key_pressed(KeyCode::Digit1) {
                        engine_core
                            ._renderer_context
                            .get_renderer_data_mut()
                            .toggle_render_option(RenderOption::RenderSSR)
                    } else if engine_core._keyboard_input_data.get_key_pressed(KeyCode::Digit2) {
                        engine_core
                            ._renderer_context
                            .get_renderer_data_mut()
                            .toggle_render_option(RenderOption::RenderOcean)
                    } else if engine_core._keyboard_input_data.get_key_pressed(KeyCode::Digit3) {
                        engine_core
                            ._renderer_context
                            .get_renderer_data_mut()
                            .toggle_render_option(RenderOption::RenderAtmosphere)
                    } else if engine_core._keyboard_input_data.get_key_pressed(KeyCode::Digit4) {
                        engine_core
                            ._renderer_context
                            .get_renderer_data_mut()
                            .toggle_render_option(RenderOption::RenderSky)
                    } else if engine_core._keyboard_input_data.get_key_pressed(KeyCode::Digit5) {
                        engine_core
                            ._renderer_context
                            .get_renderer_data_mut()
                            .toggle_render_option(RenderOption::RenderShadow)
                    } else if engine_core._keyboard_input_data.get_key_pressed(KeyCode::Digit6) {
                        engine_core
                            ._renderer_context
                            .get_renderer_data_mut()
                            .toggle_render_option(RenderOption::RenderSSAO)
                    } else if engine_core._keyboard_input_data.get_key_pressed(KeyCode::Digit7) {
                        engine_core
                            ._renderer_context
                            .get_renderer_data_mut()
                            .toggle_render_option(RenderOption::RenderSSGI)
                    } else if engine_core._keyboard_input_data.get_key_pressed(KeyCode::Digit8) {
                        engine_core
                            ._renderer_context
                            .get_renderer_data_mut()
                            .toggle_render_option(RenderOption::RenderHalfLambert)
                    }
                }
            }
            WindowEvent::Touch(touch) => {
                engine_core.update_touch(&touch);
            }
            _ => (),
        }
    }

    fn about_to_wait(&mut self, event_loop: &ActiveEventLoop) {
        if self._run_application {
            if let Some(window) = self._window.as_ref() {
                window.request_redraw();
            }
        } else {
            event_loop.exit();
        }
    }

    fn exiting(&mut self, _event_loop: &ActiveEventLoop) {
        log::info!("Application destroyed");
        if let Some(mut engine_core) = self._maybe_engine_core.take() {
            engine_core.terminate_application();
        }
        self._window = None;
    }
}

pub fn run_application<'a>(
    app_name: String,
    app_version: u32,
    initial_window_size: Option<Vector2<u32>>,
    initial_monitor_index: Option<usize>,
    window_mode: WindowMode,
    application: *const dyn ApplicationBase<'a>,
) {
    log::info!("run_application");

    // sdl2
    sdl2::hint::set("SDL_JOYSTICK_THREAD", "1");
    sdl2::hint::set("SDL_JOYSTICK_ALLOW_BACKGROUND_EVENTS", "1");
    let sdl = sdl2::init().expect("failed to sdl2::init");
    let sdl_event_pump = match sdl.event_pump() {
        Ok(pump) => Some(pump),
        Err(e) => {
            log::warn!("failed to create SDL event pump: {}", e);
            None
        }
    };

    let mut event_loop = EventLoop::new().unwrap();

    let mut app_handler = EngineAppHandler {
        _app_name: app_name,
        _app_version: app_version,
        _initial_window_size: initial_window_size,
        _initial_monitor_index: initial_monitor_index,
        _window_mode: window_mode,
        _application: application,
        _sdl: sdl,
        _sdl_event_pump: sdl_event_pump,
        _maybe_engine_core: None,
        _window: None,
        _initialize_done: false,
        _run_application: false,
    };

    event_loop.run_app_on_demand(&mut app_handler).expect("failed to run application");
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_fixed_timestep_accumulation_and_alpha() {
        let mut td = create_time_data();
        td.set_fixed_delta_time(0.02); // 50 Hz
        td.set_max_fixed_steps_per_frame(5);

        // Half a step -> 0 steps, alpha = 0.5
        assert_eq!(td.accumulate_fixed_time(0.01), 0);
        assert!((td.get_fixed_interpolation_alpha() - 0.5).abs() < 1e-6);

        // Another 0.035s -> total 0.045s -> 2 steps, 0.005s remaining, alpha = 0.25
        assert_eq!(td.accumulate_fixed_time(0.035), 2);
        assert!((td.get_fixed_interpolation_alpha() - 0.25).abs() < 1e-6);
        assert_eq!(td._elapsed_fixed_steps, 2);
    }

    #[test]
    fn test_fixed_timestep_spiral_of_death_cap_and_reset() {
        let mut td = create_time_data();
        td.set_fixed_delta_time(0.01);
        td.set_max_fixed_steps_per_frame(3);

        // Huge hitch (1.0s) must cap at 3 steps and clamp leftover accumulator
        assert_eq!(td.accumulate_fixed_time(1.0), 3);
        assert!(td._fixed_time_accumulator <= td._fixed_delta_time + 1e-9);

        // reset_time_data clears accumulator
        td.reset_time_data();
        assert_eq!(td._fixed_time_accumulator, 0.0);
        assert_eq!(td._fixed_interpolation_alpha, 0.0);
    }
}
