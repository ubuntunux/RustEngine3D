use std::cell::RefCell;
use std::collections::HashMap;

use ash::vk::Handle;
use ash::{Device, ext, vk};

use crate::constants;
use crate::vulkan_context::debug_utils;

pub const MAX_GPU_PROFILE_SCOPES: usize = 64;
const MAX_GPU_TIMESTAMP_QUERIES: u32 = (MAX_GPU_PROFILE_SCOPES * 2) as u32;
const GPU_PROFILE_EMA_ALPHA: f64 = 0.12;
const GPU_PROFILE_STALE_FRAMES: u64 = 90;
const GPU_PROFILE_PEAK_HOLD_FRAMES: u64 = 120;

#[derive(Clone, Debug)]
pub struct GpuPassTiming {
    pub _name: &'static str,
    pub _last_ms: f64,
    pub _avg_ms: f64,
    pub _max_ms: f64,
    pub _percent_of_total: f64,
    pub _last_seen_frame: u64,
    pub _peak_frame: u64,
}

#[derive(Clone, Debug, Default)]
pub struct GpuProfileSnapshot {
    pub _supported: bool,
    pub _total_gpu_ms: f64,
    pub _total_gpu_max_ms: f64,
    pub _passes: Vec<GpuPassTiming>,
}

#[derive(Clone, Copy, Debug)]
struct RecordedGpuScope {
    _name: &'static str,
    _begin_query: u32,
    _end_query: u32,
}

struct FrameQuerySlot {
    _query_pool: vk::QueryPool,
    _recorded_scopes: Vec<RecordedGpuScope>,
    _next_query_index: u32,
    _has_submitted_data: bool,
    _frame_begin_query: u32,
    _frame_end_query: u32,
}

impl FrameQuerySlot {
    fn new(query_pool: vk::QueryPool) -> Self {
        Self {
            _query_pool: query_pool,
            _recorded_scopes: Vec::with_capacity(MAX_GPU_PROFILE_SCOPES),
            _next_query_index: 0,
            _has_submitted_data: false,
            _frame_begin_query: 0,
            _frame_end_query: 1,
        }
    }
}

struct GpuProfilerState {
    _slots: Vec<FrameQuerySlot>,
    _active_frame_index: Option<usize>,
    _resolved_frame_counter: u64,
    _total_gpu_ms: f64,
    _total_gpu_max_ms: f64,
    _total_peak_frame: u64,
    _pass_stats: HashMap<&'static str, GpuPassTiming>,
}

pub struct GpuProfiler {
    _supported: bool,
    _timestamp_period_ns: f64,
    _timestamp_mask: u64,
    _state: RefCell<GpuProfilerState>,
}

pub struct ScopedGpuProfile<'a> {
    _device: Option<&'a Device>,
    _query_pool: vk::QueryPool,
    _command_buffer: vk::CommandBuffer,
    _end_query: u32,
}

impl<'a> Drop for ScopedGpuProfile<'a> {
    fn drop(&mut self) {
        if let Some(device) = self._device {
            if self._query_pool != vk::QueryPool::null() {
                unsafe {
                    device.cmd_write_timestamp(
                        self._command_buffer,
                        vk::PipelineStageFlags::BOTTOM_OF_PIPE,
                        self._query_pool,
                        self._end_query,
                    );
                }
            }
        }
    }
}

pub fn compute_timestamp_mask(valid_bits: u32) -> u64 {
    if valid_bits == 0 {
        0
    } else if valid_bits >= 64 {
        u64::MAX
    } else {
        (1u64 << valid_bits) - 1
    }
}

pub fn timestamp_ticks_to_ms(start_ticks: u64, end_ticks: u64, tick_mask: u64, timestamp_period_ns: f64) -> f64 {
    if tick_mask == 0 || timestamp_period_ns <= 0.0 {
        return 0.0;
    }
    let delta_ticks = end_ticks.wrapping_sub(start_ticks) & tick_mask;
    (delta_ticks as f64) * timestamp_period_ns * 1e-6
}

impl GpuProfiler {
    pub fn create(
        device: &Device,
        debug_utils_device: Option<&ext::debug_utils::Device>,
        device_properties: &vk::PhysicalDeviceProperties,
        graphics_timestamp_valid_bits: u32,
    ) -> Self {
        let timestamp_period_ns = device_properties.limits.timestamp_period as f64;
        let timestamp_mask = compute_timestamp_mask(graphics_timestamp_valid_bits);
        let supported = timestamp_period_ns > 0.0 && timestamp_mask != 0;

        let max_frame_count = constants::MAX_FRAME_COUNT as usize;
        let mut slots = Vec::with_capacity(max_frame_count);
        if supported {
            let create_info = vk::QueryPoolCreateInfo {
                query_type: vk::QueryType::TIMESTAMP,
                query_count: MAX_GPU_TIMESTAMP_QUERIES,
                ..Default::default()
            };
            for slot_idx in 0..max_frame_count {
                let pool = unsafe {
                    device.create_query_pool(&create_info, None).unwrap_or_else(|err| {
                        log::warn!("GpuProfiler: failed to create query pool {}: {:?}", slot_idx, err);
                        vk::QueryPool::null()
                    })
                };
                if pool != vk::QueryPool::null() {
                    if let Some(debug_utils) = debug_utils_device {
                        debug_utils::set_object_debug_info(
                            debug_utils,
                            &format!("gpu_profiler_query_pool_{}", slot_idx),
                            vk::ObjectType::QUERY_POOL,
                            pool.as_raw(),
                        );
                    }
                    slots.push(FrameQuerySlot::new(pool));
                }
            }
        }

        let all_pools_valid = supported && slots.len() == max_frame_count;
        if !all_pools_valid {
            for slot in slots.drain(..) {
                if slot._query_pool != vk::QueryPool::null() {
                    unsafe {
                        device.destroy_query_pool(slot._query_pool, None);
                    }
                }
            }
        }

        log::info!(
            "GpuProfiler initialized: supported={}, timestamp_period_ns={:.3}, valid_bits={}",
            all_pools_valid,
            timestamp_period_ns,
            graphics_timestamp_valid_bits
        );

        Self {
            _supported: all_pools_valid,
            _timestamp_period_ns: timestamp_period_ns,
            _timestamp_mask: timestamp_mask,
            _state: RefCell::new(GpuProfilerState {
                _slots: slots,
                _active_frame_index: None,
                _resolved_frame_counter: 0,
                _total_gpu_ms: 0.0,
                _total_gpu_max_ms: 0.0,
                _total_peak_frame: 0,
                _pass_stats: HashMap::new(),
            }),
        }
    }

    pub fn is_supported(&self) -> bool {
        self._supported
    }

    pub fn destroy(&mut self, device: &Device) {
        let mut state = self._state.borrow_mut();
        for slot in state._slots.drain(..) {
            if slot._query_pool != vk::QueryPool::null() {
                unsafe {
                    device.destroy_query_pool(slot._query_pool, None);
                }
            }
        }
        state._active_frame_index = None;
        state._pass_stats.clear();
        self._supported = false;
    }

    pub fn reset_pending(&self) {
        let mut state = self._state.borrow_mut();
        for slot in state._slots.iter_mut() {
            slot._recorded_scopes.clear();
            slot._next_query_index = 0;
            slot._has_submitted_data = false;
        }
        state._active_frame_index = None;
    }

    /// Reads back completed timestamps for `frame_index` right after its fence has signaled (zero stall).
    pub fn resolve_frame_results(&self, device: &Device, frame_index: usize) {
        if !self._supported {
            return;
        }
        let mut state = self._state.borrow_mut();
        let Some(slot) = state._slots.get_mut(frame_index) else {
            return;
        };
        if !slot._has_submitted_data || slot._next_query_index < 2 {
            return;
        }
        let query_count = slot._next_query_index as usize;
        let query_pool = slot._query_pool;
        let frame_begin_query = slot._frame_begin_query as usize;
        let frame_end_query = slot._frame_end_query as usize;
        let scopes: Vec<RecordedGpuScope> = slot._recorded_scopes.clone();
        slot._has_submitted_data = false;

        let mut raw_results: Vec<[u64; 2]> = vec![[0u64, 0u64]; query_count];
        let query_result = unsafe {
            device.get_query_pool_results::<[u64; 2]>(
                query_pool,
                0,
                &mut raw_results,
                vk::QueryResultFlags::TYPE_64 | vk::QueryResultFlags::WITH_AVAILABILITY,
            )
        };
        match query_result {
            Ok(()) | Err(vk::Result::NOT_READY) => {}
            Err(err) => {
                log::warn!("GpuProfiler: get_query_pool_results failed: {:?}", err);
                return;
            }
        }

        let mut total_ms = None;
        if frame_end_query < raw_results.len() {
            let [begin_ticks, begin_avail] = raw_results[frame_begin_query];
            let [end_ticks, end_avail] = raw_results[frame_end_query];
            if begin_avail != 0 && end_avail != 0 {
                let ms = timestamp_ticks_to_ms(begin_ticks, end_ticks, self._timestamp_mask, self._timestamp_period_ns);
                if ms.is_finite() && ms >= 0.0 && ms < 10_000.0 {
                    total_ms = Some(ms);
                }
            }
        }

        let mut scope_samples: Vec<(&'static str, f64)> = Vec::with_capacity(scopes.len());
        for scope in scopes.iter() {
            let b = scope._begin_query as usize;
            let e = scope._end_query as usize;
            if b < raw_results.len() && e < raw_results.len() {
                let [begin_ticks, begin_avail] = raw_results[b];
                let [end_ticks, end_avail] = raw_results[e];
                if begin_avail != 0 && end_avail != 0 {
                    let ms =
                        timestamp_ticks_to_ms(begin_ticks, end_ticks, self._timestamp_mask, self._timestamp_period_ns);
                    if ms.is_finite() && ms >= 0.0 && ms < 10_000.0 {
                        scope_samples.push((scope._name, ms));
                    }
                }
            }
        }

        state.ingest_frame_samples(total_ms, &scope_samples);
    }

    pub fn begin_frame(&self, device: &Device, command_buffer: vk::CommandBuffer, frame_index: usize, enabled: bool) {
        if !self._supported {
            return;
        }
        let mut state = self._state.borrow_mut();
        if !enabled {
            state._active_frame_index = None;
            return;
        }
        let Some(slot) = state._slots.get_mut(frame_index) else {
            state._active_frame_index = None;
            return;
        };
        slot._recorded_scopes.clear();
        slot._frame_begin_query = 0;
        slot._frame_end_query = 1;
        slot._next_query_index = 2;
        slot._has_submitted_data = false;

        unsafe {
            device.cmd_reset_query_pool(command_buffer, slot._query_pool, 0, MAX_GPU_TIMESTAMP_QUERIES);
            device.cmd_write_timestamp(
                command_buffer,
                vk::PipelineStageFlags::TOP_OF_PIPE,
                slot._query_pool,
                slot._frame_begin_query,
            );
        }
        state._active_frame_index = Some(frame_index);
    }

    pub fn end_frame(&self, device: &Device, command_buffer: vk::CommandBuffer, frame_index: usize) {
        if !self._supported {
            return;
        }
        let mut state = self._state.borrow_mut();
        if state._active_frame_index != Some(frame_index) {
            return;
        }
        if let Some(slot) = state._slots.get_mut(frame_index) {
            unsafe {
                device.cmd_write_timestamp(
                    command_buffer,
                    vk::PipelineStageFlags::BOTTOM_OF_PIPE,
                    slot._query_pool,
                    slot._frame_end_query,
                );
            }
            slot._has_submitted_data = true;
        }
        state._active_frame_index = None;
    }

    pub fn begin_scope<'a>(
        &self,
        device: &'a Device,
        command_buffer: vk::CommandBuffer,
        name: &'static str,
    ) -> ScopedGpuProfile<'a> {
        if !self._supported {
            return ScopedGpuProfile {
                _device: None,
                _query_pool: vk::QueryPool::null(),
                _command_buffer: command_buffer,
                _end_query: 0,
            };
        }
        let mut state = self._state.borrow_mut();
        let Some(frame_index) = state._active_frame_index else {
            return ScopedGpuProfile {
                _device: None,
                _query_pool: vk::QueryPool::null(),
                _command_buffer: command_buffer,
                _end_query: 0,
            };
        };
        let Some(slot) = state._slots.get_mut(frame_index) else {
            return ScopedGpuProfile {
                _device: None,
                _query_pool: vk::QueryPool::null(),
                _command_buffer: command_buffer,
                _end_query: 0,
            };
        };
        if slot._next_query_index + 2 > MAX_GPU_TIMESTAMP_QUERIES {
            return ScopedGpuProfile {
                _device: None,
                _query_pool: vk::QueryPool::null(),
                _command_buffer: command_buffer,
                _end_query: 0,
            };
        }

        let begin_query = slot._next_query_index;
        let end_query = begin_query + 1;
        slot._next_query_index += 2;
        slot._recorded_scopes.push(RecordedGpuScope {
            _name: name,
            _begin_query: begin_query,
            _end_query: end_query,
        });
        let query_pool = slot._query_pool;

        unsafe {
            device.cmd_write_timestamp(
                command_buffer,
                vk::PipelineStageFlags::BOTTOM_OF_PIPE,
                query_pool,
                begin_query,
            );
        }

        ScopedGpuProfile {
            _device: Some(device),
            _query_pool: query_pool,
            _command_buffer: command_buffer,
            _end_query: end_query,
        }
    }

    pub fn get_snapshot(&self) -> GpuProfileSnapshot {
        let state = self._state.borrow();
        let mut passes: Vec<GpuPassTiming> = state._pass_stats.values().cloned().collect();
        let total = state._total_gpu_ms;
        for pass in passes.iter_mut() {
            pass._percent_of_total = if total > 1e-5 {
                (pass._avg_ms / total) * 100.0
            } else {
                0.0
            };
        }
        passes.sort_by(|a, b| b._avg_ms.total_cmp(&a._avg_ms).then_with(|| a._name.cmp(b._name)));

        GpuProfileSnapshot {
            _supported: self._supported,
            _total_gpu_ms: state._total_gpu_ms,
            _total_gpu_max_ms: state._total_gpu_max_ms,
            _passes: passes,
        }
    }

    pub fn format_report(&self, cpu_frame_ms: f64, max_rows: usize) -> Vec<String> {
        let snapshot = self.get_snapshot();
        if !snapshot._supported {
            return vec!["GPU Profiler: Unsupported on this Vulkan device".to_string()];
        }
        let mut lines = Vec::with_capacity(snapshot._passes.len().min(max_rows) + 2);
        let gpu_ratio = if cpu_frame_ms > 1e-4 {
            (snapshot._total_gpu_ms / cpu_frame_ms) * 100.0
        } else {
            0.0
        };
        lines.push(format!(
            "=== GPU Profiler [F3:Toggle | F4:Log] Total: {:.2}ms (max {:.2}ms | {:.0}% of {:.2}ms frame) ===",
            snapshot._total_gpu_ms, snapshot._total_gpu_max_ms, gpu_ratio, cpu_frame_ms
        ));
        if snapshot._passes.is_empty() {
            lines.push("  (warming up GPU timestamps...)".to_string());
            return lines;
        }
        for (idx, pass) in snapshot._passes.iter().take(max_rows).enumerate() {
            lines.push(format!(
                "  #{:02} {:<22}: {:5.2}ms ({:4.1}%) [max {:5.2}ms]",
                idx + 1,
                pass._name,
                pass._avg_ms,
                pass._percent_of_total,
                pass._max_ms
            ));
        }
        lines
    }
}

impl GpuProfilerState {
    fn ingest_frame_samples(&mut self, total_ms: Option<f64>, scope_samples: &[(&'static str, f64)]) {
        self._resolved_frame_counter = self._resolved_frame_counter.saturating_add(1);
        let frame_no = self._resolved_frame_counter;

        if let Some(ms) = total_ms {
            if self._total_gpu_ms == 0.0 {
                self._total_gpu_ms = ms;
                self._total_gpu_max_ms = ms;
                self._total_peak_frame = frame_no;
            } else {
                self._total_gpu_ms = self._total_gpu_ms * (1.0 - GPU_PROFILE_EMA_ALPHA) + ms * GPU_PROFILE_EMA_ALPHA;
                if ms >= self._total_gpu_max_ms
                    || frame_no.saturating_sub(self._total_peak_frame) > GPU_PROFILE_PEAK_HOLD_FRAMES
                {
                    self._total_gpu_max_ms = ms;
                    self._total_peak_frame = frame_no;
                }
            }
        }

        // Accumulate duplicate scope names within the same frame before EMA update
        let mut frame_totals: HashMap<&'static str, f64> = HashMap::with_capacity(scope_samples.len());
        for &(name, ms) in scope_samples {
            *frame_totals.entry(name).or_insert(0.0) += ms;
        }

        for (name, ms) in frame_totals {
            match self._pass_stats.get_mut(name) {
                Some(entry) => {
                    entry._last_ms = ms;
                    entry._avg_ms = entry._avg_ms * (1.0 - GPU_PROFILE_EMA_ALPHA) + ms * GPU_PROFILE_EMA_ALPHA;
                    if ms >= entry._max_ms || frame_no.saturating_sub(entry._peak_frame) > GPU_PROFILE_PEAK_HOLD_FRAMES
                    {
                        entry._max_ms = ms;
                        entry._peak_frame = frame_no;
                    }
                    entry._last_seen_frame = frame_no;
                }
                None => {
                    self._pass_stats.insert(
                        name,
                        GpuPassTiming {
                            _name: name,
                            _last_ms: ms,
                            _avg_ms: ms,
                            _max_ms: ms,
                            _percent_of_total: 0.0,
                            _last_seen_frame: frame_no,
                            _peak_frame: frame_no,
                        },
                    );
                }
            }
        }

        self._pass_stats.retain(|_, stat| frame_no.saturating_sub(stat._last_seen_frame) <= GPU_PROFILE_STALE_FRAMES);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_timestamp_tick_delta_wraparound_and_mask() {
        assert_eq!(compute_timestamp_mask(0), 0);
        assert_eq!(compute_timestamp_mask(32), 0xFFFF_FFFF);
        assert_eq!(compute_timestamp_mask(36), 0xF_FFFF_FFFF);
        assert_eq!(compute_timestamp_mask(64), u64::MAX);

        // Normal delta: 1_000_000 ticks at 1 ns/tick == 1.0 ms
        let ms = timestamp_ticks_to_ms(500_000, 1_500_000, compute_timestamp_mask(64), 1.0);
        assert!((ms - 1.0).abs() < 1e-6);

        // 32-bit counter wraparound: start near u32::MAX, end wrapped past 0
        let mask32 = compute_timestamp_mask(32);
        let wrapped_ms = timestamp_ticks_to_ms(0xFFFF_FF00, 0x0000_0100, mask32, 1000.0);
        // delta = 0x200 = 512 ticks * 1000 ns = 0.512 ms
        assert!((wrapped_ms - 0.512).abs() < 1e-6);
    }

    #[test]
    fn test_gpu_profiler_ema_sorting_and_stale_eviction() {
        let profiler = GpuProfiler {
            _supported: true,
            _timestamp_period_ns: 1.0,
            _timestamp_mask: u64::MAX,
            _state: RefCell::new(GpuProfilerState {
                _slots: Vec::new(),
                _active_frame_index: None,
                _resolved_frame_counter: 0,
                _total_gpu_ms: 0.0,
                _total_gpu_max_ms: 0.0,
                _total_peak_frame: 0,
                _pass_stats: HashMap::new(),
            }),
        };

        profiler
            ._state
            .borrow_mut()
            .ingest_frame_samples(Some(10.0), &[("GBuffer", 2.0), ("Atmosphere", 5.0), ("ShadowCSM", 3.0)]);

        let snap = profiler.get_snapshot();
        assert!((snap._total_gpu_ms - 10.0).abs() < 1e-6);
        assert_eq!(snap._passes.len(), 3);
        assert_eq!(snap._passes[0]._name, "Atmosphere");
        assert_eq!(snap._passes[1]._name, "ShadowCSM");
        assert_eq!(snap._passes[2]._name, "GBuffer");
        assert!((snap._passes[0]._percent_of_total - 50.0).abs() < 1e-4);

        // Advance past stale threshold without "ShadowCSM"
        for _ in 0..=GPU_PROFILE_STALE_FRAMES {
            profiler._state.borrow_mut().ingest_frame_samples(Some(8.0), &[("GBuffer", 3.0), ("Atmosphere", 4.0)]);
        }
        let snap2 = profiler.get_snapshot();
        assert_eq!(snap2._passes.len(), 2);
        assert!(snap2._passes.iter().all(|p| p._name != "ShadowCSM"));
    }
}
