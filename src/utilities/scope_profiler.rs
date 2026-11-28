use std::collections::HashMap;
use std::ops::Drop;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Mutex, OnceLock};
use std::time::Instant;

pub static TIME_PROFILER: OnceLock<Mutex<HashMap<String, f64>>> = OnceLock::new();

pub struct ScopeTimer {
    _label: String,
    _start: Instant,
}

impl ScopeTimer {
    pub fn new(label: &str) -> ScopeTimer {
        ScopeTimer {
            _label: label.to_string(),
            _start: Instant::now(),
        }
    }
}

impl Drop for ScopeTimer {
    fn drop(&mut self) {
        let mut duration = self._start.elapsed().as_secs_f64() * 1000.0;
        let time_profiler_mutex = TIME_PROFILER.get_or_init(|| Mutex::new(HashMap::new()));
        if let Ok(mut time_profiler) = time_profiler_mutex.lock() {
            if let Some(duration_prev) = time_profiler.get(&self._label) {
                duration += *duration_prev;
            }
            time_profiler.insert(self._label.clone(), duration);
        }
    }
}

const CPU_PROFILE_EMA_ALPHA: f64 = 0.12;
const CPU_PROFILE_STALE_FRAMES: u64 = 90;
const CPU_PROFILE_PEAK_HOLD_FRAMES: u64 = 120;

static CPU_PROFILER_ACTIVE: AtomicBool = AtomicBool::new(false);
static CPU_PROFILER: OnceLock<Mutex<CpuProfilerState>> = OnceLock::new();

#[derive(Clone, Debug)]
pub struct CpuSectionTiming {
    pub _name: &'static str,
    pub _last_ms: f64,
    pub _avg_ms: f64,
    pub _max_ms: f64,
    pub _percent_of_total: f64,
    pub _last_seen_frame: u64,
    pub _peak_frame: u64,
}

#[derive(Clone, Debug, Default)]
pub struct CpuProfileSnapshot {
    pub _total_cpu_ms: f64,
    pub _total_cpu_max_ms: f64,
    pub _sections: Vec<CpuSectionTiming>,
}

#[derive(Default)]
struct CpuProfilerState {
    _frame_start: Option<Instant>,
    _current_frame_samples: HashMap<&'static str, f64>,
    _frame_counter: u64,
    _total_cpu_ms: f64,
    _total_cpu_max_ms: f64,
    _total_peak_frame: u64,
    _section_stats: HashMap<&'static str, CpuSectionTiming>,
}

impl CpuProfilerState {
    fn ingest_frame_samples(&mut self, total_ms: Option<f64>, samples: &HashMap<&'static str, f64>) {
        self._frame_counter = self._frame_counter.saturating_add(1);
        let frame_no = self._frame_counter;

        if let Some(ms) = total_ms {
            if self._total_cpu_ms == 0.0 {
                self._total_cpu_ms = ms;
                self._total_cpu_max_ms = ms;
                self._total_peak_frame = frame_no;
            } else {
                self._total_cpu_ms = self._total_cpu_ms * (1.0 - CPU_PROFILE_EMA_ALPHA) + ms * CPU_PROFILE_EMA_ALPHA;
                if ms >= self._total_cpu_max_ms
                    || frame_no.saturating_sub(self._total_peak_frame) > CPU_PROFILE_PEAK_HOLD_FRAMES
                {
                    self._total_cpu_max_ms = ms;
                    self._total_peak_frame = frame_no;
                }
            }
        }

        for (&name, &ms) in samples.iter() {
            match self._section_stats.get_mut(name) {
                Some(entry) => {
                    entry._last_ms = ms;
                    entry._avg_ms = entry._avg_ms * (1.0 - CPU_PROFILE_EMA_ALPHA) + ms * CPU_PROFILE_EMA_ALPHA;
                    if ms >= entry._max_ms || frame_no.saturating_sub(entry._peak_frame) > CPU_PROFILE_PEAK_HOLD_FRAMES
                    {
                        entry._max_ms = ms;
                        entry._peak_frame = frame_no;
                    }
                    entry._last_seen_frame = frame_no;
                }
                None => {
                    self._section_stats.insert(
                        name,
                        CpuSectionTiming {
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

        self._section_stats
            .retain(|_, stat| frame_no.saturating_sub(stat._last_seen_frame) <= CPU_PROFILE_STALE_FRAMES);
    }

    fn build_snapshot(&self) -> CpuProfileSnapshot {
        let mut sections: Vec<CpuSectionTiming> = self._section_stats.values().cloned().collect();
        let total = self._total_cpu_ms;
        for section in sections.iter_mut() {
            section._percent_of_total = if total > 1e-5 {
                (section._avg_ms / total) * 100.0
            } else {
                0.0
            };
        }
        sections.sort_by(|a, b| b._avg_ms.total_cmp(&a._avg_ms).then_with(|| a._name.cmp(b._name)));

        CpuProfileSnapshot {
            _total_cpu_ms: self._total_cpu_ms,
            _total_cpu_max_ms: self._total_cpu_max_ms,
            _sections: sections,
        }
    }
}

pub struct ScopedCpuProfile {
    _name: &'static str,
    _start: Option<Instant>,
}

impl Drop for ScopedCpuProfile {
    fn drop(&mut self) {
        if let Some(start) = self._start {
            let elapsed_ms = start.elapsed().as_secs_f64() * 1000.0;
            if let Some(mutex) = CPU_PROFILER.get() {
                if let Ok(mut state) = mutex.lock() {
                    *state._current_frame_samples.entry(self._name).or_insert(0.0) += elapsed_ms;
                }
            }
        }
    }
}

#[inline]
pub fn cpu_profile_scope(name: &'static str) -> ScopedCpuProfile {
    if CPU_PROFILER_ACTIVE.load(Ordering::Relaxed) {
        ScopedCpuProfile {
            _name: name,
            _start: Some(Instant::now()),
        }
    } else {
        ScopedCpuProfile {
            _name: name,
            _start: None,
        }
    }
}

pub fn cpu_profiler_begin_frame(enabled: bool) {
    CPU_PROFILER_ACTIVE.store(enabled, Ordering::Relaxed);
    if !enabled {
        return;
    }
    let mutex = CPU_PROFILER.get_or_init(|| Mutex::new(CpuProfilerState::default()));
    if let Ok(mut state) = mutex.lock() {
        state._current_frame_samples.clear();
        state._frame_start = Some(Instant::now());
    }
}

pub fn cpu_profiler_end_frame() {
    if !CPU_PROFILER_ACTIVE.load(Ordering::Relaxed) {
        return;
    }
    if let Some(mutex) = CPU_PROFILER.get() {
        if let Ok(mut state) = mutex.lock() {
            let total_ms = state._frame_start.take().map(|start| start.elapsed().as_secs_f64() * 1000.0);
            let samples = std::mem::take(&mut state._current_frame_samples);
            state.ingest_frame_samples(total_ms, &samples);
        }
    }
}

pub fn cpu_profiler_get_snapshot() -> CpuProfileSnapshot {
    if let Some(mutex) = CPU_PROFILER.get() {
        if let Ok(state) = mutex.lock() {
            return state.build_snapshot();
        }
    }
    CpuProfileSnapshot::default()
}

pub fn cpu_profiler_format_report(frame_ms: f64, max_rows: usize) -> Vec<String> {
    let snapshot = cpu_profiler_get_snapshot();
    let mut lines = Vec::with_capacity(snapshot._sections.len().min(max_rows) + 2);
    let cpu_ratio = if frame_ms > 1e-4 {
        (snapshot._total_cpu_ms / frame_ms) * 100.0
    } else {
        0.0
    };
    lines.push(format!(
        "=== CPU Profiler [F3:Toggle | F4:Log] Total: {:.2}ms (max {:.2}ms | {:.0}% of {:.2}ms frame) ===",
        snapshot._total_cpu_ms, snapshot._total_cpu_max_ms, cpu_ratio, frame_ms
    ));
    if snapshot._sections.is_empty() {
        lines.push("  (warming up CPU samples...)".to_string());
        return lines;
    }
    for (idx, section) in snapshot._sections.iter().take(max_rows).enumerate() {
        lines.push(format!(
            "  #{:02} {:<22}: {:5.2}ms ({:4.1}%) [max {:5.2}ms]",
            idx + 1,
            section._name,
            section._avg_ms,
            section._percent_of_total,
            section._max_ms
        ));
    }
    lines
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_cpu_profiler_ema_sorting_and_stale_eviction() {
        let mut state = CpuProfilerState::default();
        let mut frame1 = HashMap::new();
        frame1.insert("Game.Characters", 2.5);
        frame1.insert("VkFenceWait", 5.0);
        frame1.insert("Scene.GatherElements", 1.5);
        state.ingest_frame_samples(Some(10.0), &frame1);

        let snap1 = state.build_snapshot();
        assert!((snap1._total_cpu_ms - 10.0).abs() < 1e-6);
        assert_eq!(snap1._sections.len(), 3);
        assert_eq!(snap1._sections[0]._name, "VkFenceWait");
        assert_eq!(snap1._sections[1]._name, "Game.Characters");
        assert_eq!(snap1._sections[2]._name, "Scene.GatherElements");
        assert!((snap1._sections[0]._percent_of_total - 50.0).abs() < 1e-4);

        // Advance past stale threshold without "Scene.GatherElements"
        let mut frame_n = HashMap::new();
        frame_n.insert("VkFenceWait", 4.0);
        frame_n.insert("Game.Characters", 3.0);
        for _ in 0..=CPU_PROFILE_STALE_FRAMES {
            state.ingest_frame_samples(Some(8.0), &frame_n);
        }

        let snap2 = state.build_snapshot();
        assert_eq!(snap2._sections.len(), 2);
        assert!(snap2._sections.iter().all(|s| s._name != "Scene.GatherElements"));
    }
}
