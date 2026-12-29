use nalgebra::Vector3;
use rand::RngExt;
use sdl2::mixer::{AUDIO_S16LSB, Channel, Chunk, DEFAULT_CHANNELS, InitFlag, Sdl2MixerContext};
use sdl2::{self, AudioSubsystem, Sdl};
use serde::{Deserialize, Serialize};
use std::collections::{HashMap, HashSet};
use std::fmt;
use std::rc::Rc;
use std::time::{Duration, Instant};

const PENDING_AUDIO_PLAY_TTL_MS: u64 = 2500;
const MAX_PENDING_AUDIO_PLAYS: usize = 64;

use crate::constants::{
    AUDIO_3D_DEDUP_CELL_SIZE, DEFAULT_AUDIO_3D_MAX_DISTANCE, DEFAULT_AUDIO_3D_MIN_DISTANCE, DEFAULT_AUDIO_VOLUME,
    MAX_AUDIO_CHANNEL_COUNT, MAX_AUDIO_VOLUME,
};
use crate::core::engine_service_locator::get_engine_resources_mut;
use crate::resource::async_loader::LoadPriority;
use crate::resource::resource::ResourceData;
use crate::utilities::system::{RcRefCell, newRcRefCell};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum AudioLoop {
    ONCE,
    SOME(i32),
    LOOP,
}

impl AudioLoop {
    fn to_sdl_loops(self) -> i32 {
        match self {
            AudioLoop::ONCE => 0,
            AudioLoop::SOME(x) => 0.max(x - 1),
            AudioLoop::LOOP => -1,
        }
    }

    fn load_priority(self) -> LoadPriority {
        match self {
            AudioLoop::ONCE | AudioLoop::SOME(_) => LoadPriority::Critical,
            AudioLoop::LOOP => LoadPriority::High,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct AudioSpatialData {
    pub _world_position: Vector3<f32>,
    pub _min_distance: f32,
    pub _max_distance: f32,
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct AudioListener3D {
    pub _position: Vector3<f32>,
    pub _front: Vector3<f32>,
    pub _right: Vector3<f32>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct SpatialAttenuation {
    pub _angle: i16,
    pub _distance: u8,
    pub _is_culled: bool,
}

impl Default for AudioListener3D {
    fn default() -> Self {
        Self {
            _position: Vector3::zeros(),
            _front: Vector3::new(0.0, 0.0, 1.0),
            _right: Vector3::new(1.0, 0.0, 0.0),
        }
    }
}

impl AudioListener3D {
    pub fn set_transform(&mut self, position: &Vector3<f32>, front: &Vector3<f32>, right: &Vector3<f32>) {
        self._position.copy_from(position);
        let front_norm = front.norm();
        if front_norm > f32::EPSILON {
            self._front = front / front_norm;
        }
        let right_norm = right.norm();
        if right_norm > f32::EPSILON {
            self._right = right / right_norm;
        }
    }

    pub fn compute_spatial_attenuation(
        &self,
        source_position: &Vector3<f32>,
        min_distance: f32,
        max_distance: f32,
    ) -> SpatialAttenuation {
        let to_source = source_position - self._position;
        let distance = to_source.norm();
        let min_dist = min_distance.max(0.0);
        let max_dist = max_distance.max(min_dist + 0.001);

        if distance >= max_dist {
            return SpatialAttenuation {
                _angle: 0,
                _distance: 255,
                _is_culled: true,
            };
        }

        let sdl_distance = if distance <= min_dist {
            0
        } else {
            let ratio = ((distance - min_dist) / (max_dist - min_dist)).clamp(0.0, 1.0);
            (ratio * 255.0).round().clamp(0.0, 255.0) as u8
        };

        // Compute azimuth angle in SDL_mixer convention: 0 = front, 90 = right, 180 = back, 270 = left
        let front_dot = to_source.dot(&self._front);
        let right_dot = to_source.dot(&self._right);
        let horizontal_len_sq = front_dot * front_dot + right_dot * right_dot;
        let angle = if horizontal_len_sq <= 1e-6 {
            0
        } else {
            (right_dot.atan2(front_dot).to_degrees().rem_euclid(360.0).round() as i16) % 360
        };

        SpatialAttenuation {
            _angle: angle,
            _distance: sdl_distance,
            _is_culled: false,
        }
    }
}

pub struct AudioData {
    pub _audio_name: String,
    pub _sound_chunk: Chunk,
}

#[derive(Serialize, Deserialize, Default)]
#[serde(default)]
pub struct AudioBankCreateInfo {
    pub _audio_names: Vec<String>,
}

pub struct AudioBankData {
    pub _audio_bank_name: String,
    pub _audio_data_list: Vec<RcRefCell<AudioData>>,
}

const MAX_PENDING_LOOP_PLAYS: usize = 64;

#[derive(Clone)]
pub struct AudioInstance {
    pub _audio_data: Option<RcRefCell<AudioData>>,
    pub _channel: Result<Channel, String>,
    pub _volume: Option<f32>,
    pub _spatial: Option<AudioSpatialData>,
    pub _is_pending_async: bool,
    pub _is_cancelled: bool,
}

#[derive(Clone)]
struct PendingAudioPlay {
    pub _is_bank: bool,
    pub _is_unique: bool,
    pub _unique_min_interval_sec: Option<f32>,
    pub _resource_name: String,
    pub _instance: RcRefCell<AudioInstance>,
    pub _expires_at: Instant,
}

#[derive(Clone)]
struct PendingLoopPlay {
    pub _is_bank: bool,
    pub _is_unique: bool,
    pub _audio_loop: AudioLoop,
    pub _resource_name: String,
    pub _instance: RcRefCell<AudioInstance>,
}

pub struct AudioManager {
    pub _audio_instances: HashMap<i32, RcRefCell<AudioInstance>>,
    pub _unique_audio_instances: HashMap<String, RcRefCell<AudioInstance>>,
    pub _unique_audio_last_played_at: HashMap<String, Instant>,
    pub _bgm_audio_bank_name: Option<String>,
    pub _bgm_audio_bank_data: Option<RcRefCell<AudioBankData>>,
    pub _bgm_audio_instance: Option<RcRefCell<AudioInstance>>,
    pub _bgm_volume: Option<f32>,
    _bgm_rest_interval_sec: (f32, f32),
    _bgm_next_play_at: Option<Instant>,
    _last_bgm_audio_name: Option<String>,
    _pending_bgm: Option<(String, Option<f32>)>,
    pub _played_audio_names_per_frame: HashSet<String>,
    _pending_audio_plays: Vec<PendingAudioPlay>,
    _pending_loop_plays: Vec<PendingLoopPlay>,
    pub _audio_subsystem: AudioSubsystem,
    pub _mixer_context: Sdl2MixerContext,
    pub _volume: i32,
    pub _listener: AudioListener3D,
}

// impl fmt::Debug for AudioData {
//     fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
//         write!(f, "{:?}: {:?}", self._audio_name, self._sound_chunk.raw)
//     }
// }
//
// impl Clone for AudioData {
//     fn clone(&self) -> Self {
//         AudioData {
//             _audio_name: self._audio_name.clone(),
//             _sound_chunk: Chunk {
//                 raw: self._sound_chunk.raw.clone(),
//                 owned: self._sound_chunk.owned,
//             },
//         }
//     }
// }

impl fmt::Debug for AudioBankData {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "{:?}: {:?}", self._audio_bank_name, self._audio_data_list.len())
    }
}

impl AudioInstance {
    pub fn play_audio_instance(
        audio_data: &RcRefCell<AudioData>,
        audio_loop: AudioLoop,
        audio_volume: Option<f32>,
        spatial: Option<AudioSpatialData>,
    ) -> RcRefCell<AudioInstance> {
        let sdl_loops = audio_loop.to_sdl_loops();
        let chunk = &audio_data.borrow()._sound_chunk;

        newRcRefCell(AudioInstance {
            _audio_data: Some(audio_data.clone()),
            _channel: Channel::all().play(chunk, sdl_loops),
            _volume: audio_volume,
            _spatial: spatial,
            _is_pending_async: false,
            _is_cancelled: false,
        })
    }

    pub fn new_pending(audio_volume: Option<f32>, spatial: Option<AudioSpatialData>) -> RcRefCell<AudioInstance> {
        newRcRefCell(AudioInstance {
            _audio_data: None,
            _channel: Err(String::from("PendingAsyncLoad")),
            _volume: audio_volume,
            _spatial: spatial,
            _is_pending_async: true,
            _is_cancelled: false,
        })
    }
}

impl AudioManager {
    pub fn create_audio_manager(sdl: &Sdl) -> Box<AudioManager> {
        log::info!("create_audio_manager");
        let audio_subsystem = sdl.audio().expect("failed to sdl.audio");
        let frequency = 44_100;
        let format = AUDIO_S16LSB; // signed 16 bit samples, in little-endian byte order
        let channels = DEFAULT_CHANNELS; // Stereo
        let chunk_size = 1_024;
        let result = sdl2::mixer::open_audio(frequency, format, channels, chunk_size);
        // NOTE: InitFlag::MOD support error on SteamDeck
        let mixer_context = sdl2::mixer::init(InitFlag::MP3 | InitFlag::FLAC | /*InitFlag::MOD |*/ InitFlag::OGG)
            .expect("sdl2::mixer::init");
        let channel_count = sdl2::mixer::allocate_channels(MAX_AUDIO_CHANNEL_COUNT);

        // audio debug info
        {
            log::info!("\tsdl2::mixer::open_audio: {:?}", result.unwrap());
            log::info!("\tsdl2::mixer::allocate_channels: {}", channel_count);
            log::info!("\tsdl2::mixer::linked version: {}", sdl2::mixer::get_linked_version());
            let n = sdl2::mixer::get_chunk_decoders_number();
            log::info!("\tavailable chunk(sample) decoders: {}", n);
            for i in 0..n {
                log::info!("\t\tdecoder {} => {}", i, sdl2::mixer::get_chunk_decoder(i));
            }
            let n = sdl2::mixer::get_music_decoders_number();
            log::info!("\tavailable music decoders: {}", n);
            for i in 0..n {
                log::info!("\t\tdecoder {} => {}", i, sdl2::mixer::get_music_decoder(i));
            }
            log::info!("\tquery spec => {:?}", sdl2::mixer::query_spec());
        }

        Box::new(AudioManager {
            _audio_instances: HashMap::new(),
            _unique_audio_instances: HashMap::new(),
            _unique_audio_last_played_at: HashMap::new(),
            _bgm_audio_bank_name: None,
            _bgm_audio_bank_data: None,
            _bgm_audio_instance: None,
            _bgm_volume: None,
            _bgm_rest_interval_sec: (0.0, 0.0),
            _bgm_next_play_at: None,
            _last_bgm_audio_name: None,
            _pending_bgm: None,
            _played_audio_names_per_frame: HashSet::new(),
            _pending_audio_plays: Vec::new(),
            _pending_loop_plays: Vec::new(),
            _audio_subsystem: audio_subsystem,
            _mixer_context: mixer_context,
            _volume: DEFAULT_AUDIO_VOLUME,
            _listener: AudioListener3D::default(),
        })
    }

    pub fn set_listener(&mut self, position: &Vector3<f32>, front: &Vector3<f32>, right: &Vector3<f32>) {
        self._listener.set_transform(position, front, right);
    }

    pub fn get_listener(&self) -> &AudioListener3D {
        &self._listener
    }

    pub fn initialize_audio_manager(&mut self) {
        // example) self._bgm = self.play_audio("default", AudioLoop::LOOP, None);
    }

    pub fn destroy_audio_manager(&mut self) {
        sdl2::mixer::Music::halt();
        for (_key, audio) in self._audio_instances.iter() {
            let channel = &audio.borrow()._channel;
            if channel.is_ok() {
                channel.as_ref().unwrap().halt();
            }
        }
        self._audio_instances.clear();
        self._unique_audio_instances.clear();
        self._unique_audio_last_played_at.clear();
        self._played_audio_names_per_frame.clear();
        self._bgm_audio_bank_name = None;
        self._bgm_audio_bank_data = None;
        self._bgm_audio_instance = None;
        self._pending_bgm = None;
        for req in self._pending_audio_plays.drain(..) {
            let mut inst = req._instance.borrow_mut();
            inst._is_pending_async = false;
            inst._is_cancelled = true;
        }
        for req in self._pending_loop_plays.drain(..) {
            let mut inst = req._instance.borrow_mut();
            inst._is_pending_async = false;
            inst._is_cancelled = true;
        }
    }

    fn push_pending_oneshot_to_queue(
        queue: &mut Vec<PendingAudioPlay>,
        is_bank: bool,
        is_unique: bool,
        unique_min_interval_sec: Option<f32>,
        resource_name: &str,
        audio_volume: Option<f32>,
        spatial: Option<AudioSpatialData>,
    ) -> Option<RcRefCell<AudioInstance>> {
        let now = Instant::now();
        queue.retain(|p| {
            let inst = p._instance.borrow();
            !inst._is_cancelled && now < p._expires_at
        });
        if is_unique {
            // Keep only the earliest pending playback request for this unique sound key.
            if queue.iter().any(|p| p._is_unique && p._is_bank == is_bank && p._resource_name == resource_name) {
                return None;
            }
        } else {
            let target_key = Self::make_dedup_key(resource_name, spatial);
            if queue.iter().any(|p| {
                p._is_bank == is_bank
                    && Self::make_dedup_key(&p._resource_name, p._instance.borrow()._spatial) == target_key
            }) {
                return None;
            }
        }
        if queue.len() >= MAX_PENDING_AUDIO_PLAYS {
            return None;
        }
        let instance = AudioInstance::new_pending(audio_volume, spatial);
        queue.push(PendingAudioPlay {
            _is_bank: is_bank,
            _is_unique: is_unique,
            _unique_min_interval_sec: unique_min_interval_sec,
            _resource_name: resource_name.to_string(),
            _instance: instance.clone(),
            _expires_at: now + Duration::from_millis(PENDING_AUDIO_PLAY_TTL_MS),
        });
        Some(instance)
    }

    fn enqueue_pending_oneshot(
        &mut self,
        is_bank: bool,
        is_unique: bool,
        unique_min_interval_sec: Option<f32>,
        resource_name: &str,
        audio_volume: Option<f32>,
        spatial: Option<AudioSpatialData>,
    ) -> Option<RcRefCell<AudioInstance>> {
        Self::push_pending_oneshot_to_queue(
            &mut self._pending_audio_plays,
            is_bank,
            is_unique,
            unique_min_interval_sec,
            resource_name,
            audio_volume,
            spatial,
        )
    }

    fn push_pending_loop_to_queue(
        queue: &mut Vec<PendingLoopPlay>,
        is_bank: bool,
        is_unique: bool,
        audio_loop: AudioLoop,
        resource_name: &str,
        audio_volume: Option<f32>,
        spatial: Option<AudioSpatialData>,
    ) -> Option<RcRefCell<AudioInstance>> {
        queue.retain(|p| !p._instance.borrow()._is_cancelled);
        if queue.len() >= MAX_PENDING_LOOP_PLAYS {
            return None;
        }
        let instance = AudioInstance::new_pending(audio_volume, spatial);
        queue.push(PendingLoopPlay {
            _is_bank: is_bank,
            _is_unique: is_unique,
            _audio_loop: audio_loop,
            _resource_name: resource_name.to_string(),
            _instance: instance.clone(),
        });
        Some(instance)
    }

    fn enqueue_pending_loop(
        &mut self,
        is_bank: bool,
        is_unique: bool,
        audio_loop: AudioLoop,
        resource_name: &str,
        audio_volume: Option<f32>,
        spatial: Option<AudioSpatialData>,
    ) -> Option<RcRefCell<AudioInstance>> {
        let instance = Self::push_pending_loop_to_queue(
            &mut self._pending_loop_plays,
            is_bank,
            is_unique,
            audio_loop,
            resource_name,
            audio_volume,
            spatial,
        )?;
        if is_unique {
            self._unique_audio_instances.insert(resource_name.to_string(), instance.clone());
            self._unique_audio_last_played_at.insert(resource_name.to_string(), Instant::now());
        }
        Some(instance)
    }

    fn is_unique_cooldown_active(last_played_at: Option<Instant>, now: Instant, min_interval_sec: f32) -> bool {
        if min_interval_sec <= 0.0 {
            return false;
        }
        last_played_at
            .is_some_and(|prev| now.saturating_duration_since(prev) < Duration::from_secs_f32(min_interval_sec))
    }

    fn is_unique_audio_playing(&mut self, unique_key: &str) -> bool {
        if let Some(prev_instance) = self._unique_audio_instances.get(unique_key) {
            if self.is_playing_audio_instance(prev_instance) {
                return true;
            }
            self._unique_audio_instances.remove(unique_key);
        }
        false
    }

    fn can_play_unique_audio(&mut self, unique_key: &str, min_interval_sec: Option<f32>) -> bool {
        if let Some(interval_sec) = min_interval_sec.filter(|&sec| sec > 0.0) {
            let last_played_at = self._unique_audio_last_played_at.get(unique_key).copied();
            return !Self::is_unique_cooldown_active(last_played_at, Instant::now(), interval_sec);
        }
        !self.is_unique_audio_playing(unique_key)
    }

    fn apply_channel_volume_and_spatial(
        &self,
        channel: Channel,
        volume: Option<f32>,
        spatial: Option<AudioSpatialData>,
    ) {
        let instance_volume = volume.unwrap_or(1.0);
        if let Some(spatial_data) = spatial {
            let attenuation = self._listener.compute_spatial_attenuation(
                &spatial_data._world_position,
                spatial_data._min_distance,
                spatial_data._max_distance,
            );
            let _ = channel.set_position(attenuation._angle, attenuation._distance);
            let target_volume = if attenuation._is_culled {
                0
            } else {
                (self._volume as f32 * instance_volume) as i32
            };
            channel.set_volume(target_volume);
        } else {
            // Clear any leftover 3D spatial effect from a previous occupant of this reused channel.
            let _ = channel.unset_position();
            channel.set_volume((self._volume as f32 * instance_volume) as i32);
        }
    }

    fn register_audio_instance(&mut self, audio_instance: &RcRefCell<AudioInstance>, volume: Option<f32>) {
        let (channel_result, spatial) = {
            let borrowed = audio_instance.borrow();
            (borrowed._channel.clone(), borrowed._spatial)
        };
        if let Ok(channel) = channel_result {
            self.apply_channel_volume_and_spatial(channel, volume, spatial);
            let Channel(channel_num) = channel;
            self._audio_instances.insert(channel_num, audio_instance.clone());
        }
    }

    fn make_dedup_key(audio_name: &str, spatial: Option<AudioSpatialData>) -> String {
        if let Some(spatial_data) = spatial {
            let cx = (spatial_data._world_position.x / AUDIO_3D_DEDUP_CELL_SIZE).floor() as i32;
            let cz = (spatial_data._world_position.z / AUDIO_3D_DEDUP_CELL_SIZE).floor() as i32;
            format!("{}@{},{}", audio_name, cx, cz)
        } else {
            audio_name.to_string()
        }
    }

    fn play_audio_data_internal(
        &mut self,
        audio_data: &RcRefCell<AudioData>,
        audio_loop: AudioLoop,
        audio_volume: Option<f32>,
        spatial: Option<AudioSpatialData>,
    ) -> Option<RcRefCell<AudioInstance>> {
        self.play_audio_data_with_unique(audio_data, audio_loop, audio_volume, spatial, None)
    }

    fn play_audio_data_with_unique(
        &mut self,
        audio_data: &RcRefCell<AudioData>,
        audio_loop: AudioLoop,
        audio_volume: Option<f32>,
        spatial: Option<AudioSpatialData>,
        unique_key: Option<(&str, Option<f32>)>,
    ) -> Option<RcRefCell<AudioInstance>> {
        if let Some(spatial_data) = spatial {
            let is_oneshot = matches!(audio_loop, AudioLoop::ONCE);
            if is_oneshot {
                let attenuation = self._listener.compute_spatial_attenuation(
                    &spatial_data._world_position,
                    spatial_data._min_distance,
                    spatial_data._max_distance,
                );
                if attenuation._is_culled {
                    return None;
                }
            }
        }

        if let Some((key, min_interval_sec)) = unique_key {
            if !self.can_play_unique_audio(key, min_interval_sec) {
                return None;
            }
        } else {
            let dedup_key = {
                let audio_name = &audio_data.borrow()._audio_name;
                Self::make_dedup_key(audio_name, spatial)
            };
            if self._played_audio_names_per_frame.contains(&dedup_key) {
                return None;
            }
            self._played_audio_names_per_frame.insert(dedup_key);
        }

        let audio_instance = AudioInstance::play_audio_instance(audio_data, audio_loop, audio_volume, spatial);
        self.register_audio_instance(&audio_instance, audio_volume);
        if let Some((key, _)) = unique_key {
            self._unique_audio_instances.insert(key.to_string(), audio_instance.clone());
            self._unique_audio_last_played_at.insert(key.to_string(), Instant::now());
        }
        Some(audio_instance)
    }

    pub fn play_audio_data(
        &mut self,
        audio_data: &RcRefCell<AudioData>,
        audio_loop: AudioLoop,
        audio_volume: Option<f32>,
    ) -> Option<RcRefCell<AudioInstance>> {
        self.play_audio_data_internal(audio_data, audio_loop, audio_volume, None)
    }

    pub fn play_audio_data_3d(
        &mut self,
        audio_data: &RcRefCell<AudioData>,
        audio_loop: AudioLoop,
        audio_volume: Option<f32>,
        world_position: &Vector3<f32>,
        min_distance: Option<f32>,
        max_distance: Option<f32>,
    ) -> Option<RcRefCell<AudioInstance>> {
        let spatial = AudioSpatialData {
            _world_position: *world_position,
            _min_distance: min_distance.unwrap_or(DEFAULT_AUDIO_3D_MIN_DISTANCE),
            _max_distance: max_distance.unwrap_or(DEFAULT_AUDIO_3D_MAX_DISTANCE),
        };
        self.play_audio_data_internal(audio_data, audio_loop, audio_volume, Some(spatial))
    }

    fn enqueue_pending_play(
        &mut self,
        is_bank: bool,
        is_unique: bool,
        unique_min_interval_sec: Option<f32>,
        audio_loop: AudioLoop,
        resource_name: &str,
        audio_volume: Option<f32>,
        spatial: Option<AudioSpatialData>,
    ) -> Option<RcRefCell<AudioInstance>> {
        match audio_loop {
            AudioLoop::ONCE => self.enqueue_pending_oneshot(
                is_bank,
                is_unique,
                unique_min_interval_sec,
                resource_name,
                audio_volume,
                spatial,
            ),
            AudioLoop::LOOP | AudioLoop::SOME(_) => {
                self.enqueue_pending_loop(is_bank, is_unique, audio_loop, resource_name, audio_volume, spatial)
            }
        }
    }

    pub fn play_audio(
        &mut self,
        audio_name: &str,
        audio_loop: AudioLoop,
        audio_volume: Option<f32>,
    ) -> Option<RcRefCell<AudioInstance>> {
        let engine_resources = get_engine_resources_mut();
        if let ResourceData::Audio(audio_data) =
            engine_resources.get_audio_data_async_with_priority(audio_name, audio_loop.load_priority())
        {
            return self.play_audio_data(&audio_data, audio_loop, audio_volume);
        }
        if engine_resources.has_audio_data(audio_name) && !engine_resources.is_audio_data_failed(audio_name) {
            return self.enqueue_pending_play(false, false, None, audio_loop, audio_name, audio_volume, None);
        }
        None
    }

    pub fn play_audio_3d(
        &mut self,
        audio_name: &str,
        audio_loop: AudioLoop,
        audio_volume: Option<f32>,
        world_position: &Vector3<f32>,
        min_distance: Option<f32>,
        max_distance: Option<f32>,
    ) -> Option<RcRefCell<AudioInstance>> {
        let engine_resources = get_engine_resources_mut();
        if let ResourceData::Audio(audio_data) =
            engine_resources.get_audio_data_async_with_priority(audio_name, audio_loop.load_priority())
        {
            return self.play_audio_data_3d(
                &audio_data,
                audio_loop,
                audio_volume,
                world_position,
                min_distance,
                max_distance,
            );
        }
        if engine_resources.has_audio_data(audio_name) && !engine_resources.is_audio_data_failed(audio_name) {
            let spatial = AudioSpatialData {
                _world_position: *world_position,
                _min_distance: min_distance.unwrap_or(DEFAULT_AUDIO_3D_MIN_DISTANCE),
                _max_distance: max_distance.unwrap_or(DEFAULT_AUDIO_3D_MAX_DISTANCE),
            };
            return self.enqueue_pending_play(false, false, None, audio_loop, audio_name, audio_volume, Some(spatial));
        }
        None
    }

    pub fn play_audio_bank(
        &mut self,
        audio_name_bank: &str,
        audio_loop: AudioLoop,
        audio_volume: Option<f32>,
    ) -> Option<RcRefCell<AudioInstance>> {
        let engine_resources = get_engine_resources_mut();
        if let ResourceData::AudioBank(audio_bank_data) =
            engine_resources.get_audio_bank_data_async_with_priority(audio_name_bank, audio_loop.load_priority(), true)
        {
            return self.play_audio_bank_data(&audio_bank_data, audio_loop, audio_volume);
        }
        if engine_resources.has_audio_bank_data(audio_name_bank)
            && !engine_resources.is_audio_bank_data_failed(audio_name_bank)
        {
            return self.enqueue_pending_play(true, false, None, audio_loop, audio_name_bank, audio_volume, None);
        }
        None
    }

    pub fn play_audio_bank_3d(
        &mut self,
        audio_name_bank: &str,
        audio_loop: AudioLoop,
        audio_volume: Option<f32>,
        world_position: &Vector3<f32>,
        min_distance: Option<f32>,
        max_distance: Option<f32>,
    ) -> Option<RcRefCell<AudioInstance>> {
        let engine_resources = get_engine_resources_mut();
        if let ResourceData::AudioBank(audio_bank_data) =
            engine_resources.get_audio_bank_data_async_with_priority(audio_name_bank, audio_loop.load_priority(), true)
        {
            return self.play_audio_bank_data_3d(
                &audio_bank_data,
                audio_loop,
                audio_volume,
                world_position,
                min_distance,
                max_distance,
            );
        }
        if engine_resources.has_audio_bank_data(audio_name_bank)
            && !engine_resources.is_audio_bank_data_failed(audio_name_bank)
        {
            let spatial = AudioSpatialData {
                _world_position: *world_position,
                _min_distance: min_distance.unwrap_or(DEFAULT_AUDIO_3D_MIN_DISTANCE),
                _max_distance: max_distance.unwrap_or(DEFAULT_AUDIO_3D_MAX_DISTANCE),
            };
            return self.enqueue_pending_play(
                true,
                false,
                None,
                audio_loop,
                audio_name_bank,
                audio_volume,
                Some(spatial),
            );
        }
        None
    }

    /// Plays an audio bank as a unique sound.
    /// - When `min_interval_sec` is `Some(sec)` (`sec > 0.0`), new triggers are allowed once `sec` seconds
    ///   have elapsed since the most recent playback start of this bank.
    /// - When `min_interval_sec` is `None` (or `<= 0.0`), new triggers are ignored while the earlier instance is still playing.
    pub fn play_unique_audio_bank(
        &mut self,
        audio_name_bank: &str,
        audio_loop: AudioLoop,
        audio_volume: Option<f32>,
        min_interval_sec: Option<f32>,
    ) -> Option<RcRefCell<AudioInstance>> {
        if !self.can_play_unique_audio(audio_name_bank, min_interval_sec) {
            return None;
        }
        let engine_resources = get_engine_resources_mut();
        if let ResourceData::AudioBank(audio_bank_data) =
            engine_resources.get_audio_bank_data_async_with_priority(audio_name_bank, audio_loop.load_priority(), true)
        {
            if let Some(audio_data) = Self::pick_audio_data_from_bank(&audio_bank_data) {
                return self.play_audio_data_with_unique(
                    &audio_data,
                    audio_loop,
                    audio_volume,
                    None,
                    Some((audio_name_bank, min_interval_sec)),
                );
            }
            return None;
        }
        if engine_resources.has_audio_bank_data(audio_name_bank)
            && !engine_resources.is_audio_bank_data_failed(audio_name_bank)
        {
            return self.enqueue_pending_play(
                true,
                true,
                min_interval_sec,
                audio_loop,
                audio_name_bank,
                audio_volume,
                None,
            );
        }
        None
    }

    /// 3D spatial version of [`Self::play_unique_audio_bank`]. Distant culled sources are ignored
    /// without starting playback or resetting the unique interval timer.
    pub fn play_unique_audio_bank_3d(
        &mut self,
        audio_name_bank: &str,
        audio_loop: AudioLoop,
        audio_volume: Option<f32>,
        world_position: &Vector3<f32>,
        min_distance: Option<f32>,
        max_distance: Option<f32>,
        min_interval_sec: Option<f32>,
    ) -> Option<RcRefCell<AudioInstance>> {
        let spatial = AudioSpatialData {
            _world_position: *world_position,
            _min_distance: min_distance.unwrap_or(DEFAULT_AUDIO_3D_MIN_DISTANCE),
            _max_distance: max_distance.unwrap_or(DEFAULT_AUDIO_3D_MAX_DISTANCE),
        };
        if matches!(audio_loop, AudioLoop::ONCE) {
            let attenuation = self._listener.compute_spatial_attenuation(
                &spatial._world_position,
                spatial._min_distance,
                spatial._max_distance,
            );
            if attenuation._is_culled {
                return None;
            }
        }
        if !self.can_play_unique_audio(audio_name_bank, min_interval_sec) {
            return None;
        }
        let engine_resources = get_engine_resources_mut();
        if let ResourceData::AudioBank(audio_bank_data) =
            engine_resources.get_audio_bank_data_async_with_priority(audio_name_bank, audio_loop.load_priority(), true)
        {
            if let Some(audio_data) = Self::pick_audio_data_from_bank(&audio_bank_data) {
                return self.play_audio_data_with_unique(
                    &audio_data,
                    audio_loop,
                    audio_volume,
                    Some(spatial),
                    Some((audio_name_bank, min_interval_sec)),
                );
            }
            return None;
        }
        if engine_resources.has_audio_bank_data(audio_name_bank)
            && !engine_resources.is_audio_bank_data_failed(audio_name_bank)
        {
            return self.enqueue_pending_play(
                true,
                true,
                min_interval_sec,
                audio_loop,
                audio_name_bank,
                audio_volume,
                Some(spatial),
            );
        }
        None
    }

    fn pick_audio_data_from_bank(audio_bank_data: &RcRefCell<AudioBankData>) -> Option<RcRefCell<AudioData>> {
        let bank = audio_bank_data.borrow();
        let audio_data_count = bank._audio_data_list.len() as u32;
        if 0 < audio_data_count {
            let mut rng = rand::rng();
            let n: u32 = rng.random();
            let audio_data_index: u32 = if 1 < audio_data_count { n % audio_data_count } else { 0 };
            return Some(bank._audio_data_list[audio_data_index as usize].clone());
        }
        None
    }

    pub fn play_audio_bank_data(
        &mut self,
        audio_bank_data: &RcRefCell<AudioBankData>,
        audio_loop: AudioLoop,
        audio_volume: Option<f32>,
    ) -> Option<RcRefCell<AudioInstance>> {
        if let Some(audio_data) = Self::pick_audio_data_from_bank(audio_bank_data) {
            return self.play_audio_data(&audio_data, audio_loop, audio_volume);
        }
        None
    }

    pub fn play_audio_bank_data_3d(
        &mut self,
        audio_bank_data: &RcRefCell<AudioBankData>,
        audio_loop: AudioLoop,
        audio_volume: Option<f32>,
        world_position: &Vector3<f32>,
        min_distance: Option<f32>,
        max_distance: Option<f32>,
    ) -> Option<RcRefCell<AudioInstance>> {
        if let Some(audio_data) = Self::pick_audio_data_from_bank(audio_bank_data) {
            return self.play_audio_data_3d(
                &audio_data,
                audio_loop,
                audio_volume,
                world_position,
                min_distance,
                max_distance,
            );
        }
        None
    }

    pub fn play_audio_resource_data(
        &mut self,
        audio_resource_data: &ResourceData,
        audio_loop: AudioLoop,
        audio_volume: Option<f32>,
    ) -> Option<RcRefCell<AudioInstance>> {
        match audio_resource_data {
            ResourceData::Audio(audio_data) => self.play_audio_data(audio_data, audio_loop, audio_volume),
            ResourceData::AudioBank(audio_bank_data) => {
                self.play_audio_bank_data(audio_bank_data, audio_loop, audio_volume)
            }
            _ => None,
        }
    }

    pub fn play_audio_resource_data_3d(
        &mut self,
        audio_resource_data: &ResourceData,
        audio_loop: AudioLoop,
        audio_volume: Option<f32>,
        world_position: &Vector3<f32>,
        min_distance: Option<f32>,
        max_distance: Option<f32>,
    ) -> Option<RcRefCell<AudioInstance>> {
        match audio_resource_data {
            ResourceData::Audio(audio_data) => self.play_audio_data_3d(
                audio_data,
                audio_loop,
                audio_volume,
                world_position,
                min_distance,
                max_distance,
            ),
            ResourceData::AudioBank(audio_bank_data) => self.play_audio_bank_data_3d(
                audio_bank_data,
                audio_loop,
                audio_volume,
                world_position,
                min_distance,
                max_distance,
            ),
            _ => None,
        }
    }

    pub fn set_audio_instance_position(
        &self,
        audio_instance: &RcRefCell<AudioInstance>,
        world_position: &Vector3<f32>,
    ) {
        let mut borrowed = audio_instance.borrow_mut();
        if let Some(spatial) = borrowed._spatial.as_mut() {
            spatial._world_position.copy_from(world_position);
        }
    }

    pub fn set_bgm_rest_interval(&mut self, min_sec: f32, max_sec: f32) {
        let min = min_sec.max(0.0);
        let max = max_sec.max(min);
        self._bgm_rest_interval_sec = (min, max);
    }

    fn pick_non_repeating_index(count: usize, last_index: Option<usize>, rand_val: u32) -> Option<usize> {
        if count == 0 {
            return None;
        }
        if count == 1 {
            return Some(0);
        }
        if let Some(last) = last_index
            && last < count
        {
            let offset = (rand_val as usize) % (count - 1);
            return Some(if offset >= last { offset + 1 } else { offset });
        }
        Some((rand_val as usize) % count)
    }

    fn pick_bgm_audio_data_from_bank(
        &mut self,
        audio_bank_data: &RcRefCell<AudioBankData>,
    ) -> Option<RcRefCell<AudioData>> {
        let bank = audio_bank_data.borrow();
        let count = bank._audio_data_list.len();
        let last_index = self._last_bgm_audio_name.as_deref().and_then(|last_name| {
            bank._audio_data_list.iter().position(|entry| entry.borrow()._audio_name == last_name)
        });
        let mut rng = rand::rng();
        let picked_index = Self::pick_non_repeating_index(count, last_index, rng.random())?;
        let audio_data = bank._audio_data_list[picked_index].clone();
        self._last_bgm_audio_name = Some(audio_data.borrow()._audio_name.clone());
        Some(audio_data)
    }

    fn start_bgm_track_from_bank(
        &mut self,
        audio_bank_data: &RcRefCell<AudioBankData>,
        audio_volume: Option<f32>,
    ) -> Option<RcRefCell<AudioInstance>> {
        self._bgm_next_play_at = None;
        let audio_data = self.pick_bgm_audio_data_from_bank(audio_bank_data)?;
        self.play_audio_data(&audio_data, AudioLoop::ONCE, audio_volume)
    }

    pub fn is_playing_bgm(&self) -> bool {
        if self._pending_bgm.is_some() || self._bgm_next_play_at.is_some() {
            return true;
        }
        if let Some(audio_instance) = self._bgm_audio_instance.as_ref() {
            return self.is_playing_audio_instance(audio_instance);
        }
        false
    }

    pub fn play_bgm(&mut self, audio_data_name: &str, audio_volume: Option<f32>) {
        let engine_resources = get_engine_resources_mut();
        let audio_resource_data =
            engine_resources.get_audio_bank_data_async_with_priority(audio_data_name, LoadPriority::High, true);
        if let ResourceData::AudioBank(audio_bank_data) = audio_resource_data {
            self.stop_bgm();

            self._bgm_audio_bank_name = Some(audio_data_name.to_string());
            self._bgm_audio_bank_data = Some(audio_bank_data.clone());
            self._bgm_audio_instance = self.start_bgm_track_from_bank(&audio_bank_data, audio_volume);
            if self._bgm_volume.is_none() {
                self._bgm_volume = audio_volume;
            }
            if let Some(bgm_volume) = self._bgm_volume {
                self.set_bgm_volume(bgm_volume);
            }
        } else if engine_resources.has_audio_bank_data(audio_data_name)
            && !engine_resources.is_audio_bank_data_failed(audio_data_name)
        {
            let already_same_pending =
                self._pending_bgm.as_ref().is_some_and(|(name, vol)| name == audio_data_name && *vol == audio_volume);
            if !already_same_pending {
                self.stop_bgm();
                self._pending_bgm = Some((audio_data_name.to_string(), audio_volume));
            }
        }
    }

    pub fn stop_bgm(&mut self) {
        self._pending_bgm = None;
        self._bgm_next_play_at = None;
        if let Some(prev_audio_instance) = self._bgm_audio_instance.as_ref() {
            self.stop_audio_instance(prev_audio_instance);
        }
        self._bgm_audio_bank_name = None;
        self._bgm_audio_bank_data = None;
        self._bgm_audio_instance = None;
    }

    fn is_owned_channel(&self, channel: Channel, audio_instance: &RcRefCell<AudioInstance>) -> bool {
        let Channel(ch) = channel;
        self._audio_instances.get(&ch).is_some_and(|registered| Rc::ptr_eq(registered, audio_instance))
    }

    pub fn set_bgm_volume(&mut self, volume: f32) {
        self._bgm_volume = Some(volume);
        if let Some(audio_instance) = self._bgm_audio_instance.as_ref() {
            let audio_instance_borrow = audio_instance.borrow();
            if let Ok(channel) = audio_instance_borrow._channel.as_ref()
                && self.is_owned_channel(*channel, audio_instance)
            {
                let instance_volume = audio_instance_borrow._volume.unwrap_or(1.0);
                channel.set_volume((MAX_AUDIO_VOLUME as f32 * volume * instance_volume) as i32);
            }
        }
    }

    pub fn set_volume(&mut self, volume: i32) {
        self._volume = volume;
        let bgm_channel_num = self._bgm_audio_instance.as_ref().and_then(|bgm| {
            let borrowed = bgm.borrow();
            borrowed._channel.as_ref().ok().filter(|&&ch| self.is_owned_channel(ch, bgm)).map(|Channel(ch)| *ch)
        });
        for (channel_num, audio_instance) in self._audio_instances.iter() {
            if Some(*channel_num) == bgm_channel_num {
                continue;
            }
            let audio_instance_borrow = audio_instance.borrow();
            if let Ok(channel) = audio_instance_borrow._channel.as_ref() {
                if channel.is_playing() {
                    self.apply_channel_volume_and_spatial(
                        *channel,
                        audio_instance_borrow._volume,
                        audio_instance_borrow._spatial,
                    );
                }
            }
        }
    }

    pub fn stop_audio_instance(&self, audio_instance: &RcRefCell<AudioInstance>) {
        let channel_to_halt = {
            let mut audio_instance_borrow = audio_instance.borrow_mut();
            audio_instance_borrow._is_pending_async = false;
            audio_instance_borrow._is_cancelled = true;
            audio_instance_borrow._channel.as_ref().ok().copied()
        };
        if let Some(channel) = channel_to_halt
            && self.is_owned_channel(channel, audio_instance)
        {
            channel.halt();
        }
    }

    pub fn is_playing_audio_instance(&self, audio_instance: &RcRefCell<AudioInstance>) -> bool {
        let audio_instance_borrow = audio_instance.borrow();
        if audio_instance_borrow._is_pending_async && !audio_instance_borrow._is_cancelled {
            return true;
        }
        if let Ok(channel) = audio_instance_borrow._channel.as_ref() {
            return self.is_owned_channel(*channel, audio_instance) && channel.is_playing();
        }
        false
    }

    pub fn set_audio_instance_volume(&self, audio_instance: &RcRefCell<AudioInstance>, volume: f32) {
        let (channel_result, spatial) = {
            let mut audio_instance_borrow = audio_instance.borrow_mut();
            audio_instance_borrow._volume = Some(volume);
            (audio_instance_borrow._channel.clone(), audio_instance_borrow._spatial)
        };
        if let Ok(channel) = channel_result
            && self.is_owned_channel(channel, audio_instance)
        {
            self.apply_channel_volume_and_spatial(channel, Some(volume), spatial);
        }
    }

    fn update_instance_spatial_field(
        audio_instance: &RcRefCell<AudioInstance>,
        spatial: Option<AudioSpatialData>,
    ) -> (Result<Channel, String>, Option<f32>) {
        let mut audio_instance_borrow = audio_instance.borrow_mut();
        audio_instance_borrow._spatial = spatial;
        (audio_instance_borrow._channel.clone(), audio_instance_borrow._volume)
    }

    pub fn set_audio_instance_spatial(
        &self,
        audio_instance: &RcRefCell<AudioInstance>,
        spatial: Option<AudioSpatialData>,
    ) {
        let (channel_result, volume) = Self::update_instance_spatial_field(audio_instance, spatial);
        if let Ok(channel) = channel_result
            && self.is_owned_channel(channel, audio_instance)
        {
            self.apply_channel_volume_and_spatial(channel, volume, spatial);
        }
    }

    fn cancel_pending_instance(instance: &RcRefCell<AudioInstance>) {
        let mut inst = instance.borrow_mut();
        inst._is_pending_async = false;
        inst._is_cancelled = true;
    }

    pub fn update_audio_manager(&mut self) {
        self._played_audio_names_per_frame.clear();

        // Commit any audio clips decoded by the dedicated AudioLoaderWorker during this frame so
        // pending plays start immediately without waiting an extra frame.
        get_engine_resources_mut().drain_ready_async_audio_results();

        if let Some((bgm_name, bgm_vol)) = self._pending_bgm.clone() {
            let engine_resources = get_engine_resources_mut();
            let audio_resource_data =
                engine_resources.get_audio_bank_data_async_with_priority(&bgm_name, LoadPriority::High, true);
            if let ResourceData::AudioBank(audio_bank_data) = audio_resource_data {
                self.stop_bgm();
                self._bgm_audio_bank_name = Some(bgm_name);
                self._bgm_audio_bank_data = Some(audio_bank_data.clone());
                self._bgm_audio_instance = self.start_bgm_track_from_bank(&audio_bank_data, bgm_vol);
                if self._bgm_volume.is_none() {
                    self._bgm_volume = bgm_vol;
                }
                if let Some(bgm_volume) = self._bgm_volume {
                    self.set_bgm_volume(bgm_volume);
                }
            } else if engine_resources.is_audio_bank_data_failed(&bgm_name) {
                self._pending_bgm = None;
            }
        }

        if !self._pending_audio_plays.is_empty() {
            let now = Instant::now();
            let pending = std::mem::take(&mut self._pending_audio_plays);
            let mut still_pending = Vec::with_capacity(pending.len());
            for req in pending {
                if req._instance.borrow()._is_cancelled {
                    continue;
                }
                if now >= req._expires_at {
                    Self::cancel_pending_instance(&req._instance);
                    continue;
                }
                let engine_resources = get_engine_resources_mut();
                let resource = if req._is_bank {
                    engine_resources.get_audio_bank_data_async_with_priority(
                        &req._resource_name,
                        LoadPriority::Critical,
                        true,
                    )
                } else {
                    engine_resources.get_audio_data_async_with_priority(&req._resource_name, LoadPriority::Critical)
                };
                let resolved_audio = match resource {
                    ResourceData::Audio(audio_data) => Some(audio_data),
                    ResourceData::AudioBank(audio_bank_data) => Self::pick_audio_data_from_bank(&audio_bank_data),
                    _ => None,
                };
                if let Some(audio_data) = resolved_audio {
                    let (spatial, volume) = {
                        let inst = req._instance.borrow();
                        if inst._is_cancelled {
                            continue;
                        }
                        (inst._spatial, inst._volume)
                    };
                    if let Some(spatial_data) = spatial {
                        let attenuation = self._listener.compute_spatial_attenuation(
                            &spatial_data._world_position,
                            spatial_data._min_distance,
                            spatial_data._max_distance,
                        );
                        if attenuation._is_culled {
                            Self::cancel_pending_instance(&req._instance);
                            continue;
                        }
                    }
                    let allowed = if req._is_unique {
                        self.can_play_unique_audio(&req._resource_name, req._unique_min_interval_sec)
                    } else {
                        let dedup_key = {
                            let audio_name = &audio_data.borrow()._audio_name;
                            Self::make_dedup_key(audio_name, spatial)
                        };
                        if self._played_audio_names_per_frame.contains(&dedup_key) {
                            false
                        } else {
                            self._played_audio_names_per_frame.insert(dedup_key);
                            true
                        }
                    };
                    if !allowed {
                        Self::cancel_pending_instance(&req._instance);
                        continue;
                    }
                    {
                        let mut inst = req._instance.borrow_mut();
                        let chunk = &audio_data.borrow()._sound_chunk;
                        inst._audio_data = Some(audio_data.clone());
                        inst._channel = Channel::all().play(chunk, 0);
                        inst._is_pending_async = false;
                    }
                    self.register_audio_instance(&req._instance, volume);
                    if req._is_unique {
                        self._unique_audio_instances.insert(req._resource_name.clone(), req._instance);
                        self._unique_audio_last_played_at.insert(req._resource_name, Instant::now());
                    }
                } else {
                    let is_failed = if req._is_bank {
                        engine_resources.is_audio_bank_data_failed(&req._resource_name)
                    } else {
                        engine_resources.is_audio_data_failed(&req._resource_name)
                    };
                    if is_failed {
                        Self::cancel_pending_instance(&req._instance);
                    } else {
                        still_pending.push(req);
                    }
                }
            }
            self._pending_audio_plays = still_pending;
        }

        if !self._pending_loop_plays.is_empty() {
            let pending = std::mem::take(&mut self._pending_loop_plays);
            let mut still_pending = Vec::with_capacity(pending.len());
            for req in pending {
                if req._instance.borrow()._is_cancelled {
                    continue;
                }
                let priority = req._audio_loop.load_priority();
                let engine_resources = get_engine_resources_mut();
                let resource = if req._is_bank {
                    engine_resources.get_audio_bank_data_async_with_priority(&req._resource_name, priority, true)
                } else {
                    engine_resources.get_audio_data_async_with_priority(&req._resource_name, priority)
                };
                let resolved_audio = match resource {
                    ResourceData::Audio(audio_data) => Some(audio_data),
                    ResourceData::AudioBank(audio_bank_data) => Self::pick_audio_data_from_bank(&audio_bank_data),
                    _ => None,
                };
                if let Some(audio_data) = resolved_audio {
                    let volume = {
                        let mut inst = req._instance.borrow_mut();
                        if inst._is_cancelled {
                            continue;
                        }
                        let chunk = &audio_data.borrow()._sound_chunk;
                        inst._audio_data = Some(audio_data.clone());
                        inst._channel = Channel::all().play(chunk, req._audio_loop.to_sdl_loops());
                        inst._is_pending_async = false;
                        inst._volume
                    };
                    self.register_audio_instance(&req._instance, volume);
                    if req._is_unique {
                        self._unique_audio_instances.insert(req._resource_name, req._instance);
                    }
                } else {
                    let is_failed = if req._is_bank {
                        engine_resources.is_audio_bank_data_failed(&req._resource_name)
                    } else {
                        engine_resources.is_audio_data_failed(&req._resource_name)
                    };
                    if is_failed {
                        Self::cancel_pending_instance(&req._instance);
                    } else {
                        still_pending.push(req);
                    }
                }
            }
            self._pending_loop_plays = still_pending;
        }

        let mut is_playing_bgm_track: bool = false;
        if let Some(audio_instance_refcell) = self._bgm_audio_instance.as_ref() {
            if self.is_playing_audio_instance(audio_instance_refcell) {
                is_playing_bgm_track = true;
            }
        }

        if !is_playing_bgm_track && self._pending_bgm.is_none() && self._bgm_audio_bank_data.is_some() {
            let now = Instant::now();
            let should_start_next = if let Some(next_at) = self._bgm_next_play_at {
                if now < next_at {
                    false
                } else {
                    self._bgm_next_play_at = None;
                    true
                }
            } else if self._bgm_rest_interval_sec.1 > 0.0 && self._bgm_audio_instance.is_some() {
                let (min_sec, max_sec) = self._bgm_rest_interval_sec;
                let delay_sec = if max_sec > min_sec {
                    rand::rng().random_range(min_sec..=max_sec)
                } else {
                    min_sec
                };
                self._bgm_next_play_at = Some(now + Duration::from_secs_f32(delay_sec));
                self._bgm_audio_instance = None;
                false
            } else {
                true
            };
            if should_start_next {
                if let Some(bank_name) = self._bgm_audio_bank_name.clone() {
                    if let ResourceData::AudioBank(refreshed_bank) = get_engine_resources_mut()
                        .get_audio_bank_data_async_with_priority(&bank_name, LoadPriority::High, true)
                    {
                        self._bgm_audio_bank_data = Some(refreshed_bank);
                    }
                }
                if let Some(bgm_audio_bank_data) = self._bgm_audio_bank_data.clone() {
                    let instance_volume =
                        self._bgm_audio_instance.as_ref().and_then(|instance| instance.borrow()._volume);
                    self._bgm_audio_instance = self.start_bgm_track_from_bank(&bgm_audio_bank_data, instance_volume);
                    if let Some(bgm_volume) = self._bgm_volume {
                        self.set_bgm_volume(bgm_volume);
                    }
                }
            }
        }

        let bgm_channel_num = self
            ._bgm_audio_instance
            .as_ref()
            .and_then(|bgm| bgm.borrow()._channel.as_ref().ok().map(|Channel(ch)| *ch));
        let mut remove_audio_instances: Vec<i32> = Vec::new();
        for (key, audio) in self._audio_instances.iter() {
            let borrowed = audio.borrow();
            if let Ok(channel) = borrowed._channel.as_ref() {
                if false == channel.is_playing() {
                    remove_audio_instances.push(*key);
                } else if Some(*key) != bgm_channel_num && borrowed._spatial.is_some() {
                    self.apply_channel_volume_and_spatial(*channel, borrowed._volume, borrowed._spatial);
                }
            }
        }

        for key in remove_audio_instances.iter() {
            self._audio_instances.remove(key);
        }

        let finished_unique_keys: Vec<String> = self
            ._unique_audio_instances
            .iter()
            .filter_map(|(key, instance)| (!self.is_playing_audio_instance(instance)).then(|| key.clone()))
            .collect();
        for key in finished_unique_keys {
            self._unique_audio_instances.remove(&key);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_audio_listener_3d_azimuth_and_distance() {
        let mut listener = AudioListener3D::default();
        listener.set_transform(
            &Vector3::new(0.0, 2.0, 0.0),
            &Vector3::new(0.0, 0.0, 1.0),
            &Vector3::new(1.0, 0.0, 0.0),
        );

        // Directly in front within min_distance
        let front = listener.compute_spatial_attenuation(&Vector3::new(0.0, 2.0, 5.0), 10.0, 50.0);
        assert_eq!(front._angle, 0);
        assert_eq!(front._distance, 0);
        assert!(!front._is_culled);

        // Directly right at midpoint (distance 30 in [10, 50] => ratio 0.5 => ~128)
        let right = listener.compute_spatial_attenuation(&Vector3::new(30.0, 2.0, 0.0), 10.0, 50.0);
        assert_eq!(right._angle, 90);
        assert!((right._distance as i32 - 128).abs() <= 1);
        assert!(!right._is_culled);

        // Directly behind
        let back = listener.compute_spatial_attenuation(&Vector3::new(0.0, 2.0, -20.0), 10.0, 50.0);
        assert_eq!(back._angle, 180);
        assert!(!back._is_culled);

        // Directly left
        let left = listener.compute_spatial_attenuation(&Vector3::new(-20.0, 2.0, 0.0), 10.0, 50.0);
        assert_eq!(left._angle, 270);
        assert!(!left._is_culled);

        // Beyond max_distance -> culled
        let far = listener.compute_spatial_attenuation(&Vector3::new(0.0, 2.0, 55.0), 10.0, 50.0);
        assert!(far._is_culled);
        assert_eq!(far._distance, 255);
    }

    #[test]
    fn test_spatial_dedup_key_separates_distant_sources() {
        let s1 = AudioSpatialData {
            _world_position: Vector3::new(1.0, 0.0, 1.0),
            _min_distance: 10.0,
            _max_distance: 45.0,
        };
        let s2 = AudioSpatialData {
            _world_position: Vector3::new(20.0, 0.0, 1.0),
            _min_distance: 10.0,
            _max_distance: 45.0,
        };
        let k1 = AudioManager::make_dedup_key("footstep", Some(s1));
        let k2 = AudioManager::make_dedup_key("footstep", Some(s2));
        assert_ne!(k1, k2);
        assert_eq!(AudioManager::make_dedup_key("bgm", None), "bgm");
    }

    #[test]
    fn test_unique_pending_audio_keeps_first_request_across_positions() {
        let mut queue: Vec<PendingAudioPlay> = Vec::new();
        let pos_a = AudioSpatialData {
            _world_position: Vector3::new(1.0, 0.0, 1.0),
            _min_distance: 4.0,
            _max_distance: 18.0,
        };
        let pos_b = AudioSpatialData {
            _world_position: Vector3::new(12.0, 0.0, 3.0),
            _min_distance: 4.0,
            _max_distance: 18.0,
        };
        let handle_a = AudioManager::push_pending_oneshot_to_queue(
            &mut queue,
            true,
            true,
            Some(1.0),
            "eating",
            Some(0.5),
            Some(pos_a),
        )
        .expect("first unique pending oneshot should enqueue");
        let dup = AudioManager::push_pending_oneshot_to_queue(
            &mut queue,
            true,
            true,
            Some(1.0),
            "eating",
            Some(0.9),
            Some(pos_b),
        );
        assert!(dup.is_none(), "duplicate unique oneshot should be deduplicated");
        assert_eq!(queue.len(), 1);
        assert!(handle_a.borrow()._is_pending_async);
        assert_eq!(queue[0]._instance.borrow()._volume, Some(0.5));
        assert_eq!(queue[0]._instance.borrow()._spatial, Some(pos_a));
        assert_eq!(queue[0]._unique_min_interval_sec, Some(1.0));

        // Non-unique sound in a different bank is kept alongside the unique entry
        let hit_handle =
            AudioManager::push_pending_oneshot_to_queue(&mut queue, true, false, None, "hit", None, Some(pos_a))
                .expect("non-unique oneshot should enqueue");
        assert!(hit_handle.borrow()._is_pending_async);
        assert_eq!(queue.len(), 2);

        // Cancelling a pending oneshot lets the next push purge it cleanly
        AudioManager::cancel_pending_instance(&handle_a);
        let re_queued = AudioManager::push_pending_oneshot_to_queue(
            &mut queue,
            true,
            true,
            Some(1.0),
            "eating",
            Some(0.8),
            Some(pos_b),
        );
        assert!(re_queued.is_some());
        assert_eq!(queue.len(), 2);
    }

    #[test]
    fn test_unique_audio_cooldown_blocks_within_interval_and_allows_after() {
        let start = Instant::now();
        assert!(!AudioManager::is_unique_cooldown_active(None, start, 1.0));
        assert!(AudioManager::is_unique_cooldown_active(
            Some(start),
            start + Duration::from_millis(500),
            1.0
        ));
        assert!(AudioManager::is_unique_cooldown_active(
            Some(start),
            start + Duration::from_millis(999),
            1.0
        ));
        assert!(!AudioManager::is_unique_cooldown_active(
            Some(start),
            start + Duration::from_millis(1000),
            1.0
        ));
        assert!(!AudioManager::is_unique_cooldown_active(
            Some(start),
            start + Duration::from_millis(200),
            0.0
        ));
    }

    #[test]
    fn test_pending_loop_queue_tracks_handle_updates_cancellation_and_some_loops() {
        let mut queue: Vec<PendingLoopPlay> = Vec::new();
        let spatial = AudioSpatialData {
            _world_position: Vector3::new(1.0, 2.0, 3.0),
            _min_distance: 4.0,
            _max_distance: 20.0,
        };
        let handle = AudioManager::push_pending_loop_to_queue(
            &mut queue,
            true,
            false,
            AudioLoop::LOOP,
            "campfire_loop",
            Some(0.6),
            Some(spatial),
        )
        .expect("pending loop should enqueue");
        assert_eq!(queue.len(), 1);
        assert!(handle.borrow()._is_pending_async);
        assert!(!handle.borrow()._is_cancelled);
        assert_eq!(queue[0]._audio_loop.to_sdl_loops(), -1);
        assert_eq!(AudioLoop::LOOP.load_priority(), LoadPriority::High);

        // Finite repeat AudioLoop::SOME(n) is also queued instead of being dropped.
        let finite_handle = AudioManager::push_pending_loop_to_queue(
            &mut queue,
            true,
            false,
            AudioLoop::SOME(99),
            "wrap_up_the_day_music",
            None,
            None,
        )
        .expect("pending AudioLoop::SOME should enqueue");
        assert_eq!(queue.len(), 2);
        assert!(finite_handle.borrow()._is_pending_async);
        assert_eq!(queue[1]._audio_loop.to_sdl_loops(), 98);
        assert_eq!(AudioLoop::SOME(99).load_priority(), LoadPriority::Critical);
        assert_eq!(AudioLoop::ONCE.load_priority(), LoadPriority::Critical);

        // Position/volume edits before decode completes mutate the shared instance handle.
        handle.borrow_mut()._volume = Some(0.8);
        if let Some(sp) = handle.borrow_mut()._spatial.as_mut() {
            sp._world_position = Vector3::new(9.0, 2.0, 5.0);
        }
        assert_eq!(queue[0]._instance.borrow()._volume, Some(0.8));
        assert_eq!(
            queue[0]._instance.borrow()._spatial.unwrap()._world_position,
            Vector3::new(9.0, 2.0, 5.0)
        );

        // Cancelling marks the handle so update_audio_manager drops it without playing
        // and subsequent pushes purge cancelled slots instead of leaking queue capacity.
        AudioManager::cancel_pending_instance(&handle);
        assert!(queue[0]._instance.borrow()._is_cancelled);
        let replacement = AudioManager::push_pending_loop_to_queue(
            &mut queue,
            true,
            false,
            AudioLoop::LOOP,
            "shore_ambient",
            Some(0.3),
            None,
        );
        assert!(replacement.is_some());
        assert_eq!(queue.len(), 2);
    }

    #[test]
    fn test_set_audio_instance_spatial_updates_and_clears() {
        let initial = AudioSpatialData {
            _world_position: Vector3::new(1.0, 0.0, 2.0),
            _min_distance: 2.0,
            _max_distance: 12.0,
        };
        let instance = AudioInstance::new_pending(Some(0.5), Some(initial));
        assert_eq!(instance.borrow()._spatial, Some(initial));

        let updated = AudioSpatialData {
            _world_position: Vector3::new(-4.0, 1.5, 6.0),
            _min_distance: 3.0,
            _max_distance: 18.0,
        };
        let (_ch, vol) = AudioManager::update_instance_spatial_field(&instance, Some(updated));
        assert_eq!(vol, Some(0.5));
        assert_eq!(instance.borrow()._spatial, Some(updated));

        AudioManager::update_instance_spatial_field(&instance, None);
        assert_eq!(instance.borrow()._spatial, None);
    }

    #[test]
    fn test_pick_non_repeating_index_avoids_last_track() {
        assert_eq!(AudioManager::pick_non_repeating_index(0, None, 0), None);
        assert_eq!(AudioManager::pick_non_repeating_index(0, Some(0), 5), None);
        assert_eq!(AudioManager::pick_non_repeating_index(1, None, 7), Some(0));
        assert_eq!(AudioManager::pick_non_repeating_index(1, Some(0), 9), Some(0));

        // Count 2 strictly alternates when last_index is valid.
        for r in 0..8u32 {
            assert_eq!(AudioManager::pick_non_repeating_index(2, Some(0), r), Some(1));
            assert_eq!(AudioManager::pick_non_repeating_index(2, Some(1), r), Some(0));
        }

        // Count 3 never repeats last_index across all offsets and covers the remaining indices.
        for last in 0..3usize {
            let mut seen = HashSet::new();
            for r in 0..12u32 {
                let picked = AudioManager::pick_non_repeating_index(3, Some(last), r).unwrap();
                assert_ne!(picked, last);
                assert!(picked < 3);
                seen.insert(picked);
            }
            assert_eq!(seen.len(), 2);
        }
    }
}
