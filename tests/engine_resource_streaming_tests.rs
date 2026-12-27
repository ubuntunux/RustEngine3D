use rust_engine_3d::resource::resource::{MetaData, ResourceEntry};
use rust_engine_3d::utilities::system::newRcRefCell;

#[test]
fn test_resource_entry_lazy_loading() {
    let meta_data = MetaData::default();
    let entry: ResourceEntry<String> = ResourceEntry::new(String::from("test_entry"), meta_data);

    // 초기에는 로드되지 않은 상태
    assert!(!entry.is_loaded());
    assert!(entry.get_loaded_data().is_none());

    // 첫 호출 시 loader 실행
    let mut load_count = 0;
    {
        let loaded = entry.get_or_load_ref(|_name, _meta| {
            load_count += 1;
            Some(String::from("loaded_value"))
        });
        assert!(loaded.is_some());
        assert_eq!(*loaded.unwrap().borrow(), "loaded_value");
        assert_eq!(load_count, 1);
    }

    // 이제 로드 완료 상태
    assert!(entry.is_loaded());
    assert_eq!(*entry.get_loaded_data().unwrap().borrow(), "loaded_value");

    // 재호출 시 loader가 다시 호출되지 않고 캐시 반환
    {
        let cached = entry.get_or_load_ref(|_name, _meta| {
            load_count += 1;
            Some(String::from("never_called"))
        });
        assert!(cached.is_some());
        assert_eq!(*cached.unwrap().borrow(), "loaded_value");
        assert_eq!(load_count, 1); // loader 재실행 안 됨
    }

    // unload 시 다시 초기 상태로 복귀
    entry.unload();
    assert!(!entry.is_loaded());
    assert!(entry.get_loaded_data().is_none());
}

#[test]
fn test_resource_entry_time_delayed_gc() {
    use std::time::{Duration, Instant};

    let _ = std::panic::catch_unwind(|| {
        rust_engine_3d::utilities::logger::initialize_logger(log::LevelFilter::Info);
    });

    let meta_data = MetaData::default();
    let mut entry: ResourceEntry<String> = ResourceEntry::new(String::from("test_gc_entry"), meta_data);

    // 1. 리소스 로드
    entry.get_or_load_ref(|_name, _meta| Some(String::from("gc_value")));
    assert!(entry.is_loaded());

    let timeout = Duration::from_secs(30);
    let t0 = Instant::now();

    // 2. 외부 참조(handle)가 살아있을 때는 GC 되지 않음
    let external_handle = entry.get_loaded_data().unwrap();
    // strong_count == 2 (entry 캐시 + external_handle)
    assert!(!entry.check_and_update_gc(t0, timeout));
    assert!(entry.is_loaded());
    assert!(entry._unused_start_time.is_none());

    // 3. 외부 참조 해제 후 첫 검사: unused_start_time 기록 (아직 언로드 안 됨)
    drop(external_handle);
    // strong_count == 1 (entry 캐시만 보유)
    assert!(!entry.check_and_update_gc(t0, timeout));
    assert!(entry.is_loaded());
    assert_eq!(entry._unused_start_time, Some(t0));

    // 4. 유예 시간 도중 다시 외부에서 참조 발생: unused_start_time 리셋 (스래싱 방지)
    let t_interrupted = t0 + Duration::from_secs(10);
    let new_handle = entry.get_loaded_data().unwrap();
    assert!(!entry.check_and_update_gc(t_interrupted, timeout));
    assert!(entry.is_loaded());
    assert!(entry._unused_start_time.is_none()); // 타이머 리셋 확인

    // 5. 다시 외부 참조 해제 및 유예 시간(30초) 경과 후 언로드
    drop(new_handle);
    let t1 = t0 + Duration::from_secs(15);
    assert!(!entry.check_and_update_gc(t1, timeout)); // t1에 다시 타이머 시작
    assert_eq!(entry._unused_start_time, Some(t1));

    // 아직 20초 경과 (30초 미만)
    let t2 = t1 + Duration::from_secs(20);
    assert!(!entry.check_and_update_gc(t2, timeout));
    assert!(entry.is_loaded());

    // 30초 경과: 언로드 수행 및 true 반환
    let t3 = t1 + Duration::from_secs(30);
    assert!(entry.check_and_update_gc(t3, timeout));
    assert!(!entry.is_loaded());
    assert!(entry.get_loaded_data().is_none());
    assert!(entry._unused_start_time.is_none());
}

#[test]
fn test_pinned_resource_never_gc() {
    use std::time::{Duration, Instant};

    let meta_data = MetaData::default();
    let mut entry: ResourceEntry<String> = ResourceEntry::new_pinned(String::from("pinned_entry"), meta_data);

    // 로드
    entry.get_or_load_ref(|_name, _meta| Some(String::from("pinned_value")));
    assert!(entry.is_loaded());

    let timeout = Duration::from_secs(5);
    let t0 = Instant::now();
    let t_future = t0 + Duration::from_secs(9999);

    // 외부 참조가 없어도 pinned 리소스는 절대 GC되지 않음
    assert!(!entry.check_and_update_gc(t_future, timeout));
    assert!(entry.is_loaded());
    assert!(entry._unused_start_time.is_none());
}

#[test]
fn test_visibility_gating_unready_resource() {
    use rust_engine_3d::scene::bounding_box::BoundingBox;
    use rust_engine_3d::scene::mesh::MeshData;
    use rust_engine_3d::scene::model::ModelData;
    use rust_engine_3d::scene::render_object::{RenderObjectCreateInfo, RenderObjectData, SceneObjectType};

    // 1. 지오메트리 버퍼가 없는 빈 MeshData (로딩 중 상태 모사)
    let unready_mesh = newRcRefCell(MeshData {
        _name: String::from("unready_mesh"),
        _bound_box: BoundingBox::default(),
        _skeleton_data_list: Vec::new(),
        _animation_data_list: Vec::new(),
        _geometry_data_list: Vec::new(), // 빈 상태 -> is_ready() == false
    });
    assert!(!unready_mesh.borrow().is_ready());

    // 2. 모델 데이터 생성
    let model_data = newRcRefCell(ModelData {
        _model_data_name: String::from("test_model"),
        _mesh_name: String::from("test_mesh"),
        _local_transform: nalgebra::Matrix4::identity(),
        _mesh_data: unready_mesh.clone(),
        _is_render_camera: true,
        _is_render_shadow: true,
        _material_instance_data_list: Vec::new(),
        _collision: rust_engine_3d::scene::collision::CollisionData::default(),
        _compound_collisions: Vec::new(),
        _socket_data_map: std::collections::HashMap::new(),
    });

    // 하위 메시가 준비되지 않았으므로 model_data도 준비되지 않음
    assert!(!model_data.borrow().is_ready());

    // 3. RenderObject 생성
    let create_info = RenderObjectCreateInfo {
        _scene_object_type: SceneObjectType::Default,
        _model_data_name: String::from("test_model"),
        _position: nalgebra::Vector3::zeros(),
        _rotation: nalgebra::Vector3::zeros(),
        _scale: nalgebra::Vector3::new(1.0, 1.0, 1.0),
        ..Default::default()
    };

    let (mut render_object, _transform) = RenderObjectData::create_render_object_data(
        uuid::Uuid::new_v4(),
        &String::from("test_render_object"),
        &model_data,
        &create_info,
        None,
    );

    // 하위 리소스가 미완료이므로 _is_ready == false, is_visible() == false (가시성 게이팅 작동)
    assert!(!render_object.is_ready());
    assert!(!render_object.is_visible());
    assert!(render_object._is_visible); // 사용자 가시성 플래그 자체는 true이지만 게이팅에 의해 숨겨짐

    // 4. 아직 준비되지 않은 상태에서 ready state 체크 시 여전히 false 유지
    assert!(!render_object.check_and_update_ready_state());
    assert!(!render_object.is_visible());

    // 5. 비동기 로딩 완료 모사: MeshData에 지오메트리 버퍼가 채워짐
    let dummy_geometry = newRcRefCell(rust_engine_3d::vulkan_context::geometry_buffer::GeometryData {
        _geometry_name: String::from("geom_0"),
        _vertex_buffer_data: rust_engine_3d::vulkan_context::buffer::BufferData::default(),
        _index_buffer_data: rust_engine_3d::vulkan_context::buffer::BufferData::default(),
        _vertex_index_count: 3,
        _geometry_bounding_box: BoundingBox::default(),
    });
    unready_mesh.borrow_mut()._geometry_data_list.push(dummy_geometry);

    // 이제 메시와 모델이 ready 상태가 됨
    assert!(unready_mesh.borrow().is_ready());
    assert!(model_data.borrow().is_ready());

    // 6. 다음 프레임 업데이트 시 RenderObject가 완료를 감지하고 가시화 승격!
    assert!(render_object.check_and_update_ready_state());
    assert!(render_object.is_ready());
    assert!(render_object.is_visible()); // 비로소 화면에 노출됨!
}

#[test]
fn test_model_data_lazy_loading_and_gc() {
    use rust_engine_3d::resource::resource::{
        MetaData, ResourceEntry, ResourceEntryMap, get_resource_entry_data, update_resource_entry_map_gc,
    };
    use rust_engine_3d::scene::bounding_box::BoundingBox;
    use rust_engine_3d::scene::mesh::MeshData;
    use rust_engine_3d::scene::model::ModelData;
    use std::cell::Cell;
    use std::collections::HashMap;
    use std::time::{Duration, Instant};

    let dummy_mesh = newRcRefCell(MeshData {
        _name: String::from("quad"),
        _bound_box: BoundingBox::default(),
        _skeleton_data_list: Vec::new(),
        _animation_data_list: Vec::new(),
        _geometry_data_list: Vec::new(),
    });

    let create_dummy_model = |name: &str| ModelData {
        _model_data_name: name.to_string(),
        _mesh_name: String::from("quad"),
        _local_transform: nalgebra::Matrix4::identity(),
        _mesh_data: dummy_mesh.clone(),
        _is_render_camera: true,
        _is_render_shadow: true,
        _material_instance_data_list: Vec::new(),
        _collision: rust_engine_3d::scene::collision::CollisionData::default(),
        _compound_collisions: Vec::new(),
        _socket_data_map: std::collections::HashMap::new(),
    };

    let mut model_map: ResourceEntryMap<ModelData> = HashMap::new();

    // 1. 카탈로그 메타데이터만 등록 (Lazy Loading 상태: 미로드)
    let quad_entry = ResourceEntry::new_pinned(String::from("quad"), MetaData::default());
    let rock_entry = ResourceEntry::new(String::from("rock"), MetaData::default());

    model_map.insert(String::from("quad"), quad_entry);
    model_map.insert(String::from("rock"), rock_entry);

    assert!(!model_map.get("quad").unwrap().is_loaded());
    assert!(!model_map.get("rock").unwrap().is_loaded());
    assert!(model_map.get("quad").unwrap().is_pinned());
    assert!(!model_map.get("rock").unwrap().is_pinned());

    // 2. On-demand 지연 로딩 검증
    let load_count = Cell::new(0);
    {
        let loaded_rock = get_resource_entry_data("model_data", &model_map, "rock", "quad", |name, _meta| {
            load_count.set(load_count.get() + 1);
            Some(create_dummy_model(name))
        });
        assert_eq!(loaded_rock.borrow()._model_data_name, "rock");
        assert_eq!(load_count.get(), 1);
    }

    // 로드 완료 상태 확인
    assert!(model_map.get("rock").unwrap().is_loaded());

    // 캐시 히트 검증 (동일 리소스 재조회 시 로더 호출 안 됨)
    {
        let _cached_rock = get_resource_entry_data("model_data", &model_map, "rock", "quad", |_name, _meta| {
            load_count.set(load_count.get() + 1);
            None
        });
        assert_eq!(load_count.get(), 1); // 증가하지 않음
    }

    // quad도 로딩
    {
        let _quad = get_resource_entry_data("model_data", &model_map, "quad", "quad", |name, _meta| {
            Some(create_dummy_model(name))
        });
    }
    assert!(model_map.get("quad").unwrap().is_loaded());

    // 3. Time-delayed GC 검증
    let t0 = Instant::now();
    let timeout = Duration::from_secs(30);

    // 즉시 GC 수행 시 아직 미사용 타이머 시작/타임아웃 안 됨
    let evicted = update_resource_entry_map_gc(&mut model_map, t0, timeout);
    assert_eq!(evicted, 0);
    assert!(model_map.get("rock").unwrap().is_loaded());

    // 31초 후: rock은 unpinned이며 외부 참조(Rc 강한 참조 = 1)가 없으므로 회수 대상
    let t_future = t0 + Duration::from_secs(31);
    let evicted = update_resource_entry_map_gc(&mut model_map, t_future, timeout);
    assert_eq!(evicted, 1);
    assert!(!model_map.get("rock").unwrap().is_loaded()); // 언로드 완료!
    assert!(model_map.get("quad").unwrap().is_loaded()); // pinned quad는 영구 보존!

    // 4. 언로드 후 필요 시 투명한 재로딩(Re-loading) 검증
    {
        let reloaded_rock = get_resource_entry_data("model_data", &model_map, "rock", "quad", |name, _meta| {
            load_count.set(load_count.get() + 1);
            Some(create_dummy_model(name))
        });
        assert_eq!(reloaded_rock.borrow()._model_data_name, "rock");
        assert_eq!(load_count.get(), 2);
    }
    assert!(model_map.get("rock").unwrap().is_loaded());
}

#[test]
fn test_vram_budget_lru_eviction() {
    use rust_engine_3d::resource::resource::{MetaData, ResourceEntry, ResourceEntryMap};
    use rust_engine_3d::vulkan_context::texture::TextureData;
    use std::collections::HashMap;
    use std::time::{Duration, Instant};

    let create_dummy_texture = |name: &str, width: u32, height: u32| {
        newRcRefCell(TextureData {
            _texture_data_name: name.to_string(),
            _image_width: width,
            _image_height: height,
            _image_layers: 1,
            _image_mip_levels: 1,
            _image_format: ash::vk::Format::R8G8B8A8_UNORM, // 4 bytes per pixel
            ..Default::default()
        })
    };

    // 1024 * 1024 * 4 = 4MB 텍스처
    let tex_a = create_dummy_texture("tex_a", 1024, 1024);
    let tex_b = create_dummy_texture("tex_b", 1024, 1024);
    let tex_pinned = create_dummy_texture("tex_pinned", 1024, 1024);

    assert_eq!(tex_a.borrow().get_memory_usage_bytes(), 4 * 1024 * 1024);

    let mut tex_map: ResourceEntryMap<TextureData> = HashMap::new();

    let mut entry_a = ResourceEntry::new(String::from("tex_a"), MetaData::default());
    entry_a.set_loaded_data(tex_a.clone());

    let mut entry_b = ResourceEntry::new(String::from("tex_b"), MetaData::default());
    entry_b.set_loaded_data(tex_b.clone());

    let entry_pinned = ResourceEntry::new_pinned(String::from("tex_pinned"), MetaData::default());
    entry_pinned.set_loaded_data(tex_pinned.clone());

    let t0 = Instant::now();
    // A가 B보다 먼저 미사용 상태에 진입 (LRU: A가 더 오래됨)
    entry_a._unused_start_time = Some(t0);
    entry_b._unused_start_time = Some(t0 + Duration::from_secs(5));

    tex_map.insert(String::from("tex_a"), entry_a);
    tex_map.insert(String::from("tex_b"), entry_b);
    tex_map.insert(String::from("tex_pinned"), entry_pinned);

    // 총 12MB의 VRAM 중 버짓을 6MB로 설정 (목표: 90% = 5.4MB)
    // tex_a는 Rc strong_count = 2 (tex_a 로컬 변수 소유) -> drop하여 strong_count = 1로 만듦
    drop(tex_a);
    drop(tex_b);
    drop(tex_pinned);

    let total_vram: usize =
        tex_map.values().filter_map(|e| e.get_loaded_data()).map(|t| t.borrow().get_memory_usage_bytes()).sum();
    assert_eq!(total_vram, 12 * 1024 * 1024); // 12MB

    // LRU 정렬 및 회수 로직 시뮬레이션
    let budget_bytes = 6 * 1024 * 1024;
    let target_bytes = (budget_bytes * 9) / 10;
    let mut bytes_to_free = total_vram.saturating_sub(target_bytes);

    struct Cand {
        _name: String,
        _unused_time: Instant,
        _bytes: usize,
    }

    let mut candidates = Vec::new();
    for (name, entry) in tex_map.iter() {
        if entry.is_pinned() || entry.is_loading() {
            continue;
        }
        let strong_count = unsafe {
            match *entry._cached_data.get() {
                Some(ref data) => std::rc::Rc::strong_count(data),
                None => 0,
            }
        };
        if strong_count == 1 {
            if let Some(tex) = entry.get_loaded_data() {
                candidates.push(Cand {
                    _name: name.clone(),
                    _unused_time: entry._unused_start_time.unwrap_or(t0),
                    _bytes: tex.borrow().get_memory_usage_bytes(),
                });
            }
        }
    }

    // LRU 오름차순 정렬
    candidates.sort_by_key(|c| c._unused_time);
    assert_eq!(candidates.len(), 2);
    assert_eq!(candidates[0]._name, "tex_a"); // 더 오래 미사용된 tex_a가 최우선
    assert_eq!(candidates[1]._name, "tex_b");

    let mut evicted_count = 0;
    for c in candidates {
        if bytes_to_free == 0 {
            break;
        }
        if let Some(entry) = tex_map.get_mut(&c._name) {
            entry.unload();
            evicted_count += 1;
            bytes_to_free = bytes_to_free.saturating_sub(c._bytes);
        }
    }

    // tex_a (4MB) 및 tex_b (4MB) 회수로 목표 달성
    assert_eq!(evicted_count, 2);
    assert!(!tex_map.get("tex_a").unwrap().is_loaded());
    assert!(!tex_map.get("tex_b").unwrap().is_loaded());
    assert!(tex_map.get("tex_pinned").unwrap().is_loaded()); // pinned는 영구 보존!
}

#[test]
fn test_async_resource_loader_pending_and_metrics() {
    use rust_engine_3d::resource::async_loader::{AsyncLoadRequest, AsyncResourceLoader};
    use rust_engine_3d::resource::resource::ResourceStreamingMetrics;

    let loader = AsyncResourceLoader::new(2);
    assert_eq!(loader.get_pending_count(), 0);

    // 요청 전송 시 pending 카운트 즉시 증가
    let req = AsyncLoadRequest::Texture {
        _texture_name: String::from("dummy_tex"),
        _meta_data: Default::default(),
    };
    loader.send_request(req);
    assert_eq!(loader.get_pending_count(), 1);

    // 메트릭 구조체 기본값 및 동작 검증
    let mut metrics = ResourceStreamingMetrics::default();
    metrics._loaded_textures = 10;
    metrics._total_textures = 50;
    metrics._texture_memory_bytes = 40 * 1024 * 1024;
    metrics._vram_budget_bytes = 1024 * 1024 * 1024;
    metrics._pending_async_requests = loader.get_pending_count();

    assert_eq!(metrics._pending_async_requests, 1);
    assert_eq!(metrics._loaded_textures, 10);
    assert_eq!(metrics._texture_memory_bytes, 40 * 1024 * 1024);
}

#[test]
fn test_render_target_memory_calculation() {
    use rust_engine_3d::renderer::render_target::RenderTargetType;
    use rust_engine_3d::renderer::renderer_data::RenderTargetDataMap;
    use rust_engine_3d::vulkan_context::texture::TextureData;

    let mut rt_map: RenderTargetDataMap = std::collections::HashMap::new();

    // SceneColor: 1920x1080 RGBA16F (8 bytes per pixel)
    let rt_scenecolor = TextureData {
        _texture_data_name: String::from("SceneColor"),
        _image_width: 1920,
        _image_height: 1080,
        _image_layers: 1,
        _image_mip_levels: 1,
        _image_format: ash::vk::Format::R16G16B16A16_SFLOAT, // 8 bytes
        ..Default::default()
    };
    // 1920 * 1080 * 8 = 16,588,800 bytes (~15.82MB)
    assert_eq!(rt_scenecolor.get_memory_usage_bytes(), 1920 * 1080 * 8);

    // ShadowMap: 2048x2048 Depth (4 bytes per pixel)
    let rt_shadow = TextureData {
        _texture_data_name: String::from("Shadow"),
        _image_width: 2048,
        _image_height: 2048,
        _image_layers: 1,
        _image_mip_levels: 1,
        _image_format: ash::vk::Format::D32_SFLOAT, // 4 bytes
        ..Default::default()
    };
    // 2048 * 2048 * 4 = 16,777,216 bytes (16.0MB)
    assert_eq!(rt_shadow.get_memory_usage_bytes(), 2048 * 2048 * 4);

    rt_map.insert(RenderTargetType::SceneColor, rt_scenecolor);
    rt_map.insert(RenderTargetType::Shadow, rt_shadow);

    let total_rt_bytes: usize = rt_map.values().map(|t| t.get_memory_usage_bytes()).sum();
    let expected_total = (1920 * 1080 * 8) + (2048 * 2048 * 4);
    assert_eq!(total_rt_bytes, expected_total);
    assert_eq!(rt_map.len(), 2);
}

#[test]
fn test_static_instancing_and_height_map_async_ready_promotion() {
    use nalgebra::Vector3;
    use rust_engine_3d::scene::animation::AnimationBuffer;
    use rust_engine_3d::scene::bounding_box::BoundingBox;
    use rust_engine_3d::scene::capture_height_map::{CaptureHeightMap, CaptureHeightMapState};
    use rust_engine_3d::scene::mesh::MeshData;
    use rust_engine_3d::scene::model::ModelData;
    use rust_engine_3d::scene::render_object::{
        AnimationLayer, RenderObjectCreateInfo, RenderObjectData, RenderObjectSaveData, SceneObjectType,
    };
    use rust_engine_3d::scene::scene_manager::SceneManager;

    // 1. CaptureHeightMap readback 대기 중 조기 완료 방지 검증
    let mut capture = CaptureHeightMap::create_capture_height_map(uuid::Uuid::new_v4());
    assert!(capture.is_capture_height_map_complete());
    capture.request_terrain_capture();
    assert!(!capture.is_capture_height_map_complete());
    capture._state = CaptureHeightMapState::WaitingTerrainReadback { _target_frame: 10 };
    // GPU readback 대기 상태에서는 아직 완료로 판정하면 안 됨
    assert!(!capture.is_capture_height_map_complete());
    assert!(!capture.need_to_read_back_height_map(9));
    assert!(capture.need_to_read_back_height_map(10));
    capture._state = CaptureHeightMapState::PendingSceneTopView;
    assert!(capture.is_capture_height_map_complete());

    // 2. Static instancing 컨테이너의 비동기 준비 상태 승격 및 월드 바운딩 박스 재계산 검증
    let mut scene_manager = SceneManager::create_scene_manager();
    let placeholder_mesh = newRcRefCell(MeshData {
        _name: String::from("quad_placeholder"),
        _bound_box: BoundingBox::create_bounding_box(&Vector3::new(-0.5, -0.5, -0.5), &Vector3::new(0.5, 0.5, 0.5)),
        _skeleton_data_list: Vec::new(),
        _animation_data_list: Vec::new(),
        _geometry_data_list: Vec::new(),
    });
    let model_data = newRcRefCell(ModelData {
        _model_data_name: String::from("cliff_model"),
        _mesh_name: String::from("cliff_mesh"),
        _local_transform: nalgebra::Matrix4::new_translation(&Vector3::new(0.0, 5.0, 0.0)),
        _mesh_data: placeholder_mesh.clone(),
        _is_render_camera: true,
        _is_render_shadow: true,
        _material_instance_data_list: Vec::new(),
        _collision: rust_engine_3d::scene::collision::CollisionData::default(),
        _compound_collisions: Vec::new(),
        _socket_data_map: std::collections::HashMap::new(),
    });

    let (container_obj, _container_transform) = RenderObjectData::create_render_object_data(
        uuid::Uuid::new_v4(),
        &String::from("cliff_instancing_container"),
        &model_data,
        &RenderObjectCreateInfo::default(),
        None,
    );
    let container_rc = newRcRefCell(container_obj);

    let (mut child_obj, _child_transform) = RenderObjectData::create_render_object_data(
        uuid::Uuid::new_v4(),
        &String::from("cliff_child_0"),
        &model_data,
        &RenderObjectCreateInfo {
            _scene_object_type: SceneObjectType::Default,
            _model_data_name: String::from("cliff_model"),
            _position: Vector3::zeros(),
            _rotation: Vector3::zeros(),
            _scale: Vector3::new(1.0, 1.0, 1.0),
            ..Default::default()
        },
        None,
    );
    // 애니메이션 미초기화 상태에서 세이브 데이터 로드 및 레이어 접근 시 패닉 없음을 검증
    let dummy_save = RenderObjectSaveData {
        _render_object_name: String::from("cliff_child_0"),
        _animation_play_infos: Vec::new(),
        _animation_buffer: Some(AnimationBuffer::create_animation_buffer(4)),
    };
    child_obj.load_render_object_save_data(&dummy_save);
    assert!(!child_obj.has_animation());
    let _ = child_obj.get_animation_play_info(AnimationLayer::ActionLayer);

    let child_rc = newRcRefCell(child_obj);
    container_rc.borrow_mut().register_instancing_render_object(&child_rc);
    let container_id = container_rc.borrow().get_object_id();
    scene_manager._static_render_object_map.insert(container_id, container_rc.clone());

    assert!(!scene_manager.are_all_render_objects_ready());

    // 실제 메쉬 로딩 완료 시뮬레이션 (더 큰 바운딩 박스 교체)
    let real_bbox =
        BoundingBox::create_bounding_box(&Vector3::new(-10.0, -5.0, -10.0), &Vector3::new(10.0, 20.0, 10.0));
    let dummy_geometry = newRcRefCell(rust_engine_3d::vulkan_context::geometry_buffer::GeometryData {
        _geometry_name: String::from("cliff_geom"),
        _vertex_buffer_data: rust_engine_3d::vulkan_context::buffer::BufferData::default(),
        _index_buffer_data: rust_engine_3d::vulkan_context::buffer::BufferData::default(),
        _vertex_index_count: 36,
        _geometry_bounding_box: real_bbox.clone(),
    });
    placeholder_mesh.borrow_mut()._bound_box = real_bbox;
    placeholder_mesh.borrow_mut()._geometry_data_list.push(dummy_geometry);

    assert!(container_rc.borrow_mut().check_and_update_ready_state());
    assert!(scene_manager.are_all_render_objects_ready());
    assert!(child_rc.borrow().is_ready());
    assert_eq!(container_rc.borrow().get_instancing_render_object_transforms().len(), 1);
    assert_eq!(
        container_rc.borrow().get_instancing_render_object_transforms()[0][(1, 3)],
        5.0
    );
    assert!((container_rc.borrow().get_bounding_box()._max.y - 25.0).abs() < 1e-3);
}

#[test]
fn test_capture_reset_and_pending_push_constants_on_async_ready() {
    use nalgebra::Vector3;
    use rust_engine_3d::renderer::push_constants::PushConstantParameter;
    use rust_engine_3d::scene::bounding_box::BoundingBox;
    use rust_engine_3d::scene::capture_height_map::{CaptureHeightMap, CaptureHeightMapState};
    use rust_engine_3d::scene::mesh::MeshData;
    use rust_engine_3d::scene::model::ModelData;
    use rust_engine_3d::scene::render_object::{RenderObjectCreateInfo, RenderObjectData};

    // 1. CaptureHeightMap reset_capture_height_map 검증 (씬 종료 시 잔류 readback 제거)
    let mut capture = CaptureHeightMap::create_capture_height_map(uuid::Uuid::new_v4());
    capture._state = CaptureHeightMapState::WaitingTerrainReadback { _target_frame: 42 };
    assert!(!capture.is_capture_height_map_complete());
    capture.reset_capture_height_map();
    assert_eq!(capture.get_state(), CaptureHeightMapState::Idle);
    assert!(capture.is_capture_height_map_complete());
    assert!(!capture.need_to_read_back_height_map(42));

    // 2. 미준비(unready) 상태에서 설정한 PushConstant 파라미터가 ready 승격 시 보존/소진되는지 검증
    let unready_mesh = newRcRefCell(MeshData {
        _name: String::from("pending_pc_mesh"),
        _bound_box: BoundingBox::create_bounding_box(&Vector3::new(-1.0, -1.0, -1.0), &Vector3::new(1.0, 1.0, 1.0)),
        _skeleton_data_list: Vec::new(),
        _animation_data_list: Vec::new(),
        _geometry_data_list: Vec::new(),
    });
    let model_data = newRcRefCell(ModelData {
        _model_data_name: String::from("pending_pc_model"),
        _mesh_name: String::from("pending_pc_mesh"),
        _local_transform: nalgebra::Matrix4::identity(),
        _mesh_data: unready_mesh.clone(),
        _is_render_camera: true,
        _is_render_shadow: true,
        _material_instance_data_list: Vec::new(),
        _collision: rust_engine_3d::scene::collision::CollisionData::default(),
        _compound_collisions: Vec::new(),
        _socket_data_map: std::collections::HashMap::new(),
    });
    let (mut render_object, _transform) = RenderObjectData::create_render_object_data(
        uuid::Uuid::new_v4(),
        &String::from("pending_pc_obj"),
        &model_data,
        &RenderObjectCreateInfo::default(),
        None,
    );
    assert!(!render_object.is_ready());
    render_object.set_push_constant_parameter("_alpha", &PushConstantParameter::Float(0.5));
    assert!(render_object._pending_push_constants.contains_key("_alpha"));

    let dummy_geometry = newRcRefCell(rust_engine_3d::vulkan_context::geometry_buffer::GeometryData {
        _geometry_name: String::from("geom_pc"),
        _vertex_buffer_data: rust_engine_3d::vulkan_context::buffer::BufferData::default(),
        _index_buffer_data: rust_engine_3d::vulkan_context::buffer::BufferData::default(),
        _vertex_index_count: 3,
        _geometry_bounding_box: BoundingBox::default(),
    });
    unready_mesh.borrow_mut()._geometry_data_list.push(dummy_geometry);

    assert!(render_object.check_and_update_ready_state());
    assert!(render_object.is_ready());
    assert!(render_object._pending_push_constants.is_empty());
}

#[test]
fn test_skeletal_material_detection_with_placeholder_mesh_and_safe_render_pass_lookup() {
    use nalgebra::Vector3;
    use rust_engine_3d::scene::bounding_box::BoundingBox;
    use rust_engine_3d::scene::material::MaterialData;
    use rust_engine_3d::scene::material_instance::{MaterialInstanceData, SKELETAL_GBUFFER_RENDER_PASS_NAME};
    use rust_engine_3d::scene::mesh::MeshData;
    use rust_engine_3d::scene::model::ModelData;
    use std::collections::HashMap;

    let placeholder_mesh = newRcRefCell(MeshData {
        _name: String::from("quad"),
        _bound_box: BoundingBox::create_bounding_box(&Vector3::new(-1.0, -1.0, -1.0), &Vector3::new(1.0, 1.0, 1.0)),
        _skeleton_data_list: Vec::new(),
        _animation_data_list: Vec::new(),
        _geometry_data_list: Vec::new(),
    });

    let skeletal_material = newRcRefCell(MaterialData {
        _material_data_name: String::from("common/render_skeletal_object"),
        _render_pass_pipeline_data_map: HashMap::new(),
        _material_parameters: serde_json::Map::new(),
        _is_translucent: false,
    });

    let mut render_pass_map = HashMap::new();
    render_pass_map.insert(
        String::from(SKELETAL_GBUFFER_RENDER_PASS_NAME),
        vec![String::from("render_pass_skeletal_gbuffer/render_object")],
    );

    let skeletal_mat_inst = newRcRefCell(MaterialInstanceData {
        _material_instance_data_name: String::from("weapons/wooden_club"),
        _material_data: skeletal_material,
        _material_parameters: serde_json::Map::new(),
        _render_pass_pipeline_data_names_map: render_pass_map,
        _pipeline_binding_data_map: HashMap::new(),
        _default_pipeline_binding_name: String::new(),
    });

    // 존재하지 않는 렌더 패스 조회 시 패닉하지 않고 빈 슬라이스를 반환하는지 검증
    assert!(skeletal_mat_inst.borrow().get_render_pass_pipeline_data_names("depth_prepass_static").is_empty());
    assert_eq!(
        skeletal_mat_inst.borrow().get_render_pass_pipeline_data_names(SKELETAL_GBUFFER_RENDER_PASS_NAME).len(),
        1
    );
    assert!(skeletal_mat_inst.borrow().is_skeletal_material_instance());

    // 메쉬가 아직 placeholder("quad")여서 애니메이션 데이터가 없더라도 스켈레탈 머티리얼로 판별되는지 검증
    let weapon_model = ModelData {
        _model_data_name: String::from("weapons/wooden_club"),
        _mesh_name: String::from("weapons/wooden_club"),
        _local_transform: nalgebra::Matrix4::identity(),
        _mesh_data: placeholder_mesh,
        _is_render_camera: true,
        _is_render_shadow: true,
        _material_instance_data_list: vec![skeletal_mat_inst],
        _collision: rust_engine_3d::scene::collision::CollisionData::default(),
        _compound_collisions: Vec::new(),
        _socket_data_map: HashMap::new(),
    };
    assert!(!weapon_model._mesh_data.borrow().has_animation_data());
    assert!(weapon_model.has_skeletal_animation_or_material());
}

#[test]
fn test_mesh_late_binding_and_pending_animation_flush() {
    use rust_engine_3d::scene::animation::{
        AnimationNodeCreateInfo, AnimationPlayArgs, SkeletonDataCreateInfo, SkeletonHierarchyTree,
    };
    use rust_engine_3d::scene::bounding_box::BoundingBox;
    use rust_engine_3d::scene::mesh::{MeshData, MeshDataCreateInfo};
    use rust_engine_3d::scene::model::ModelData;
    use rust_engine_3d::scene::render_object::{AnimationLayer, RenderObjectCreateInfo, RenderObjectData};
    use std::collections::HashMap;

    let placeholder_mesh = newRcRefCell(MeshData {
        _name: String::from("quad"),
        _bound_box: BoundingBox::default(),
        _skeleton_data_list: Vec::new(),
        _animation_data_list: Vec::new(),
        _geometry_data_list: Vec::new(),
    });

    let model_data = newRcRefCell(ModelData {
        _model_data_name: String::from("actors/player"),
        _mesh_name: String::from("actors/player"),
        _local_transform: nalgebra::Matrix4::identity(),
        _mesh_data: placeholder_mesh,
        _is_render_camera: true,
        _is_render_shadow: true,
        _material_instance_data_list: Vec::new(),
        _collision: rust_engine_3d::scene::collision::CollisionData::default(),
        _compound_collisions: Vec::new(),
        _socket_data_map: HashMap::new(),
    });

    let create_info = RenderObjectCreateInfo::default();
    let (mut render_object, _) = RenderObjectData::create_render_object_data(
        uuid::Uuid::new_v4(),
        &String::from("player_object"),
        &model_data,
        &create_info,
        None,
    );

    // 1. 초기 상태: 메쉬가 플레이스홀더이므로 본 카운트는 0, 애니메이션 버퍼는 None
    assert_eq!(render_object.get_bone_count(), 0);
    assert!(render_object._animation_buffer.is_none());

    // 2. 비동기 로딩 중 애니메이션 재생 시도: 본 카운트가 맞지 않으므로 _pending_animations에 보관
    let anim_mesh_create_info = MeshDataCreateInfo {
        _skeleton_create_infos: vec![SkeletonDataCreateInfo {
            _name: String::from("root"),
            _transform: nalgebra::Matrix4::identity(),
            _hierarchy: SkeletonHierarchyTree::default(),
            _bone_names: vec![String::from("root"), String::from("spine"), String::from("head")],
            _inv_bind_matrices: vec![nalgebra::Matrix4::identity(); 3],
        }],
        _animation_node_create_infos: vec![vec![
            AnimationNodeCreateInfo::default(),
            AnimationNodeCreateInfo::default(),
            AnimationNodeCreateInfo::default(),
        ]],
        ..Default::default()
    };
    let dummy_anim_mesh = newRcRefCell(MeshData::create_mesh_data(
        &String::from("player_idle"),
        anim_mesh_create_info,
        Vec::new(),
    ));
    assert_eq!(dummy_anim_mesh.borrow().get_bone_count(), 3);

    let play_args = AnimationPlayArgs::default();
    render_object.set_animation(&dummy_anim_mesh, &play_args, AnimationLayer::BaseLayer);

    // 드랍되지 않고 _pending_animations에 안전하게 보관됨
    assert!(render_object._pending_animations[AnimationLayer::BaseLayer as usize].is_some());

    // 3. 실제 메쉬 로드 완료 시뮬레이션: 본 카운트 3인 스켈레탈 메쉬 장착
    let loaded_mesh_create_info = MeshDataCreateInfo {
        _skeleton_create_infos: vec![SkeletonDataCreateInfo {
            _name: String::from("root"),
            _transform: nalgebra::Matrix4::identity(),
            _hierarchy: SkeletonHierarchyTree::default(),
            _bone_names: vec![String::from("root"), String::from("spine"), String::from("head")],
            _inv_bind_matrices: vec![nalgebra::Matrix4::identity(); 3],
        }],
        ..Default::default()
    };
    let loaded_mesh = newRcRefCell(MeshData::create_mesh_data(
        &String::from("actors/player"),
        loaded_mesh_create_info,
        Vec::new(),
    ));
    assert_eq!(loaded_mesh.borrow().get_bone_count(), 3);

    render_object._mesh_data = loaded_mesh;
    render_object.initialize_animation_play_info();

    // 4. 본 카운트 갱신, 본 버퍼 할당 및 대기 애니메이션 자동 플러시 확인
    assert_eq!(render_object.get_bone_count(), 3);
    assert!(render_object._animation_buffer.is_some());
    assert_eq!(
        render_object._animation_buffer.as_ref().unwrap()._animation_buffer.len(),
        3
    );
    // 플러시되어 BaseLayer의 애니메이션이 정상 등록됨
    let base_info = &render_object._animation_play_infos[AnimationLayer::BaseLayer as usize];
    assert!(base_info.is_valid());
    assert_eq!(
        base_info._animation_mesh.as_ref().unwrap().borrow()._name,
        "player_idle"
    );
}

#[test]
fn test_transfer_queue_and_ownership_transfer_support() {
    use ash::vk;
    use rust_engine_3d::vulkan_context::queue::{QueueFamilyDataList, QueueFamilyIndices};

    let indices = QueueFamilyIndices {
        _graphics_queue_index: 0,
        _present_queue_index: 0,
        _compute_queue_index: 1,
        _transfer_queue_index: 2, // 독립 전송 큐 패밀리
        _sparse_binding_queue_index: 0,
    };

    let queue_family_data_list = QueueFamilyDataList {
        _graphics_queue: vk::Queue::null(),
        _present_queue: vk::Queue::null(),
        _transfer_queue: vk::Queue::null(),
        _queue_family_index_list: vec![0, 1, 2],
        _queue_family_count: 3,
        _queue_family_indices: indices.clone(),
    };

    // 1. Dedicated Transfer Queue 판별 로직 검증 (0 != 2 -> true)
    let is_dedicated = queue_family_data_list._queue_family_indices._transfer_queue_index
        != queue_family_data_list._queue_family_indices._graphics_queue_index;
    assert!(is_dedicated);

    // 2. Queue Family Ownership Transfer 배리어 파라미터 유효성 검증
    let subresource_range = vk::ImageSubresourceRange {
        aspect_mask: vk::ImageAspectFlags::COLOR,
        base_mip_level: 0,
        level_count: 1,
        base_array_layer: 0,
        layer_count: 1,
    };

    let barrier = vk::ImageMemoryBarrier {
        src_access_mask: vk::AccessFlags::TRANSFER_WRITE,
        dst_access_mask: vk::AccessFlags::SHADER_READ,
        old_layout: vk::ImageLayout::TRANSFER_DST_OPTIMAL,
        new_layout: vk::ImageLayout::SHADER_READ_ONLY_OPTIMAL,
        src_queue_family_index: queue_family_data_list._queue_family_indices._transfer_queue_index,
        dst_queue_family_index: queue_family_data_list._queue_family_indices._graphics_queue_index,
        image: vk::Image::null(),
        subresource_range,
        ..Default::default()
    };

    assert_eq!(barrier.src_queue_family_index, 2);
    assert_eq!(barrier.dst_queue_family_index, 0);
    assert_ne!(barrier.src_queue_family_index, barrier.dst_queue_family_index);
}

#[test]
fn test_terrain_sync_and_essential_load_complete_gating() {
    use rust_engine_3d::scene::bounding_box::BoundingBox;
    use rust_engine_3d::scene::mesh::MeshData;
    use rust_engine_3d::scene::model::ModelData;
    use rust_engine_3d::scene::render_object::{RenderObjectCreateInfo, RenderObjectData, SceneObjectType};
    use rust_engine_3d::utilities::system::{RcRefCell, newRcRefCell};
    use std::collections::HashMap;

    let dummy_mesh = newRcRefCell(MeshData {
        _name: String::from("dummy_mesh"),
        _bound_box: BoundingBox::default(),
        _skeleton_data_list: Vec::new(),
        _animation_data_list: Vec::new(),
        _geometry_data_list: Vec::new(),
    });

    let dummy_model = newRcRefCell(ModelData {
        _model_data_name: String::from("dummy_model"),
        _mesh_name: String::from("dummy_mesh"),
        _local_transform: nalgebra::Matrix4::identity(),
        _mesh_data: dummy_mesh,
        _is_render_camera: true,
        _is_render_shadow: true,
        _material_instance_data_list: Vec::new(),
        _collision: rust_engine_3d::scene::collision::CollisionData::default(),
        _compound_collisions: Vec::new(),
        _socket_data_map: HashMap::new(),
    });

    // 1. Terrain 오브젝트와 비-지형 Prop 오브젝트 모의 생성
    let terrain_info = RenderObjectCreateInfo {
        _scene_object_type: SceneObjectType::Terrain,
        _model_data_name: String::from("dummy_model"),
        ..Default::default()
    };
    let (mut terrain_obj, _) = RenderObjectData::create_render_object_data(
        uuid::Uuid::new_v4(),
        &String::from("terrain"),
        &dummy_model,
        &terrain_info,
        None,
    );
    terrain_obj.set_ready(true); // 지형은 Sync로 즉시 준비 완료

    let prop_info = RenderObjectCreateInfo {
        _scene_object_type: SceneObjectType::Default,
        _model_data_name: String::from("dummy_model"),
        ..Default::default()
    };
    let (mut prop_obj, _) = RenderObjectData::create_render_object_data(
        uuid::Uuid::new_v4(),
        &String::from("prop"),
        &dummy_model,
        &prop_info,
        None,
    );
    prop_obj.set_ready(false); // 일반 프랍은 비동기로 아직 로딩 중
    prop_obj._is_render_height_map = true; // 과거에는 이 플래그로 인해 블로킹되었음

    let static_objects: Vec<RcRefCell<RenderObjectData>> = vec![newRcRefCell(terrain_obj), newRcRefCell(prop_obj)];

    // 2. 필수 렌더 오브젝트 판정: 오직 Terrain만 검사하므로 비-지형 객체가 unready여도 통과해야 함
    let are_essential_ready = static_objects.iter().all(|obj| {
        let borrowed = obj.borrow();
        if borrowed._scene_object_type == SceneObjectType::Terrain && !borrowed.is_ready() {
            false
        } else {
            true
        }
    });
    assert!(
        are_essential_ready,
        "Terrain이 준비 완료되었으므로 필수 판정이 통과해야 합니다."
    );

    // 3. 지형이 미준비된 경우 차단 검증
    static_objects[0].borrow_mut().set_ready(false);
    let are_essential_ready_after = static_objects.iter().all(|obj| {
        let borrowed = obj.borrow();
        if borrowed._scene_object_type == SceneObjectType::Terrain && !borrowed.is_ready() {
            false
        } else {
            true
        }
    });
    assert!(
        !are_essential_ready_after,
        "Terrain이 미완료 상태일 때는 진입이 차단되어야 합니다."
    );
}

#[test]
fn test_render_object_socket_and_material_synchronization() {
    use nalgebra::{Matrix4, Vector3};
    use rust_engine_3d::scene::animation::INVALID_BONE_INDEX;
    use rust_engine_3d::scene::bounding_box::BoundingBox;
    use rust_engine_3d::scene::mesh::MeshData;
    use rust_engine_3d::scene::model::ModelData;
    use rust_engine_3d::scene::render_object::{RenderObjectCreateInfo, RenderObjectData, SceneObjectType};
    use rust_engine_3d::scene::socket::{Socket, SocketData, SocketDataCreateInfo};
    use rust_engine_3d::utilities::system::newRcRefCell;
    use std::collections::HashMap;

    let dummy_mesh = newRcRefCell(MeshData {
        _name: String::from("dummy_mesh"),
        _bound_box: BoundingBox::default(),
        _skeleton_data_list: Vec::new(),
        _animation_data_list: Vec::new(),
        _geometry_data_list: Vec::new(),
    });

    let dummy_model = newRcRefCell(ModelData {
        _model_data_name: String::from("dummy_model"),
        _mesh_name: String::from("dummy_mesh"),
        _local_transform: nalgebra::Matrix4::identity(),
        _mesh_data: dummy_mesh,
        _is_render_camera: true,
        _is_render_shadow: true,
        _material_instance_data_list: Vec::new(),
        _collision: rust_engine_3d::scene::collision::CollisionData::default(),
        _compound_collisions: Vec::new(),
        _socket_data_map: HashMap::new(),
    });

    let obj_info = RenderObjectCreateInfo {
        _scene_object_type: SceneObjectType::Default,
        _model_data_name: String::from("dummy_model"),
        ..Default::default()
    };

    let (mut render_obj, _) = RenderObjectData::create_render_object_data(
        uuid::Uuid::new_v4(),
        &String::from("char_obj"),
        &dummy_model,
        &obj_info,
        None,
    );

    let socket_data = newRcRefCell(SocketData::create_socket_data(
        &"SOCKET_WEAPON".to_string(),
        &SocketDataCreateInfo {
            _parent_bone: "hand_r".to_string(),
            _position: Vector3::new(1.0, 2.0, 3.0),
            _rotation: Vector3::zeros(),
            _scale: Vector3::new(1.0, 1.0, 1.0),
        },
        INVALID_BONE_INDEX,
    ));

    let socket = newRcRefCell(Socket {
        _socket_data: socket_data,
        _transform: Matrix4::identity(),
    });

    let mut sockets = HashMap::new();
    sockets.insert("SOCKET_WEAPON".to_string(), socket.clone());
    render_obj._sockets = sockets;

    // 소켓 트랜스폼 갱신 전 검증 (초기 identity)
    let identity_mat = Matrix4::<f32>::identity();
    assert_eq!(socket.borrow()._transform, identity_mat);

    // update_all_sockets 호출 후 부모 본 및 로컬 트랜스폼 반영 검증
    render_obj.update_all_sockets();
    let updated_transform = socket.borrow()._transform;
    assert_ne!(updated_transform, identity_mat);
    assert_eq!(updated_transform[(0, 3)], 1.0);
    assert_eq!(updated_transform[(1, 3)], 2.0);
    assert_eq!(updated_transform[(2, 3)], 3.0);
}

#[test]
fn test_material_texture_pin_and_gc_protection() {
    use std::time::{Duration, Instant};

    // 1. 머티리얼 인스턴스가 참조하는 비-엔진 텍스처 엔트리 생성 및 Pin 등록
    let meta_data = MetaData::default();
    let mut mat_texture_entry: ResourceEntry<String> = ResourceEntry::new(
        String::from("PolygonNatureBiomes/Plants/FlowersFlat_01"),
        meta_data.clone(),
    );
    mat_texture_entry.pin(); // load_material_instance_data_list에서 수행되는 텍스처 Pin

    // 2. 비동기/지연 로딩 완료 시뮬레이션
    mat_texture_entry.set_loaded_data(newRcRefCell(String::from("TextureGPUData")));
    assert!(mat_texture_entry.is_loaded());
    assert!(mat_texture_entry.is_pinned());

    // 3. 비교용: Pin되지 않은 일반 리소스 엔트리
    let mut unpinned_entry: ResourceEntry<String> =
        ResourceEntry::new(String::from("temporary_unused_texture"), meta_data);
    unpinned_entry.set_loaded_data(newRcRefCell(String::from("TempData")));
    assert!(unpinned_entry.is_loaded());
    assert!(!unpinned_entry.is_pinned());

    // 4. 30초(DEFAULT_RESOURCE_GC_TIMEOUT_SEC) 이상 경과 시뮬레이션
    let timeout = Duration::from_secs(30);
    let t0 = Instant::now();

    // 4-1. 최초 미사용 감지 시점 기록
    assert!(!unpinned_entry.check_and_update_gc(t0, timeout));
    assert!(unpinned_entry._unused_start_time.is_some());

    // 4-2. 35초 후 GC 실행
    let t_35s = t0 + Duration::from_secs(35);

    // Pin되지 않은 엔트리는 타임아웃 경과로 만료 대상(true) 판정
    assert!(unpinned_entry.check_and_update_gc(t_35s, timeout));

    // Pin된 머티리얼 텍스처는 35초 후에도 절대 만료 대상(false)이 되지 않으며 로드 상태 유지
    assert!(!mat_texture_entry.check_and_update_gc(t_35s, timeout));
    assert!(mat_texture_entry.is_loaded());
    assert!(mat_texture_entry._unused_start_time.is_none());
}
