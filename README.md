# RustEngine3D

An open source Rust Vulkan 3D renderer built with [`ash`](https://github.com/ash-rs/ash) and SDL2.

- Demo: https://github.com/ubuntunux/rust_engine_3d_demo
- Features video: https://www.youtube.com/watch?v=lAMA23NmRTI

## Subsystems (`src/`)
- **`vulkan_context/`**: Vulkan instance/device, swapchain, descriptor sets, barriers, and command buffers.
- **`renderer/` & `render_pass/`**: Deferred PBR pipeline (`RenderOption` / `RenderQualityLevel` in `src/renderer/renderer_data/mod.rs`), G-Buffer, CSM & DPSM point-light shadows, precomputed atmosphere & volumetric clouds, FFT ocean, TAA, auto-exposure, DoF, and god rays.
- **`scene/`**: Scene graph, bounding boxes/OBB, cameras, lighting, and skeletal animation with cross-character bone-name retargeting.
- **`effect/`**: GPU/CPU particle and stylized mesh effects.
- **`core/` & `resource/`**: Service locator (`engine_service_locator.rs`), async resource streaming, DDS texture cooking, 2-pass UI layout, and hinted `DynamicFontAtlas`.
- **`audio/`**: 3D spatial audio listener and mixer wrapper with dedicated async loading lane.
- **`ecs/`, `physics/`, `utilities/`**: Lightweight entity/physics helpers, math (`LH Y-up`, `YZX` Euler), and profiling.

## Verification
```bash
cargo fmt --check
cargo test
```

See [AGENTS.md](./AGENTS.md) for submodule invariants and shader/mirror rules.
