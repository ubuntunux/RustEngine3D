# RustEngine3D Submodule Rules & Core Invariants

Applies when editing `RustEngine3D/` standalone or as a submodule of `StoneAge`.

## 1. Code Style & Safety
- **Struct Fields & Unused Bindings**: Prefix **all** struct fields (`pub` and private) and unused bindings with `_` (e.g., `pub _slot_index: usize`, `_window_size`).
- **Constants & Error Handling**: Prefer named `SCREAMING_SNAKE_CASE` constants over inline magic numbers; avoid blind `.unwrap()` in runtime paths; keep comments concise and in English.
- **Service Locator Aliasing**: `engine_service_locator.rs` `get_*_mut()` casts raw pointers to `&mut`—never hold overlapping `&mut` references to the same manager.

## 2. Vulkan, Shader & 3D Invariants
- **Separated Global Samplers**: User material/UI/font/particle textures use `uniform texture2D` (`DescriptorResourceType::Image`) + `g_samplers[SAMPLER_*]`.
- **Push Constants `≤128B` & `std430` `mat3`**: Keep every `#[repr(C)]` push-constant struct `≤128B` and pad `mat3` columns to 16B (`[[f32; 4]; 3]`).
- **Specialization Masks (5 Passes)**: Add any `RenderOption` bit (`src/renderer/renderer_data/mod.rs`) read by specialized shaders (`composite_gbuffer`, `render_shadow_ao`, `render_final`, `render_atmosphere`, `render_fft_ocean`) to `*_SPECIALIZATION_MASK`.
- **LH Y-Up, CW Front-Face & YZX Euler**: Procedural meshes must satisfy `(b - a).cross(&(c - a)).dot(&normal) > 0` for `vk::FrontFace::CLOCKWISE`.
- **Mirror & Test**: After editing `engine_resources/`, mirror into the parent repo via `sync_engine_resources.sh --apply` (from `StoneAge/.agents/skills/stoneage-engine-pitfalls/scripts/`), and run `cargo fmt --check` + `cargo test`. Never run `git commit` or `git push` unless explicitly instructed.
