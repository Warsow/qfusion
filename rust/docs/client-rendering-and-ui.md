# Client Runtime, Rendering, and UI

## Crate boundaries

- `rust/qf-render/` owns GPU and presentation, with `world/`, `model/`, `fx/`, `canvas/`, `overlay/`, plus `renderer.rs`, `scene.rs`, `camera.rs`, `map.rs`, and `headless.rs`.
- `rust/qf-client/` owns platform/application state. Its layout includes `session/local.rs`, `session/hud_sync.rs`, `hud/runtime/exec/`, `hud/runtime/env/`, `frame.rs`, `app_commands.rs`, plus `app.rs`, `main.rs`, `cli.rs`, `content.rs`, `command.rs`, `config/`, `input/`, `hud/`, `ui/`, `audio.rs`, and `screenshot.rs`.
- `qf-render` has no `winit`, `qf-client`, or desktop UI dependency. `qf-client` remains the `winit`, filesystem, configuration, and audio integration shell.

## Five future-ready architectural seams

1. **`ClientSession` multiplayer seam** — `session/mod.rs` provides `ClientSession`, `ActiveSession`, `SessionSnapshot`, and `SessionPlayer`. Freeplay and Bomb sessions share one backend-independent step contract; future `NetworkSession` code can add UDP prediction and snapshot reconciliation.
2. **`ClientCommand` bus** — `command.rs` and `input/` route keyboard, mouse, menu, keybind, and recorder actions through `CommandQueue`. This is the future seam for console/cvar/Rhai commands and `+action` / `-action` bindings.
3. **`LoadedMap` / `RenderMapData` `MapIr` seam** — `qf-client::content::LoadedMap` hides raw BSP/entity/lightgrid details. `qf-render::map::RenderMapData` supplies world meshes, submodels, and light/material access for a format-independent `MapIr::RenderAdapter`.
4. **`SceneFrame` / `SceneRenderer` / `Frustum` seam** — `scene.rs` unifies world, model, and fx preparation/drawing. `camera.rs` provides `CameraView` and a future `Frustum` seam for PVS/culling, dynamic lights, viewweapons, and skeletal models.
5. **`OverlayRenderer` / `HudController` / `UiManager` seam** — `qf-render::canvas` and `qf-render::overlay` provide 2D draw IR and 3D HUD passes. `qf-client::hud` owns Warsow layouts/presets/runtime state; `qf-client::ui` owns menus/editor modal state.

## Rendering pipeline

`Renderer` (`qf-render/src/renderer.rs`) owns the window surface and frame submission. It asks `SceneRenderer` to prepare/draw world, model, and fx content, then uses `OverlayRenderer` for `Canvas` and optional overlay extensions.

### 3D scene

- `world/` batches BSP shaders, stage uniforms, reversed-Z depth, and skyboxes. Material and sky implementations are split into `world/material.rs` and `world/sky.rs`.
- `model/` renders MD3 and baked IQM props. Loading, skins, GPU surfaces, `strip_extension`, `surface_looks`, and `tag_matrix` live in `model/mesh.rs`; `model/mod.rs` owns prop placement and `ModelRenderer`.
- `fx/` owns CPU effect state and GPU effects. Stock projectile/hit/sprite/beam assets and math live in `fx/assets.rs`; state/update logic remains in `fx/mod.rs` and GPU upload/draw in `fx/render.rs`. Bomb explosion events also add a warm, 0.6-second render-only light; the four brightest active lights are applied to the BSP lightmap stage and lit model surfaces without entering simulation state.

### Overlay and headless output

`canvas/` contains pixel-space draw primitives and typography. `overlay/` combines `HudModelPass` and `HudPass` over the scene. `HudController` in `qf-client` builds the same `Canvas` for live frames and `--screenshot`; `headless.rs` consumes it without a window.

## Application and session flow

`main.rs` is a thin binary entrypoint and `lib.rs` exposes testable client subsystems. `app.rs` routes winit events and redraw ticks while `session/` owns the active freeplay or Bomb session and fixed-tick accumulator. `input/router.rs` emits `InputState` updates and `ClientCommand`s, keeping UI and recorder state out of session-rule bypasses.

## Configuration and screenshots

`config/` owns shared config paths, HUD layout persistence, and keybind parsing. `content.rs` mounts game archives and returns `LoadedMap`. `screenshot.rs` builds a session and `Canvas`, then delegates PNG rendering to `qf_render::headless`. Repeatable `--shot-light x,y,z` arguments inject static full-intensity explosion lights for headless visual checks.
