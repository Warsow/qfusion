# Client Runtime, Rendering, and UI

`rust/qf-client` owns the platform window, raw mouse/keyboard input, `wgpu` rendering pipelines, `qf-audio` playback glue, HUD/menus, and local configuration files. Nothing in `qf-client` is required to run or test `qf-engine`.

---

## Application Loop & Simulation Runners

`App` (`rust/qf-client/src/main.rs`) implements `winit::application::ApplicationHandler` with `ControlFlow::Poll`:

1. **Input collection**:
   - Raw mouse motion arrives via `DeviceEvent::MouseMotion` while the cursor is grabbed (`CursorGrabMode::Confined` with fallback to `Locked`). The first raw delta after re-grabbing is discarded (`skip_next_motion`) to avoid stale cursor jumps.
   - Look angles (`view_angles`) live on `App` and update every frame (`0.022 * sensitivity` degrees per count, pitch clamped to `±89°`). Because `Sim` only steps on 8 ms ticks, keeping look angles on the client preserves sub-tick mouse responsiveness at high frame rates; simulation angles override `App::view_angles` only when a teleporter fires or a round spawn occurs (`view_after_frame`).
   - `WeaponInput` (`weapon_input.rs`) treats fire (`Left Mouse`) as level-triggered and weapon selection (`1`–`9`/`0`) or scroll-wheel cycling as one-shot commands consumed on the first tick of the next frame that executes at least one 8 ms step.
   - When a menu or the HUD editor is active (`ui_active()`), cursor grab is released, held weapon fire is cleared, and neutral movement commands are fed to the simulation while ticks continue advancing.

2. **One fixed-tick simulation world**:
   - `App` instantiates a **single active mode owner**: `BombSession` for Bomb and Defuse or `LocalSim` for `--freeplay`, never both simultaneously. The inactive world and its accumulator are not constructed.
   - `BombSession` owns `GameHost` (`BOMB_SCRIPT` on `Sim`), converts frame `elapsed` into whole 8 ms ticks, applies pre-round/dead movement locks, drains `SimEvent` / `GameEvent`, and reads lazy published `BombHud` values. `LocalSim` owns a direct `Sim` with `LOCAL_SLOT = 0`, every weapon at max ammo, teleporter look synchronization, and optional `.qfrec` tick logging.
   - Both modes expose the same authoritative ECS snapshot/event contract to rendering and audio. Startup mounts content once and stores the shared `Arc<AssetManager>` in `AssetRegistry`, so the active simulation, `ModelRenderer`, and `GameSound` use the same CPU-side asset manager rather than separate content interpretations.

---

## `wgpu` Rendering Pipeline

`Renderer` (`render.rs`) renders each frame in two passes on a `wgpu` surface configured with `PresentMode::AutoVsync`:

Per-frame world, model, effect, and HUD data is assembled into persistent scratch vectors where needed and uploaded through a reusable `StagingBelt`. Its mapped chunks are recycled after GPU completion, so dynamic uploads no longer allocate transient queue-write staging buffers on every frame.

### 1. 3D World & Model Pass (`begin_world_pass`)

- **Color & depth targets**: World and MD3 shaders render to a non-sRGB `TextureView` (`config.format.remove_srgb_suffix()`) to match legacy gamma-space multi-stage blending, backed by a **reversed-Z `Depth32Float`** buffer cleared to `0.0` (`Mat4::perspective_rh_reversed_z` with near plane `1.0`, far plane `16384.0`, and default horizontal FOV `110°`). Reversed-Z eliminates distant surface z-fighting.
- **`WorldRenderer` (`world.rs`, `bsp.wgsl`)**:
  - Groups triangles by resolved `Shader`, sorting opaque shaders before transparent/sorted shaders and drawing up to `MAX_STAGES = 8` stages per batch using dynamic-offset `StageUniform` buffers.
  - Evaluates `tcmod` (`Affine2D`), `rgbgen`, and `alphagen` waveforms per frame on the CPU and uploads dynamic stage uniforms (`turb` UV distortion, `tcgen environment`/`vector`, lightmap modulation, vertex color modes, and alpha testing run in `bsp.wgsl`).
  - Applies depth bias on shaders declaring `polygonoffset` so wall/floor decals do not shimmer against base geometry.
  - Draws 6-face far skyboxes (`SKY_SIZE = 4096`) when a map references `SURF_SKY` / `skyparms`.
  - Renders inline brush submodels (`*1..*N`) at their live `MoverPose` transforms each frame.
- **`ModelRenderer` (`model_render.rs`, `model.wgsl`)**:
  - Consumes ECS-derived `EntityAssetRequirements` for map props instead of maintaining an independent item classifier. These requirements carry stock/explicit `.md3` references, linked attachments, placement, animation hints, and authoritative `visible` state; pickup items therefore disappear and respawn from simulation `EntityVisible` updates with no client-only timer shadow.
  - Renders dynamic `DynamicModelId` ECS entities as on-demand `DynamicProp`s. This replaces the old hardcoded `DYNAMIC_WORLD_MODELS` table, including the dropped/planted/armed Bomb model, while preserving the normal placement, attachment, visibility, and light-sampling path.
  - Animates pickup items with legacy spin (`90°/s`) and vertical bob (`±3` units at `0.5 Hz`) while keeping flags and bomb-site indicators stationary.
  - Builds multi-stage surface draws, samples directional + ambient lighting at `origin + (0, 0, 16)` from `bsp.lightgrid` (`LightGrid::sample`) with the `RF_MINLIGHT` ambient floor (`0.1`) on lit stages while keeping additive/glow stages fullbright, and interleaves opaque models before translucent world geometry and blended models after it.
- **`FxRenderer` (`fx.rs`, `fx_render.rs`, `fx.wgsl`)**:
  - Loads 3D projectile models from `SimView::projectile_views`, whose `ShotAssets` fields provide the model path, optional-model flag, and loop sound. Impact `.md3` models (`models/weapon_hits/...`), animated explosion/ring/smoke/flare billboard sprites, and view-aligned beam/tracer shaders are resolved through the same stock asset registry; unavailable optional projectile models use the existing corona fallback.
  - Evaluates multi-stage shader `animmap` frames, `tcmod` transforms, and `rgbgen`/`alphagen` waveforms against per-effect age (`shaderTime`) and renders depth-tested against the reversed-Z world buffer.

### 2. 2D Overlay Pass (`HudPass`, `hud.wgsl`)

Draws a single alpha-blended `Canvas` of pixel-space colored `Rect`s (`HudVertex`) over the swapchain view without depth testing. Every 2D element—5x7 bitmap text (`hud.rs`), HUD counters, weapon bar, crosshair, bomb status, menus, and the HUD editor—emits `Rect`s into this one pass.

### ECS-Driven Audio (`game_sound.rs`)

`GameSound::from_ecs` initializes `qf-audio` from the active simulation's ECS queries: static sound references, `SpeakerComp` sounds/initial loop events, `speaker_warnings()`, and `MoverSoundComp` specs. It no longer reparses `&bsp.parsed_entities`; speaker activation, loop toggles, and one-shots arrive as simulation `SoundEvent`s. Pickup sounds are generated from `SimEvent::Pickup`, and projectile loop sounds use `ProjectileView::loop_sound`. The audio cache shares the simulation's `Arc<AssetManager>` from `AssetRegistry` with the renderer.

### Headless Offscreen Screenshot (`headless.rs`)

Passing `--screenshot <out.png>` creates a windowless `wgpu` instance/device, renders `WorldRenderer` + `ModelRenderer` + `FxRenderer` into an `Rgba8Unorm` render target with a `Depth32Float` attachment, maps a row-padded readback buffer, and writes a PNG—allowing visual regression checks in environments without a display server. When `--hud <name>` is also supplied, the same offscreen frame executes the script and renders `HudModelPass` plus `HudPass`; plain screenshots remain world-only.

### Planned Rendering Evolution

- **Visibility & batching**: Consume BSP PVS cluster tables and CPU frustum culling before draw submission, instrumented alongside GPU pass timings to hold **144 FPS typical combat / 120 FPS 1% lows** at 1080p on RTX 2080-class Vulkan 1.2 / DirectX 12 / Metal GPUs.
- **Dynamic lighting & effects**: Add dynamic lights (evaluating simple forward lights before introducing forward+/clustered shading), surface decals and soft particles, and render first-person viewweapons and skeletal player models (`skm` / MD3).
- **Developer overlays**: Add feature-gated `egui` inspection panels in a separate debug pass (never replacing the native HUD/menus).

---

## HUD, Menus, Editor, and Configuration

### HUD Elements (`hud.rs`, `weapon_hud.rs`, `crosshair.rs`, `bomb.rs`)

- **`ups` / `fps` / `record` (`hud.rs`)**: Horizontal speed (`u/s`), smoothed frame rate, and `.qfrec` recording indicator (`REC <ticks>` / `REC SAVED`).
- **`weapons` & `ammo` (`weapon_hud.rs`)**: Reads a `WeaponSnapshot` from the player's `Inventory` each frame, drawing owned weapon cells with ammo counts (shrinking automatically if needed to fit narrow windows) and a current-weapon label + ammo counter (highlighted red at `<= 5` ammo; `--` for infinite-ammo Gunblade).
- **`crosshair` (`crosshair.rs`)**: DPI-aware `Cross`, `Dot`, or `CrossDot` with configurable `size`, `thickness`, `gap`, `scale`, and RGBA `color`, permanently pinned to `Center`/`Middle` (`HudLayout::movable("crosshair") == false`) and hidden while a menu is open.
- **Bomb HUD (`bomb.rs`)**: Displays team scores, round state/timer, attacker/defender role, carrier/armed/arming/defusing progress, and player health/armor from `GameHost::hud`.

### Immediate-Mode Menus (`menu.rs`, `loadout.rs`)

Menus support both mouse hover/click and keyboard (`Up`/`Down`/`Enter`/`Esc`) and emit `UiAction` values:

- **Pause Menu (`Esc`)**: `RESUME`, `HUD SETTINGS`, `LEGACY LAYOUT` (opens `HudEditor`), `QUIT`.
- **Team Join (`M` in Bomb mode)**: `ALPHA`, `BETA`, `SPECTATE` (enables `Noclip` free-flight and keeps the spectator out of active round elimination).
- **Bomb Loadout (`L` in Bomb mode)**: Chooses a primary weapon pair (`RL + EB`, `RL + LG`, or `EB + LG`) and secondary weapon (`PG`, `RG`, `MG`, `GL`, `GB`), issuing `primary` and `secondary` commands to `GameHost` (applied immediately in pre-round or on the next round spawn).

### HUD Settings Menu (`menu.rs`)

**`H`** or **`Pause -> HUD SETTINGS`** opens a mouse/keyboard menu whose selection stays on the edited row. It cycles discovered presets, speed placement (`OFF`, `BOTTOM`, `CENTER`, `SWAP CLOCK`), FPS, minimap, keystate, strafe HUD, item timers, crosshair style, and a Green/White/Cyan/Yellow/Red/Magenta crosshair palette. Changes are immediately applied and persisted to `hud.toml`; changing the preset reloads and logs the active program and precaches its images.

### Interactive Legacy HUD Layout Editor (`hud_editor.rs`)

Opened from **`Pause -> LEGACY LAYOUT`**:

- Click and drag movable elements (`UPS`, `FPS`, `RECORD`, `WEAPONS`, `AMMO`) anywhere on screen; elements automatically snap their `Anchor` (`Left`/`Center`/`Right` × `Top`/`Middle`/`Bottom`) and compute logical margins.
- Keyboard shortcuts: `Tab` / `Shift+Tab` cycle elements, `E` toggles visibility, `+`/`-` adjusts scale (`0.5..=4.0`), `c`/`C` cycles color presets, `r` resets selected element, `R` resets all, `Enter` saves to `hud.toml`, `Esc` cancels and restores the prior layout.
- When `CROSSHAIR` is selected: `X` cycles style (`CROSS` / `DOT` / `CROSS+DOT`), `[`/`]` adjusts arm length, `,`/`.` adjusts thickness, `;`/`'` adjusts center gap.

### Config Persistence (`hud_layout.rs`, `keybinds.rs`)

Stored in `%APPDATA%\qfusion` (Windows) or `$XDG_CONFIG_HOME/qfusion` / `~/.config/qfusion` (Unix):

- **`hud.toml`**: Serializes `HudLayout`, including `hud`, `spec_hud`, FPS/speed/pickup/timer/strafe/keystate/minimap/teammate toggles, `[elements.<name>]`, and `[crosshair]`. Missing files, partial tables, blank preset names, and invalid numeric modes sanitize to safe defaults; `show_speed` is `0..=3`, while minimap and teammate modes are `0..=2`.
- **`keybinds.toml`**: Maps `[keys]` (`sound_test`, `drop_bomb`, `suicide`, `loadout_menu`, `team_menu`, `hud_editor`) to single graphic ASCII characters; duplicate bindings warn and revert the later action in `Action::ALL` order to its default key.
