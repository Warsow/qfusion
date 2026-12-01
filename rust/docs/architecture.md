# Architecture, High-Level Seams, and Roadmap

## Architectural Principles

1. **Engine-owned boundaries over framework lock-in**: The port uses focused crates (`wgpu`, `winit`, `cpal`, `bevy_ecs`, `rhai`) behind engine-defined types rather than adopting a full-stack game engine. No `bevy_ecs::Entity`, `World`, `wgpu`, or `cpal` type crosses the `qf-sim` / `qf-content` public API.
2. **Headless, deterministic core**: `qf-sim` and `qf-content` have zero GPU, windowing, or audio-device dependencies. Simulation advances in fixed **125 Hz** (8 ms) steps driven by caller-supplied time accumulators, using ordered collections (`BTreeMap`/`BTreeSet`), explicit slot/lump iteration order, and seeded `xorshift64*` RNG substreams (`Rng::substream`) with no wall-clock access.
3. **Behavioral fidelity where gameplay depends on it**: Warsow movement (`pmove`), brush/patch collision (`DIST_EPSILON = 1/32`), weapon timings/values, armor absorption (66%), and Bomb and Defuse rules follow the C++ reference and are guarded by repeatable trace, state-hash, and replay tests.
4. **Presentation reads snapshots, never mutates rules**: Rendering, HUD widgets, immediate-mode menus, and audio consume read-only views (`SimView`, published per-tick `HudState`) and drained event streams (`SimEvent`, `GameEvent`, `SoundEvent`). User interactions cross back into simulation only as commands or per-tick inputs.

---

## Crate Dependency Graph & Data Flow

```mermaid
flowchart TB
  subgraph Render["qf-render (window-system-agnostic GPU)"]
    GC[GpuContext]
    MAP[map::RenderMapData]
    CAM[camera::CameraView / Frustum seam]
    SCENE[scene::SceneRenderer<br/>world / model / fx]
    CANVAS[canvas::Canvas]
    OVERLAY[overlay::OverlayRenderer<br/>HudModelPass / HudPass / OverlayExtension]
    HEAD[headless]
  end

  subgraph Client["qf-client (desktop shell)"]
    CLI[cli]
    LOADED[content::LoadedMap]
    INPUT[input + command::CommandQueue]
    SESSION[session::ClientSession / ActiveSession / SessionSnapshot]
    HUD[hud::HudController]
    UI[ui::UiManager]
    AUDIO[audio::GameSound]
    APP[thin App]
  end

  subgraph Audio["qf-audio"]
    AS[AudioSystem + SoundCache]
    MIX[128-voice mixer + spatializer]
  end

  subgraph Game["qf-game"]
    GAME[GameHost / Rhai rules]
  end

  subgraph Sim["qf-sim"]
    SIM[Sim / fixed 125 Hz schedule]
  end

  subgraph Content["qf-content"]
    CON[Vfs / BSP / shaders / images / MD3-IQM]
  end

  MATH["qf-math"]
  CON --> MATH
  SIM --> CON
  SIM --> MATH
  GAME --> SIM
  LOADED --> MAP
  CON --> LOADED
  MAP --> SCENE
  GC --> SCENE
  GC --> OVERLAY
  GC --> HEAD
  CAM --> SCENE
  SESSION -->|read-only snapshot| SCENE
  SESSION -->|events| HUD
  SESSION -->|events| AUDIO
  INPUT --> SESSION
  INPUT --> APP
  HUD --> CANVAS
  UI --> CANVAS
  CANVAS --> OVERLAY
  SCENE --> APP
  OVERLAY --> APP
  AUDIO --> AS --> MIX
  CON --> AS
  Client --> MATH
  Render --> MATH
```
---

## The High-Level Seams

The codebase is organized around nine explicit seams so simulation, content formats, presentation, audio, scripting, and future networking can evolve independently.

### 1. Math & Coordinate Seam (`qf-math`)

All crates share `qf-math` (`Vec2`, `Vec3`, `Vec4`, `Mat3`, `Mat4`, `Affine2D`, `Angles`, `ViewAngles`, `Basis`, `Bounds`, `Pose`).

- **World coordinates**: Quake right-handed Z-up (`+X` forward, `+Y` left, `+Z` up) in game units (`f32`).
- **Pitch convention boundary**: Client camera `ViewAngles` use positive pitch looking **up**, while legacy entity/network `Angles` (`pmove`, `Combatant`) use positive pitch looking **down**. Conversion happens explicitly through `ViewAngles::to_entity()` and `Angles::to_view()`, plus 16-bit quantized network/command angles (`angle_to_short` / `short_to_angle`).
- **GPU pod boundary**: `qf-math` stays dependency-free by default and enables `#[repr(C)]` `bytemuck::{Pod, Zeroable}` derives in `qf-client` via the `bytemuck` Cargo feature.

### 2. Content & Map Representation Seam (`content` -> `MapIr`)

- **Current state**: `content::vfs::Vfs` provides case-insensitive asset lookup across `.pk3` archives and loose override directories (`later mount wins`). `content::bsp::Bsp` parses `FBSP` v1 and `IBSP` v46/47 maps, `content::shader::ShaderLib` resolves `scripts/*.shader`, `content::image` decodes TGA/PNG/JPG/KTX1 into RGBA mip chains, `content::md3` parses `IDP3` models, and a bounded IQM v2 loader CPU-bakes one fixed standing pose for static model props. IQM support is intentionally not a skeletal runtime: it has no per-frame animation or GPU skinning.
- **Planned evolution (`MapIr`)**: Today `&Bsp` is passed through `qf-client::content::LoadedMap` and `qf-render::map::RenderMapData` adapters, with CLI tools using the map representation directly. The planned **Map IR** introduces a format-agnostic intermediate representation (`MapIr`) between loaders (`FBSP`, `IBSP`, `RBSP`, `.map`, `glTF`) and three narrow engine adapters: `CollisionAdapter` (`CollisionWorld`), `RenderAdapter` (`WorldMesh` + `LightmapAtlas` + `MaterialTable`), and `EntityAdapter` (`&[MapEntity]` + `SubmodelTable`). Step 1 (`content::map::flags` canonical `CONTENTS_*` and `SURF_*` constants) is already in place.

### 3. Spatial & Collision Seam (`PmoveWorld`, `BrushModels`, `MoverWorld`)

Physics, weapons, triggers, and Rhai scripts never traverse raw BSP nodes directly. Instead they query two traits:

- `PmoveWorld` (`qf-sim/src/movement/pmove/`): `trace(start, mins, maxs, end, contents_mask) -> PmTrace` and `point_contents(point) -> u32`. Implemented for static world model `0` (brushes + Bezier patch facets) by `BspWorld`.
- `BrushModels` (`qf-sim/src/entities/brush_models.rs`): `model_bounds`, `box_touches_model`, and `trace_model(index, pose, sweep, mask)` (`CM_TransformedBoxTrace` over inline brush and patch submodels `*1..*N`).
- `MoverWorld` (`qf-sim/src/entities/movers/world.rs`): A stateless per-query projection combining static world traces with live ECS `MoverPose` transforms via `BrushModels::trace_model`. `MoverPoseCache` stores the ephemeral `&[MoverPose]` slice borrowed from `MoverWorld`, avoiding ownership or per-query allocation; ECS remains the authority and the cache is shared by player `pmove`, weapon hitscan/projectiles, and Rhai `g.trace` / `g.los` / `g.radius_damage`.
### 4. Movement & Trigger Touch Seam (`pmove` + `PmoveTouch`)

- `pmove` (`simulation/pmove.rs`) is a pure function `(world: &W, rules: &PmoveRules, state: &mut PmoveState, cmd: &PmoveCommand) -> PmoveResult` with no dependency on `bevy_ecs`, Rhai, or map entity types. This keeps `pmove` directly testable against procedural C++ trace fixtures and reusable for future client-side prediction.
- Mid-move trigger interaction (jump pads, teleporters, hurt volumes) plugs in via `PmoveTouch::touch_triggers`, implemented in the ECS schedule by `TouchHook` (`simulation/entities/players.rs`) at the exact legacy `PMoveTouchTriggers` point in the step.

### 5. Simulation Boundary (`Sim`, `SimView`, `SimEvent`, `SimLog`)

`Sim` (`qf-sim/src/sim.rs`) is the engine-owned simulation facade over `MapEntities` and its private pure `bevy_ecs::World`:

- **Composable ECS components**: `Placement`, `Hitbox`, `Health`, `MaxHealth`, `Alive`, `Damageable`, `Knockback`, `EntityVisible`, `EntityAssets`, and `EntitySkin` compose map props, movers, players, Bomb state, and static combat targets. The retired `Enemy*` component duplicates, `Combatant`/`EnemyCombatant` snapshots, `Weapons`, `Roster` authority, and `Res<Movers>` are not ECS simulation authority.
- **Single-threaded `MapTick` schedule**: Pure `bevy_ecs::Query` systems execute with `Local`, `Res`, and `run_if` conditions in `Movement -> Weapons -> Touch -> Movers -> Objectives -> Finish` phase order. Borrowed Pmove/Brush collision worlds use unwind-safe lifetime-erasing resources and no public `bevy_ecs::Entity` IDs.
- **Mover entities**: `Mover` entities own team, placement, brush model, speeds, limits, flags, occupants, and pushed/carry/crush state. `MoverWorld` exposes them to weapons and movement through cached `MoverPose` slices. Every overlapping occupant may be carried/pushed; blocked movers reverse or emit the canonical crush damage pipeline. Rotating movers carry riders but do not rotate rider view yaw.
- **Canonical state hashing**: `state_hash` is a zero-allocation binary FNV-1a 64 digest with explicit little-endian primitive, lengths, enums, and ordered collection encoding in `qf-sim`. `bevy_ecs::Entity` IDs and `Debug` strings do not enter the digest.
- **Outputs**: `drain_events()` yields `SimEvent::{Pmove, Damage, Killed, Trigger, Weapon, Pickup, Sound}` in tick order. `view()` yields read-only `SimView`; `SimLog` records inputs and hash checkpoints. Player/enemy/component hitboxes remain authoritative in ECS.
### 6. Rules & Scripting Seam (`GameHost` <-> Sandboxed Rhai `g.*`)

- **Mechanics vs. rules**: Rust systems in `qf-sim` own movement, triggers, weapons, pickups, movers, collision, armor, and ECS objectives. `qf-game` embeds both `bomb.rhai` and `freeplay.rhai`; scripts own match/round state and HUD fields.
- **Direct `Core` ownership**: `GameHost` directly owns `Core`; there is no `Arc<Mutex<Core>>`. `HostScope` is the unwind-safe RAII bridge that lends `Core` to typed Rhai handle APIs and restores thread-local scope on normal exit or unwind.
- **Cached entity catalog**: `EntityCatalog` contains stable `by_classname` and `by_targetname` indices plus entity properties/bounds. Rhai uses `PlayerHandle`, `EntHandle`, and `SiteHandle` wrappers instead of cloned integer entity arrays.
- **Unified synchronous damage**: weapon damage, radius blasts, hurt volumes, mover crush, and telefrags enter the deterministic `SimEvent::Damage` pipeline. A zero-health transition emits `SimEvent::Killed` in the same ordered pipeline; `GameHost` dispatches the corresponding script hooks synchronously.
- **ECS objectives**: `BombObjective`, `BombSite`, and `ScheduledTimer` are typed ECS resources/components in `qf-sim`, not opaque script-only fields. Bomb/freeplay scripts mutate and query them through `GameHost` APIs.
- **Sandbox**: `Engine::new_raw()` has deterministic packages, no filesystem/network/wall clock/eval, bounded hook operations, expression/call/collection limits, and fault-policy control. Scripts compile and hot-reload through `qf-game/src/host/`.
### 7. Presentation & UI Seam (`qf-render` + `qf-client`)

- **Rendering presentation (`qf-render`)**: `GpuContext`, `CameraView`, `RenderMapData`, `SceneFrame`, and `SceneRenderer`; `world/`, `model/`, and `fx/` own 3D rendering, while `canvas/` and `overlay/` own 2D draw IR and HUD passes.
- **Platform shell (`qf-client`)**: `app.rs`, `main.rs`, `cli.rs`, `content.rs`, `input/`, `app_commands.rs`, `frame.rs`, `session/`, `hud/`, `ui/`, `audio.rs`, and `screenshot.rs` own platform, configuration, session, and presentation concerns.
- **Active session**: `ActiveSession::Local` owns the local `LocalGameSession`, and `session/local.rs` hosts the unified Bomb/freeplay-backed local simulation. `session/hud_sync.rs` publishes HUD state, `frame.rs` connects it to redraw work, and `app_commands.rs` routes application commands.
- **Shared frame contract**: `SessionSnapshot` supplies read-only presentation data. `SceneFrame`/`SceneRenderer` owns 3D rendering, and `OverlayRenderer` receives `Canvas` plus future overlay extensions. Menus and HUD emit `ClientCommand`s through `CommandQueue` without mutating rules.
### 8. Audio Seam (`qf-sim::sound` -> `qf-audio` -> `cpal`)

- `qf-sim::sound` translates `PredictedEvent`s, `TriggerEvent`s, ECS `SpeakerComp` / `MoverSoundComp` data, pickups, projectiles, and mover pose transitions into pure value descriptors (`SoundEvent::Play`, `LoopStart`, `LoopStop`). `target_speaker` loops and one-shots are triggered through `G_UseTargets`; `GameSound::from_ecs` initializes speaker and mover audio from ECS queries plus `speaker_warnings()` rather than re-parsing `&bsp.parsed_entities`.
- `qf-audio::AudioSystem` resolves paths/variants against `SoundCache<Vfs>` on the main thread and pushes non-blocking `Command`s over an `rtrb` SPSC ring buffer to `Mixer`, which performs allocation-free, lock-free resampling, spatial panning/attenuation, priority voice stealing, and mixing inside the `cpal` real-time callback.

### 9. Network & Authority Seam (Planned + `networking-poc`)

- `Sim` is already structured around compact per-slot inputs (`WalkCommand`, `PlayerInput`), deterministic 8 ms ticks, read-only state views, and full `state_hash()` verification.
- The standalone `networking-poc` crate validates a bounded UDP datagram header (`QFNP` v1, 16 bytes, <= 1200-byte MTU budget), wrap-safe 32-bit sequence numbers, and independent simulation (`--sim-hz`) and snapshot (`--snapshot-hz`) loops behind a narrow `InputFrame` / `AuthoritativeState` / `step` boundary.
- Production multiplayer will connect an authoritative headless server running `GameHost`/`Sim` to `qf-client` over UDP with delta-compressed snapshots, client-side `pmove` prediction/reconciliation, remote player interpolation, and adaptive server hitscan rewind capped at **75 ms**.

### Cross-Cutting Observability

- **Profiling backend**: Engine/client hot paths use `profiling::scope!`, which compiles out without a backend. `qf-client --features profile` enables its `tracing` backend plus `tracing-chrome`, so `qfusion`, `wgpu-core`, and `wgpu-hal` CPU spans share a single Perfetto-compatible Chrome trace.
- **Structured diagnostics**: `qf-client` owns subscriber initialization (`fmt` + `EnvFilter`), while headless crates emit `tracing` events without initializing a subscriber. `RUST_LOG` controls console verbosity; legacy shader diagnostic environment variables map into equivalent filters.
- **GPU and real-time audio timing**: GPU timestamp queries are feature-gated and ring-buffered; unsupported adapters fall back cleanly. The `cpal` callback never enters a subscriber or profiling macro and instead exposes relaxed-atomic audio runtime counters to the client control thread.
- **Determinism boundary**: Instrumentation never modifies `Sim` state, hashes, seeded RNG, Rhai sandbox capabilities, or ECS iteration order. Collision-loop scopes are separately feature-gated to avoid changing hot-loop performance during ordinary frame profiling. See [Performance Profiling and Tracing](./profiling.md).

---

## Consolidated Roadmap

### Implemented Today

- **Workspace & math**: `qf-math`, `qf-content`, `qf-sim`, `qf-game`, `qf-render`, `qf-audio`, `qf-client`, cross-platform determinism CI on Linux/Windows/macOS.
- **Content**: Case-insensitive PK3/directory `Vfs`, `FBSP` v1 / `IBSP` v46/47 parser, Quake `.shader` parser, TGA/PNG/JPG/KTX1 loader with mip generation, lightmap packing, trilinear `LightGrid`, `IDP3` MD3 model parser, bounded IQM v2 parsing with a fixed standing-pose bake, skin mappings for static props, and headless `world-audit` / `bsp-inspect` / `entity-survey` tools.
- **Movement & collision**: Reference-matched `pmove`, brush + Bezier patch + transformed submodel collision, `.qfrec` recording, and `qf-movecmp` / C++ `pmove_trace` / `pmove_replay` verification.
- **ECS & gameplay unification — Phase 1 complete**: composable ECS components, pure `Query`/`Local` systems, `MapTick` (`Movement -> Weapons -> Touch -> Movers -> Objectives -> Finish`), slot/player and mover authority, multi-slot carry/push/crush, unified `SimEvent::Damage` + `SimEvent::Killed`, direct `GameHost` `Core` ownership with unwind-safe `HostScope`, `EntityCatalog`, typed `PlayerHandle`/`EntHandle`/`SiteHandle`, ECS `BombObjective`/`BombSite`/`ScheduledTimer`, and canonical binary FNV-1a `qf-sim`/`GameHost` state hashes. `freeplay.rhai` and `bomb.rhai` share the same host and local-session path.
- **Client & audio**: `ActiveSession::Local` and `LocalGameSession` share assets and session state; `frame.rs`, `app_commands.rs`, and `session/hud_sync.rs` connect redraw/HUD updates to presentation. `wgpu` world/model/effect rendering, 2D HUD/menus/editor, headless screenshots, and the 128-voice spatial `qf-audio` path are implemented.
- **Performance observability**: opt-in CPU Chrome/Perfetto traces spanning engine ticks, loaders, rendering and `wgpu` internals; collision scopes; supported-adapter GPU pass timestamps; structured `RUST_LOG` diagnostics; and lock-free audio callback statistics.

### Remaining Phases

1. **Phase 1 — ECS & Gameplay Unification — Complete** ([details](./simulation-and-gameplay.md#completed-unification-architecture))
   - No remaining Phase 1 implementation work; this seam is the authority baseline for all later content and multiplayer work.

2. **Phase 2 — Map IR & Content Decoupling** ([details](./content-and-map-ir.md#planned-map-ir-architecture))
   - Introduce `CollisionWorld`, `MapEntity`, `SubmodelId`, and `MaterialId` so `qf-client`, `qf-sim`, `qf-game`, and `qf-audio` stop taking `&Bsp` directly.
   - Build canonical `MapIr` structs, the bit-identical `FBSP -> MapIr` converter, section validation, and the `QFMIR` binary cache (`--no-map-cache` parity check).
   - Add `LoaderRegistry` and `AssetSource` stacking for `IBSP`, `RBSP`, `glTF`/OBJ, and `.map` sources, dev-mode client material hot-reload, and a later `MapDocument` editing layer.

3. **Phase 3 — Dedicated Server & UDP Multiplayer** ([details](./networking.md))
   - Introduce a headless Linux-first dedicated server binary running Bomb and Defuse on `wbomb1` (direct IP connect, accountless player names, optional server password).
   - Build the production UDP transport: unreliable sequenced delta snapshots at configurable target 125 Hz, baseline acks, redundant `UserCmd` streams, and a bounded reliable channel for match/control events.
   - Implement typed ECS snapshot/restore, client-side local-player prediction/reconciliation using shared `pmove`/mover systems, remote entity interpolation, and server pose history with a **75 ms** hitscan lag-compensation cap.
   - Validate under synthetic network impairment up to **200 ms RTT** and **3% packet loss**.

4. **Phase 4 — Presentation, Audio, and Content Polish**
   - **Renderer**: BSP PVS cluster + frustum culling, dynamic lights (forward -> forward+/clustered if profiling requires), skeletal player models (`skm`/MD3) and viewweapons, 3D particle/beam weapon effects, and frame/GPU pass profiling against the 144 FPS typical / 120 FPS 1%-low target (1080p on Vulkan/DX12/Metal).
   - **Audio**: Extend the ECS event path with surface-dependent footsteps, pain/death/water sounds, player-model sound selection, moving attachments, and category volume controls.
   - **Tooling & modes**: Feature-gated developer/inspector overlays, additional official maps, and secondary gametypes.