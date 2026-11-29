# Architecture, High-Level Seams, and Roadmap

## Architectural Principles

1. **Engine-owned boundaries over framework lock-in**: The port uses focused crates (`wgpu`, `winit`, `cpal`, `bevy_ecs`, `rhai`) behind engine-defined types rather than adopting a full-stack game engine. No `bevy_ecs::Entity`, `World`, `wgpu`, or `cpal` type crosses the `qf-engine` public API.
2. **Headless, deterministic core**: `qf-engine` has zero GPU, windowing, or audio-device dependencies. Simulation advances in fixed **125 Hz** (8 ms) steps driven by caller-supplied time accumulators, using ordered collections (`BTreeMap`/`BTreeSet`), explicit slot/lump iteration order, and seeded `xorshift64*` RNG substreams (`Rng::substream`) with no wall-clock access.
3. **Behavioral fidelity where gameplay depends on it**: Warsow movement (`pmove`), brush/patch collision (`DIST_EPSILON = 1/32`), weapon timings/values, armor absorption (66%), and Bomb and Defuse rules follow the C++ reference and are guarded by repeatable trace, state-hash, and replay tests.
4. **Presentation reads snapshots, never mutates rules**: Rendering, HUD widgets, immediate-mode menus, and audio consume read-only views (`SimView`, published per-tick `HudState`) and drained event streams (`SimEvent`, `GameEvent`, `SoundEvent`). User interactions cross back into simulation only as commands or per-tick inputs.

---

## Crate Dependency Graph & Data Flow

```mermaid
flowchart TB
  subgraph Client["qf-client (Desktop Binary)"]
    WIN[winit Window & Input]
    UI[HUD Canvas, Menus & HUD Editor]
    REN[wgpu Renderer: World, MD3 Props, 2D HUD/FX]
    GS[game_sound: Listener + Event Routing]
    RUN[LocalSim / BombSession Accumulator]
  end

  subgraph Audio["qf-audio"]
    AS[AudioSystem + SoundCache]
    MIX[Lock-free SPSC 128-Voice Mixer + Spatializer]
    CPAL[cpal Output Stream]
  end

  subgraph Engine["qf-engine (Headless Core)"]
    CON[content: Vfs, Bsp, ShaderLib, Image, Md3]
    SIM[simulation: Sim, MapEntities ECS, pmove, MoverWorld]
    GAME[game: GameHost, Rhai Sandbox, Roster, Weapons, Pickups]
    SND[sound: SoundEvent, SpeakerSet, MoverSounds]
  end

  MATH["qf-math (Vec, Mat, Angles, Bounds, Pose)"]

  WIN -->|WalkCommand, WeaponInput, UiAction| RUN
  RUN -->|push_input / tick / command| GAME
  RUN -->|push_input / tick| SIM
  GAME -->|owns & steps| SIM
  SIM -->|SimView, SimEvent| RUN
  GAME -->|GameEvent, published HudState| RUN
  RUN -->|poses, projectiles, HUD snapshot| REN
  UI <-->|Canvas / UiAction| WIN
  UI --> REN
  RUN -->|pmove / trigger / mover / blast events| SND
  SND -->|SoundEvent| GS
  GS --> AS
  CON -->|Vfs| AS
  CON -->|WorldMesh, LightmapAtlas, LightGrid, Md3, Shaders| REN
  AS -->|rtrb Commands| MIX --> CPAL
  Engine --> MATH
  Audio --> MATH
  Client --> MATH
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

- **Current state**: `content::vfs::Vfs` provides case-insensitive asset lookup across `.pk3` archives and loose override directories (`later mount wins`). `content::bsp::Bsp` parses `FBSP` v1 and `IBSP` v46/47 maps, `content::shader::ShaderLib` resolves `scripts/*.shader`, `content::image` decodes TGA/PNG/JPG/KTX1 into RGBA mip chains, and `content::md3` parses `IDP3` models. All stay CPU-only inside `qf-engine`.
- **Planned evolution (`MapIr`)**: Today `&Bsp` is passed directly into `qf-client`, `GameHost`, `game_sound`, and CLI tools. The planned **Map IR** introduces a format-agnostic intermediate representation (`MapIr`) between loaders (`FBSP`, `IBSP`, `RBSP`, `.map`, `glTF`) and three narrow engine adapters: `CollisionAdapter` (`CollisionWorld`), `RenderAdapter` (`WorldMesh` + `LightmapAtlas` + `MaterialTable`), and `EntityAdapter` (`&[MapEntity]` + `SubmodelTable`). Step 1 (`content::map::flags` canonical `CONTENTS_*` and `SURF_*` constants) is already in place.

### 3. Spatial & Collision Seam (`PmoveWorld`, `BrushModels`, `MoverWorld`)

Physics, weapons, triggers, and Rhai scripts never traverse raw BSP nodes directly. Instead they query two traits:

- `PmoveWorld` (`simulation/pmove.rs`): `trace(start, mins, maxs, end, contents_mask) -> PmTrace` and `point_contents(point) -> u32`. Implemented for static world model `0` (brushes + Bezier patch facets) by `BspWorld`.
- `BrushModels` (`simulation/entities/mod.rs`): `model_bounds`, `box_touches_model`, and `trace_model(index, pose, sweep, mask)` (`CM_TransformedBoxTrace` over inline brush and patch submodels `*1..*N`).
- `MoverWorld` (`simulation/entities/movers.rs`): An ephemeral per-query composite implementing `PmoveWorld` by combining static `PmoveWorld` traces with live ECS `MoverPose` transforms via `BrushModels::trace_model`. ECS owns mover truth; `MoverWorld` is a stateless spatial projection shared by player `pmove`, weapon hitscan/projectiles, and Rhai `g.trace` / `g.los` / `g.radius_damage`.

### 4. Movement & Trigger Touch Seam (`pmove` + `PmoveTouch`)

- `pmove` (`simulation/pmove.rs`) is a pure function `(world: &W, rules: &PmoveRules, state: &mut PmoveState, cmd: &PmoveCommand) -> PmoveResult` with no dependency on `bevy_ecs`, Rhai, or map entity types. This keeps `pmove` directly testable against procedural C++ trace fixtures and reusable for future client-side prediction.
- Mid-move trigger interaction (jump pads, teleporters, hurt volumes) plugs in via `PmoveTouch::touch_triggers`, implemented in the ECS schedule by `TouchHook` (`simulation/entities/players.rs`) at the exact legacy `PMoveTouchTriggers` point in the step.

### 5. Simulation Boundary (`Sim`, `SimView`, `SimEvent`, `SimLog`)

`Sim` (`simulation/sim.rs`) is the engine-owned simulation facade wrapping `MapEntities` and its private `bevy_ecs::World`:

- **Inputs in**: `add_player` / `remove_player`, `push_input(slot, WalkCommand)`, `push_weapon_input(slot, PlayerInput)`, `set_alive`, `set_noclip`, and `tick(&dyn PmoveWorld, &dyn BrushModels)`.
- **Schedule**: `MapTick` executes on `SingleThreadedExecutor` in strict phase order: `Movement -> Weapons -> Touch -> Movers -> Finish`. External `&dyn PmoveWorld` and `&dyn BrushModels` references are lent for the duration of a single `run_schedule` call through an RAII lifetime-erasing resource guard (`Lend` / `Borrowed` in `schedule.rs`).
- **Outputs out**: `drain_events() -> Vec<SimEvent>` (`Pmove`, `Trigger`, `Weapon`), `view() -> SimView` (`tick`, `PlayerView`s, `MoverPose`s, `Projectile`s), and `state_hash() -> u64` (canonical FNV-1a over resources, lump-ordered map entities, movers, slot-ordered players, and projectiles), backed by `SimLog` record/replay verification.

### 6. Rules & Scripting Seam (`GameHost` <-> Sandboxed Rhai `g.*`)

- **Mechanics vs. rules**: Rust systems inside `Sim` own movement, triggers, movers, hitscan/projectile physics, and armor math. Embedded Rhai scripts (`scripts/gametypes/bomb.rhai`) own match/round state machines, role assignment, objective logic, scoring, and HUD fields.
- **Sandbox**: `GameHost` builds Rhai with `Engine::new_raw()` and deterministic basic packages only—no wall clock (`timestamp`), no filesystem/network, `eval` disabled, `MAX_HOOK_OPERATIONS = 2_000_000` per hook, and strict call-level/expression/collection caps.
- **Transitional player bridge -> target single authority**: `GameHost` owns a single `Sim`, and both gametype data (`GamePlayer(Player)` via `Roster`) and physics/weapon components live on the same `Slot(u8)` entity in `Sim`'s ECS world, synchronized around each tick by `sync_gametype_to_physics` and `sync_physics_to_gametype`. The planned completion splits `GamePlayer` into individual ECS components (`Health`, `Armor`, `TeamC`, `Stats`, `MovementLock`) and routes all damage sources through one synchronous `SimEvent::Damage` pipeline.

### 7. Presentation & UI Seam (`qf-client`)

- **Render-rate read path**: Each redraw frame, `qf-client` advances `LocalSim` or `BombSession` by `0..N` fixed 8 ms ticks using a wall-clock `Duration` accumulator, reads player pose, `MoverPose`s, `Projectile`s, `Inventory` (`WeaponSnapshot`), and the last tick's published `HudState` (`BombHud`), and renders the world (`WorldRenderer`), MD3 props (`ModelRenderer`), and 2D overlay (`HudPass`).
- **Client-owned look & visual shadows**: View angles live on the client so sub-tick mouse deltas at >125 FPS are never dropped, overridden by the simulation only on teleports or round spawns (`view_after_frame`). `PickupView` runs a render-rate visual shadow of item pickup/respawn timers to toggle MD3 visibility in freeplay without touching `Sim`.
- **UI action boundary**: Menus (`Menu`) and the HUD editor (`HudEditor`) switch input routing (`ui_active()`), release the mouse grab, feed neutral movement/fire inputs to the simulation, and emit `UiAction` values applied cleanly between ticks via `GameHost::command` / `change_team` or saved to `hud.toml`.

### 8. Audio Seam (`qf-engine::sound` -> `qf-audio` -> `cpal`)

- `qf-engine::sound` translates `PredictedEvent`s, `TriggerEvent`s, `target_speaker` entities (`SpeakerSet`), and `MoverPose` transitions (`MoverSounds`) into pure value descriptors (`SoundEvent::Play`, `LoopStart`, `LoopStop`).
- `qf-audio::AudioSystem` resolves paths/variants against `SoundCache<Vfs>` on the main thread and pushes non-blocking `Command`s over an `rtrb` SPSC ring buffer to `Mixer`, which performs allocation-free, lock-free resampling, spatial panning/attenuation, priority voice stealing, and mixing inside the `cpal` real-time callback.

### 9. Network & Authority Seam (Planned + `networking-poc`)

- `Sim` is already structured around compact per-slot inputs (`WalkCommand`, `PlayerInput`), deterministic 8 ms ticks, read-only state views, and full `state_hash()` verification.
- The standalone `networking-poc` crate validates a bounded UDP datagram header (`QFNP` v1, 16 bytes, <= 1200-byte MTU budget), wrap-safe 32-bit sequence numbers, and independent simulation (`--sim-hz`) and snapshot (`--snapshot-hz`) loops behind a narrow `InputFrame` / `AuthoritativeState` / `step` boundary.
- Production multiplayer will connect an authoritative headless server running `GameHost`/`Sim` to `qf-client` over UDP with delta-compressed snapshots, client-side `pmove` prediction/reconciliation, remote player interpolation, and adaptive server hitscan rewind capped at **75 ms**.

---

## Consolidated Roadmap

### Implemented Today

- **Workspace & math**: `qf-math`, `qf-engine`, `qf-audio`, `qf-client`, cross-platform determinism CI on Linux/Windows/macOS.
- **Content**: Case-insensitive PK3/directory `Vfs`, `FBSP` v1 / `IBSP` v46/47 parser, Quake `.shader` parser, TGA/PNG/JPG/KTX1 loader with mip generation, lightmap packing, trilinear `LightGrid`, `IDP3` MD3 model parser, and headless `world-audit` / `bsp-inspect` / `entity-survey` tools.
- **Movement & collision**: Reference-matched `pmove` (bunnyhopping, air control, dash, walljump, crouch slide, steps, water, ladders), brush + Bezier patch + transformed submodel collision, `.qfrec` recording, and `qf-movecmp` / C++ `pmove_trace` / `pmove_replay` verification.
- **ECS simulation & gameplay**: Single-threaded 125 Hz `bevy_ecs` schedule (`Movement -> Weapons -> Touch -> Movers -> Finish`), triggers/targets, 5 brush mover types (`MoverWorld`), all 10 weapons (hitscan, projectiles, splash, knockback), sandboxed Rhai `GameHost` with hot reload and replay logs, and complete single-player Bomb and Defuse (`bomb.rhai`).
- **Client & audio**: `wgpu` multi-stage BSP world + skybox + reversed-Z depth + `polygonOffset`, lightgrid-lit MD3 props with pickup visibility, 2D HUD (`UPS`, `FPS`, `REC`, weapon bar, ammo, pinned crosshair, bomb HUD, 2D-projected weapon FX), pause/team/loadout menus, drag-and-drop HUD editor (`hud.toml`, `keybinds.toml`), headless `--screenshot`, and 128-voice spatial `qf-audio`.

### Planned Phases

1. **Phase 1 — Complete ECS & Gameplay Unification** ([details](./simulation-and-gameplay.md#planned-unification-architecture))
   - Split `GamePlayer(Player)` into authoritative ECS components (`Health`, `Armor`, `TeamC`, `Stats`, `MovementLock`), removing `Roster` sync copies and Debug-string player hashing.
   - Route weapon hits, splash blasts (`g.radius_damage`), `trigger_hurt`, mover crush, and telefrags through one synchronous `SimEvent::Damage` + `on_damage` pipeline.
   - Move `Pickups` from standalone client/test state into an ECS system inside `Sim`.
   - Replace cloned entity `Array`s and integer player IDs in Rhai with typed handle wrappers and cached classname indices; promote `Bomb`, `BombSite`, and `Timer` state to ECS components for snapshot replication.

2. **Phase 2 — Map IR & Content Decoupling** ([details](./content-and-map-ir.md#planned-map-ir-architecture))
   - Introduce `CollisionWorld`, `MapEntity`, `SubmodelId`, and `MaterialId` so `qf-client`, `Sim`, `GameHost`, and `qf-audio` stop taking `&Bsp` directly.
   - Build canonical `MapIr` structs, the bit-identical `FBSP -> MapIr` converter, section validation, and the `QFMIR` binary cache (`--no-map-cache` parity check).
   - Add `LoaderRegistry` and `AssetSource` stacking for `IBSP`, `RBSP`, `glTF`/OBJ, and `.map` sources, dev-mode client material hot-reload, and a later `MapDocument` editing layer.

3. **Phase 3 — Dedicated Server & UDP Multiplayer** ([details](./networking.md))
   - Introduce a headless Linux-first dedicated server binary running Bomb and Defuse on `wbomb1` (direct IP connect, accountless player names, optional server password).
   - Build the production UDP transport: unreliable sequenced delta snapshots at configurable target 125 Hz, baseline acks, redundant `UserCmd` streams, and a bounded reliable channel for match/control events.
   - Implement typed ECS snapshot/restore, client-side local player prediction and reconciliation using the shared `pmove`/mover sub-schedule, remote entity interpolation, and server-side pose history with a **75 ms** hitscan lag-compensation cap.
   - Validate under synthetic network impairment up to **200 ms RTT** and **3% packet loss**.

4. **Phase 4 — Presentation, Audio, and Content Polish**
   - **Renderer**: BSP PVS cluster + frustum culling, dynamic lights (forward -> forward+/clustered if profiling requires), skeletal player models (`skm`/MD3) and viewweapons, 3D particle/beam weapon effects, and frame/GPU pass profiling against the 144 FPS typical / 120 FPS 1%-low target (1080p on RTX 2080-class Vulkan 1.2 / DX12 / Metal hardware).
   - **Audio**: Weapon fire/impact/pickup audio driven from `SimEvent`, surface-dependent footsteps, pain/death/water sounds, player-model sound selection, moving entity sound attachment, and category volume controls.
   - **Tooling & modes**: Feature-gated `egui` developer/inspector overlays (`MapEntities`, collision/PVS debug views, network graphs), additional official maps, and secondary gametypes.
