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
    RUN[One Active BombSession OR LocalSim Accumulator]
    AR[AssetRegistry: Shared Arc<AssetManager>]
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
    SND[sound: SoundEvent, ECS Speakers, MoverSounds]
  end

  MATH["qf-math (Vec, Mat, Angles, Bounds, Pose)"]

  AR -->|shared CPU assets| RUN
  AR -->|models / sounds| REN
  AR -->|models / sounds| GS
  WIN -->|WalkCommand, WeaponInput, UiAction| RUN
  RUN -->|push_input / tick / command| GAME
  RUN -->|push_input / tick| SIM
  GAME -->|owns & steps| SIM
  SIM -->|SimView, SimEvent| RUN
  GAME -->|GameEvent, published HudState| RUN
  RUN -->|poses, projectile views, visibility, dynamic models, HUD snapshot| REN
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

- **Current state**: `content::vfs::Vfs` provides case-insensitive asset lookup across `.pk3` archives and loose override directories (`later mount wins`). `content::bsp::Bsp` parses `FBSP` v1 and `IBSP` v46/47 maps, `content::shader::ShaderLib` resolves `scripts/*.shader`, `content::image` decodes TGA/PNG/JPG/KTX1 into RGBA mip chains, `content::md3` parses `IDP3` models, and a bounded IQM v2 loader CPU-bakes one fixed standing pose for static model props. IQM support is intentionally not a skeletal runtime: it has no per-frame animation or GPU skinning.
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

- **Inputs in**: `add_player` / `remove_player`, `push_input(slot, WalkCommand)`, `push_weapon_input(slot, PlayerInput)`, `set_alive`, `set_noclip`, static-enemy spawn/clear/visibility/damage methods, and `tick(&dyn PmoveWorld, &dyn BrushModels)`.
- **Schedule**: `MapTick` executes on `SingleThreadedExecutor` in strict phase order: `Movement -> Weapons -> Touch -> Movers -> Finish`. External `&dyn PmoveWorld` and `&dyn BrushModels` references are lent for the duration of a single `run_schedule` call through an RAII lifetime-erasing resource guard (`Lend` / `Borrowed` in `schedule.rs`).
- **Outputs out**: `drain_events() -> Vec<SimEvent>` (`Pmove`, `Trigger`, `Weapon`, `Pickup`, `Sound`), `view() -> SimView` (`tick`, `PlayerView`s, `MoverPose`s, projectile state plus `ProjectileView` asset metadata), entity asset/visibility requirements, dynamic-model views, and stable-ID `EnemyView`s. Enemy ECS state owns fixed origin/yaw, the canonical standing-player hitbox, health/damageability, model/skin, and visibility; it never adds locomotion or movement-blocking collision. `state_hash() -> u64` canonically hashes resources, lump-ordered map entities, pickups/visibility, speakers, movers, slot-ordered player components, projectiles, dynamic world models, and sorted enemy state, backed by `SimLog` record/replay verification.

### 6. Rules & Scripting Seam (`GameHost` <-> Sandboxed Rhai `g.*`)

- **Mechanics vs. rules**: Rust systems inside `Sim` own player state, movement, triggers, pickups, movers, speakers, hitscan/projectile physics, armor math, and static-enemy combat state. Embedded Rhai scripts (`scripts/gametypes/bomb.rhai`) own match/round state machines, role assignment, objective logic, scoring, and HUD fields. They can create or clear dynamic world models through `g.set_world_model` / `g.clear_world_model`, and create static damageable enemies through `g.spawn_enemy` / `g.spawn_enemy_with_model`, visibility/health helpers, and `g.clear_enemy`.
- **Enemy damage boundary**: `WeaponEvent::EnemyDamage` carries an enemy ID and is distinct from player `WeaponEvent::Damage`. The simulation applies enemy health/clamping exactly once; `GameHost` then calls optional `on_enemy_damage(g, enemy_id, attacker, amount, remaining_health)`. Direct `g.apply_enemy_damage` calls the same hook with attacker `-1`, queued until the containing Rhai hook returns; nested damage callbacks drain in that same host operation. Weapon attacker values are player slots. Reaching zero disables further damage while leaving presentation visibility unchanged unless the script hides, clears, or respawns the enemy. Existing `on_damage(g, victim, attacker, amount)` remains player-only.
- **Sandbox**: `GameHost` builds Rhai with `Engine::new_raw()` and deterministic basic packages only—no wall clock (`timestamp`), no filesystem/network, `eval` disabled, `MAX_HOOK_OPERATIONS = 2_000_000` per hook, and strict call-level/expression/collection caps.
- **Single-authority player state**: `GamePlayer(Player)` and the old sync bridge are retired. Each `Slot(u8)` entity directly owns `TeamC`, `Health`, `Armor`, `PlayerStats`, `Walker`, `Inventory`, `WeaponCmd`, `Alive`, and `Noclip`; `MovementLock` is a world resource. `Roster` is a narrow access layer over those authoritative components, with no per-tick copied player authority or sync passes. The remaining unification work is the common synchronous `SimEvent::Damage` pipeline.

### 7. Presentation & UI Seam (`qf-client`)

- **One active simulation world**: `qf-client` instantiates exactly one mode owner at a time—`BombSession` or `LocalSim`, never both. Both operate the same ECS-backed simulation contract, and startup shares the mounted `Arc<AssetManager>` through `AssetRegistry` so rendering, simulation, and audio resolve one asset registry. Each redraw advances `0..N` fixed 8 ms ticks and reads player pose, `MoverPose`s, projectile asset views, entity visibility, dynamic models, `Inventory` (`WeaponSnapshot`), and published `HudState` (`BombHud`).
- **Client-owned look, simulation-owned visibility**: View angles live on the client so sub-tick mouse deltas at >125 FPS are never dropped, overridden by the simulation only on teleports or round spawns (`view_after_frame`). Pickup respawn/visibility is authoritative in `Sim`; there is no client `PickupView` shadow. `ModelRenderer` consumes `EntityAssetRequirements.visible` and renders dynamic-model and static-enemy ECS entities as on-demand `DynamicProp`s instead of a hardcoded `DYNAMIC_WORLD_MODELS` table. IQM enemies are CPU-baked to one standing pose, while MD3 props retain their existing frame/attachment path; hidden dynamic props are skipped at draw time.
- **UI action boundary**: Menus (`Menu`) and the HUD editor (`HudEditor`) switch input routing (`ui_active()`), release the mouse grab, feed neutral movement/fire inputs to the simulation, and emit `UiAction` values applied cleanly between ticks via `GameHost::command` / `change_team` or saved to `hud.toml`.

### 8. Audio Seam (`qf-engine::sound` -> `qf-audio` -> `cpal`)

- `qf-engine::sound` translates `PredictedEvent`s, `TriggerEvent`s, ECS `SpeakerComp` / `MoverSoundComp` data, pickups, projectiles, and mover pose transitions into pure value descriptors (`SoundEvent::Play`, `LoopStart`, `LoopStop`). `target_speaker` loops and one-shots are triggered through `G_UseTargets`; `GameSound::from_ecs` initializes speaker and mover audio from ECS queries plus `speaker_warnings()` rather than re-parsing `&bsp.parsed_entities`.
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

- **Workspace & math**: `qf-math`, `qf-engine`, `qf-audio`, `qf-client`, cross-platform determinism CI on Linux/Windows/macOS.
- **Content**: Case-insensitive PK3/directory `Vfs`, `FBSP` v1 / `IBSP` v46/47 parser, Quake `.shader` parser, TGA/PNG/JPG/KTX1 loader with mip generation, lightmap packing, trilinear `LightGrid`, `IDP3` MD3 model parser, bounded IQM v2 parsing with a fixed standing-pose bake, skin mappings for static props, and headless `world-audit` / `bsp-inspect` / `entity-survey` tools.
- **Movement & collision**: Reference-matched `pmove` (bunnyhopping, air control, dash, walljump, crouch slide, steps, water, ladders), brush + Bezier patch + transformed submodel collision, `.qfrec` recording, and `qf-movecmp` / C++ `pmove_trace` / `pmove_replay` verification.
- **ECS simulation & gameplay**: Single-threaded 125 Hz `bevy_ecs` schedule (`Movement -> Weapons -> Touch -> Movers -> Finish`), single-authority `Slot` player components, in-place ordered projectile stepping with `ShotAssets`, deterministic ECS pickups and visibility, `target_speaker` / mover sound components, hashed dynamic world models, script-owned static enemies with stable IDs, canonical player hitboxes, typed player/enemy weapon targets, 5 brush mover types (`MoverWorld`), all 10 weapons, sandboxed Rhai `GameHost` with hot reload and replay logs, and complete single-player Bomb and Defuse (`bomb.rhai`). Static IQM enemies have no AI or runtime skeletal animation.
- **Client & audio**: one active `BombSession` or `LocalSim` sharing `AssetRegistry`'s `Arc<AssetManager>`; `wgpu` world + model/effect rendering driven by ECS entity asset visibility and on-demand dynamic props; 3D projectiles, hits, beams, and explosion/trail sprites; 2D HUD/menus/editor; headless screenshots; and 128-voice spatial `qf-audio` initialized from ECS speaker, pickup, projectile, and mover state/events.
- **Performance observability**: opt-in CPU Chrome/Perfetto traces spanning engine ticks, loaders, rendering and `wgpu` internals; collision scopes; supported-adapter GPU pass timestamps; structured `RUST_LOG` diagnostics; and lock-free audio callback statistics.

### Planned Phases

1. **Phase 1 — Finish ECS & Gameplay Unification** ([details](./simulation-and-gameplay.md#planned-unification-architecture))
   - **Implemented Tier 1**: authoritative slot player components with `Roster` as a direct ECS view, in-place `Shot` entities and `ShotAssets`, ECS pickups/visibility, ECS speakers/mover sound specs, dynamic world models, and a single-simulation client with shared assets are complete.
   - Route weapon hits, splash blasts (`g.radius_damage`), `trigger_hurt`, mover crush, and telefrags through one synchronous `SimEvent::Damage` + `on_damage` pipeline.
   - Replace cloned entity `Array`s and integer player IDs in Rhai with typed handle wrappers and cached classname indices; move remaining network-relevant `ScriptState` fields (`Bomb`, `BombSite`, `Timer`, and related state) into typed ECS components. Replace remaining `Debug`-formatted `ScriptState` hashing with explicit canonical fields once the component boundaries stabilize.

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
   - **Audio**: Extend the implemented event/ECS audio path with surface-dependent footsteps, pain/death/water sounds, player-model sound selection, moving player attachment, and category volume controls.
   - **Tooling & modes**: Feature-gated `egui` developer/inspector overlays (`MapEntities`, collision/PVS debug views, network graphs), additional official maps, and secondary gametypes.
