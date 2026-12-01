# Simulation, ECS, and Gameplay

All gameplay simulation lives in `qf-sim`; rules and Rhai hosting live in `qf-game`. Both crates run without GPU, windowing, or audio-device dependencies.

---

## Fixed 125 Hz ECS Simulation (`Sim` & `MapEntities`)

### Public Boundary vs. Private World

`MapEntities` (`qf-sim/src/entities/map_entities/mod.rs`) owns a private `bevy_ecs::World`. `Sim` (`qf-sim/src/sim.rs`) wraps `MapEntities` as the single simulation entry point used by `qf-client` (`LocalGameSession` / `ActiveSession::Local`), `qf-game::GameHost`, headless tests, and replay harnesses:

- Players are addressed externally by dense **`u8` slot IDs** (`Slot(u8)` component). The slot entity is the single authority for `TeamC`, `Health`, `Armor`, `PlayerStats`, `Walker`, `Inventory`, `WeaponCmd`, `Alive`, and `Noclip`; `MovementLock` is a world resource. `GamePlayer(Player)` and the former `sync_gametype_to_physics` / `sync_physics_to_gametype` bridge no longer exist, and no duplicate gametype authority or sync pass reads/writes them.
- Map entities are addressed externally by **BSP entity-lump index** (`usize`, stored in `LumpIndex` and indexed in `Registry::by_lump`), matching legacy edict numbering. Script-created world props instead use stable `DynamicModelId` values.
- Static enemies are addressed externally by stable **`u32` enemy IDs**. Their private ECS components own fixed origin/yaw, the canonical standing player bounds (`-16/-16/-24` to `16/16/40`), maximum/current health, damageability, model/skin, and visibility. `EnemyView`s are sorted by ID and include dead/hidden entries. Enemies are combat hitboxes only: they do not move, animate, receive knockback, or block player movement.
- Projectiles carry deterministic monotonic `u32` IDs (`ShotIds` resource) and stay as ECS `Shot` entities while alive. Each also carries immutable `ShotAssets` metadata used by `ProjectileView`.
- `bevy_ecs::Entity` IDs never cross the public API and are never included in state hashes.

### The `MapTick` Schedule

Each `Sim::tick(&dyn PmoveWorld, &dyn BrushModels)` advances `Level.tick` by `1` (`TICK_DURATION = 8 ms`, `125 Hz`). `schedule.rs` configures a `bevy_ecs::schedule::Schedule` (`MapTick`) on `SingleThreadedExecutor` with six chained phases:

```text
Phase::Movement  ->  Phase::Weapons  ->  Phase::Touch  ->  Phase::Movers  ->  Phase::Objectives  ->  Phase::Finish
```

1. **`Phase::Movement` (`players::movement`)**: Iterates players in ascending `Slot` order. If `Noclip(true)` is set on the slot, steps `NoclipPlayer`; otherwise constructs a `MoverWorld` over static collision + current `MoverPose`s and runs `WalkPlayer::step_with_outcome` with `TouchHook` (`PmoveTouch`). Records touched mover brush models (`movers::touched_by_player`) and stores `LastTick`.
2. **`Phase::Weapons` (`weapons::step`)**: Runs pure ECS `Query` systems over `Walker`, `Alive`, `Inventory`, `WeaponCmd`, and target hitbox/combat components, steps firing against `MoverWorld` using `SimRng` + `Level.tick`, writes inventory/input/impulses back to the same entities, and appends `WeaponEvent`s to `Outbox`. Surviving `Shot` projectile entities are stepped **in place in ascending `Shot.id` order**; expired/impacting entities are despawned and fresh shots receive `ShotAssets`. There is no per-tick projectile `Vec` reconstruction/diffing pass. `SimView::projectile_views` exposes the authoritative shot plus `model`, `optional_model`, and `loop_sound` metadata.
3. **`Phase::Touch` (`thinks` -> `pickups::step` -> `touch_pass`)**: Runs due thinks/target actions, deterministically respawns due `PickupItem` entities, checks pickup/player bounds against authoritative ECS `Health`, `Armor`, `Inventory`, and `PlayerStats`, toggles `EntityVisible`, emits `SimEvent::Pickup`, and processes volume touches when invoked outside `pmove`. During player walking ticks, trigger thinks and volume touches also execute inside `TouchHook` at the legacy `PMoveTouchTriggers` point of `pmove`.
4. **`Phase::Movers` (`movers_step`)**: Runs mover team thinks and linear/angular pushers (`movers::step`), carrying riders standing on movers, pushing overlapping players, and reversing or crushing on blocked moves (`TriggerEvent::Crush`).
5. **`Phase::Objectives` (`sync_bomb_world_model`)**: Synchronizes the ECS Bomb objective world model only when objective state changes.

6. **`Phase::Finish` (`finish`)**: Clears transient per-run flags (`Run`) at the end of the schedule.

Because `PmoveWorld` and `BrushModels` are borrowed from the caller for a single tick rather than `'static`, `Lend` (`schedule.rs`) stores erased `NonNull` trait pointers in the `Borrowed` resource and clears them in `Drop` (including on unwind).

### Determinism & State Hashing

Cross-platform bit-exactness across Windows, Linux, and macOS is enforced by design:

- **Order independence**: `bevy_ecs` query iteration order is never trusted. Players sort by `Slot`; map entities iterate via `Registry::by_lump` or sort by `LumpIndex`; pickups use lump order and projectiles are stepped and exposed by `Shot.id`; dynamic models sort by `DynamicModelId`; script-visible maps use `BTreeMap`/`BTreeSet` (or sorted Rhai `Map` keys).
- **Substream RNG**: `Rng` (`qf-sim/src/rng.rs`) is an `xorshift64*` generator with `Rng::substream(seed, tick, purpose)` (`SimRng` resource), isolating weapon spread (`RNG_PURPOSE_FIRE`) and script randomness (`ScriptRng`) so adding or reordering systems cannot shift unrelated random draws.
- **Canonical state hashing & logs**:
  - `MapEntities::state_hash` (`qf-sim/src/entities/hash.rs`) computes a zero-allocation binary 64-bit FNV-1a digest over `Level` (`time_ms`, `tick`, `gravity.to_bits()`), `ScriptRng`, every lump slot's components (including `PickupItem`, `EntityVisible`, speaker loop state), canonical `Mover` states, `Occupants`, `Outbox`, slot-ordered player components (`TeamC`, `Health`, `Armor`, `PlayerStats`, `Cmd`, `Walker`, `Inventory`, `WeaponCmd`, `Alive`, `Noclip`), `Shot` projectiles, `DynamicModelId`/`Placement`/assets/visibility world models, and stable-ID-sorted enemy placement, hitbox, combat, visibility, and asset state.
  - `Sim::start_log` / `SimLog::replay` records every input op and per-tick `state_hash`, failing on the exact tick index if a replay diverges.
  - `qf-game::GameHost::state_hash` (`qf-game/src/host/hash.rs`) combines the canonical `qf-sim` digest with typed/canonical Rhai state, and `qf-game::replay::GameLog` (`qfusion-game-recording 1`) records periodic checkpoints across match joins, team changes, commands, and damage.

---

## Map Entities, Triggers, and Movers

### Spawn Filtering

`MapEntities::spawn_for_gametype` (`entities/spawn.rs`) mirrors legacy `G_CanSpawnEntity` filtering (`notfree`, `notduel`, `notteam`, `gametype`, `not_gametype`). `MapEntities::spawn` uses `Gametype::free_for_all()` with `spawn_pickups = true`, so `weapon_*`, `ammo_*`, and `item_*` map entries become direct ECS pickup entities. `GameHost` uses `Gametype::bomb()` with `spawn_pickups = false`; those entries remain in `MapEntities` but their pickup components are disabled and `EntityVisible(false)` hides their models. `info_null` and `info_camp` are discarded at spawn.

### Supported Triggers, Targets, and Movers

| Category | Supported Classnames | Behavior Summary |
|---|---|---|
| Touch & logic triggers | `trigger_push`, `trigger_teleport`, `trigger_hurt`, `trigger_multiple`, `trigger_once`, `trigger_counter`, `trigger_always`, `trigger_relay` | Jump pads (aimed at `target` or `angles`/`speed`, `PUSH_ONCE`, `wait`), teleporters (`SPECTATOR` flag, preserves horizontal speed, sets angles + `PMF_TIME_TELEPORT`, runs `KillBox` telefrag check), hurt volumes (`START_OFF`, `TOGGLE`, `SLOW`, `KILL`, `FALL`), counters, relays. |
| Target actions | `target_relay`, `target_delay`, `target_kill`, `target_print`, `target_teleporter`, `target_speaker`, `func_killbox` | Trigger chains (`target` / `targetname` / `killtarget` / `message`), timed `Think` delays, forced kill/teleport, telefrag volume, and ECS speaker activation. `target_speaker` owns `SpeakerComp` plus `UseKind::Speaker`; `G_UseTargets` toggles loops or emits a one-shot `SimEvent::Sound(SoundEvent)`. |
| Inert markers | `worldspawn`, `target_position`, `info_notnull`, `target_push`, `misc_teleporter_dest`, `info_teleport_destination`, `trigger_gravity` | Spatial aim/destination markers (spawned without warnings; `trigger_gravity` is inert because `pmove` does not read per-edict gravity). |
| Brush movers | `func_door`, `func_door_rotating`, `func_plat`, `func_button`, `func_rotating`, `func_explosive`, `func_wall` | Port of `g_func.cpp`, `g_misc.cpp`, and `SV_Physics_Pusher`: door speed/wait/lip/dmg/health (`damage_mover`)/team chains/`START_OPEN`/`CRUSHER`/`TOGGLE`/80-unit auto trigger field; plat height/lip/trigger field; touch-pressed buttons firing `target`; continuous/toggled rotating brushes with accel/decel; solid/destructible `func_explosive` site props (`TRIGGER_SPAWN`, delayed detonation, round reset) and toggleable `func_wall` brushes. Supported movers may carry `MoverSoundComp` specifications. |

Malformed audio-only `target_speaker` entries are not live behavior entities; their diagnostics are retained in `speaker_warnings()`. `GameSound::from_ecs` consumes the ECS speaker sounds, initial loop events, warnings, and mover sound specs without re-parsing the BSP entity array.

### Dynamic World Models

`MapEntities`/`Sim` support runtime world props as ECS entities with `DynamicModelId`, `Placement`, `EntityAssets`, and `EntityVisible`; they participate in `state_hash` and deterministic dynamic-model views. Rhai exposes `g.set_world_model(id, model, origin, yaw)` and `g.clear_world_model(id)`. `GameHost` automatically synchronizes the Bomb objective model (carried/dropped/planted/armed) after relevant hooks, including round and reload transitions, while the client renders the resulting models as on-demand `DynamicProp`s.

### Static Enemies

Static enemies are a separate authoritative ECS combat type rather than map entities or dynamic-only props. Scripts spawn or replace them with a stable ID, origin, yaw, positive finite health, model path, and optional skin path. The default viciious `tris.iqm` plus `default.skin` is available for `g.spawn_enemy`; `g.spawn_enemy_with_model` accepts an explicit MD3 or IQM model, with `.skin` overrides for IQM. IQM rendering is limited to a CPU-baked standing/idle pose: there is no skeletal runtime, AI, locomotion, enemy movement collision, or knockback. A dead enemy keeps its visual unless the script sets visibility false or clears/respawns it. No enemy is spawned automatically by Bomb.

### Intentional Deviations & Current Limits

- **Deterministic target/delay behavior**: `G_PickTarget` selects the first matching `targetname` in lump order rather than choosing randomly, `target_delay` ignores `random` jitter, and `trigger_relay` omits the `RANDOM` flag.
- **Mover carry/push/crush**: mover systems carry, push, and crush all active overlapping player slots instead of selecting a single lead slot. Rotating movers carry riders but do not rotate rider view yaw.
- **Unhandled map entities**: Across the 38 official Warsow 2.1 maps, all maps spawn cleanly with zero warnings; entities not simulated in `MapEntities` are reported in `unsupported_classnames()` (such as HUD-only `target_location`, `misc_portal_*`, `misc_particles`, `target_give`, and race timer targets). Movers absent from all official maps (`func_train`, `func_bobbing`, `func_pendulum`, `func_conveyor`, `func_door_secret`, etc.) are intentionally unimplemented.

---

## Weapons, Combat, and Pickups

### Weapons (`qf-sim::entities::weapons`, `qf-sim::combat::inventory`, `qf-sim::combat::firing`)

The `qf-sim/src/combat/firing/` firing implementation and `qf-sim/src/entities/weapons/` ECS stepping implement `WEAPON_DEFS`, transcribing all **10 Warsow weapons** from `source/common/facilities/gs_weapondefs.cpp` using their legacy strong-fire parameters (single ammo pool per weapon; legacy weak fire/ammo is omitted):

`Gunblade` (infinite ammo, projectile blast), `Machinegun` (hitscan), `Riotgun` (multi-pellet spread hitscan), `GrenadeLauncher` (gravity + bouncing projectile), `RocketLauncher` (linear splash projectile), `Plasmagun` (rapid splash projectile), `Lasergun` (850-unit continuous beam), `Electrobolt` (high-damage rail hitscan), `Shockwave`, and `Instagun`.

- **`Inventory`**: Tracks owned weapons, ammo counts capped at `ammo_max`, `WeaponState` (`Ready`, `SwitchingDown`, `SwitchingUp`, `Reloading` with `UP_MS = 50` / `DOWN_MS = 50` and `refire_ms`), pending weapon switch requests, and scroll-wheel cycling.
- **`Weapons` firing and projectile stepping**: The firing system is a pure `Query` pass over composed ECS components and `PmoveWorld`; the retired snapshot/authority types `Combatant`, `EnemyCombatant`, `Weapons`, `Roster`, and `Res<Movers>` are absent. The pass receives seed, tick, and `dt_ms`. It resolves hitscan rays against world/mover geometry and live player or enemy AABBs (`±16 × ±16 × -24..40`), computes splash falloff and knockback for players (`1000 * knockback / 200`, capped at `200`), and emits typed `WeaponEvent::{Fired, Tracer, Projectile, Impact, EnemyImpact, Damage, EnemyDamage}`. Active enemies clamp health in the weapon ECS and emit damage only once; dead enemies are removed from target snapshots and do not receive further hits. Visibility is presentation-only, so hiding an alive enemy does not disable its hitbox. The ECS weapon system then steps existing `Shot` entities and fresh launches in deterministic ID order with `PROJECTILE_PRESTEP = 72`, grenade gravity `800`, bounce restitution `0.5`, and 10 s max age; it mutates survivors and despawns only impacts/expiry rather than rebuilding and diffing projectile vectors. `ShotAssets` carries the model path, optional-model flag, and loop sound exposed through `ProjectileView`.

### Combat & Armor Math (`qf-sim::combat`)

`apply_damage_amount` implements the legacy Warsow armor rule (`ARMOR_FRACTION = 0.66`): armor absorbs 66% of incoming damage (up to available armor) and degrades by the exact absorbed amount; remaining damage subtracts from health.

### Item Pickups (`qf-sim::combat::items`, `qf-sim::entities::pickups`)

`ITEM_DEFS` defines 30 world placeable items across weapons (5 s respawn), ammo boxes (20 s), Green/Yellow/Red armor and shards (25 s, tier ceilings 100/125/150/200), small/medium/large/mega/ultra health (15/20/40 s, overheal up to 200 where `ignore_max` is set), and powerups (`Quad`, `Warshell`, `Regen`, 90 s).

Map pickups are authoritative ECS state, not client shadows. During spawn, each supported map item receives `PickupItem` and `EntityVisible(bool)` (`Gametype::free_for_all()` enables pickups; `Gametype::bomb()` leaves disabled item models hidden). In `Phase::Touch`, `pickups::step` performs deterministic respawn checks and player touches in lump/slot order, applies item definitions directly to the player's `Health`, `Armor`, `Inventory`, and `PlayerStats`, switches visibility, and queues `SimEvent::Pickup`. `ModelRenderer` consumes that visibility through `EntityAssetRequirements.visible`, and `GameSound` consumes pickup events. The client-only `PickupView` (`pickup_view.rs`) shadow is retired.

---

## Rhai Gametype Host (`GameHost`) and Bomb & Defuse

### Sandboxed Host (`qf-game::host`)

`qf-game::host::GameHost` compiles and runs `qf-game/scripts/gametypes/bomb.rhai` or `qf-game/scripts/gametypes/freeplay.rhai` on top of `Sim`:

- **Hooks**: `init(g)` and `tick(g)` (required); `start_match(g)`, `on_player_joined(g, id)`, `on_team_change(g, id, team)`, `on_command(g, id, name, args)`, `on_damage(g, victim, attacker, amount)`, `on_enemy_damage(g, enemy_id, attacker, amount, remaining_health)`, `hud(g, id)`, and `on_reload(g, old_version)` (optional).
- **Tick execution (`GameHost::tick`)**:
  1. Steps `Sim::tick` directly on the same ECS world; players already own their authoritative gameplay and physics components, so no pre/post-tick synchronization pass exists.
  2. Drains `SimEvent`s in order: `SimEvent::Damage` carries a normalized player damage request, while `SimEvent::Killed` carries the victim, attacker, and cause; legacy enemy hits and map/weapon damage enter the same host dispatch path.
  3. Dispatches player damage synchronously to `on_damage` and enemy damage to `on_enemy_damage` in deterministic event order. `Killed` follows damage as a separate event after zero-health application. Direct script damage queues callbacks until the containing Rhai hook returns; nested callbacks drain before the next host operation.
  4. Runs the script's `tick(g)` hook.
  5. Invalidates the host HUD cache with `clear_hud()`. `GameHost::hud` and `GameHost::with_hud` then lazily evaluate and cache `hud(g, id)` on demand, at most once per tick per queried player; unqueried players never run the HUD hook.
- **Sandbox & Fault Policy**: `sandboxed_engine()` uses `Engine::new_raw()` with core/arithmetic/logic/string/math/array/map/iterator/fn packages only, disables `eval`, caps operations at `2_000_000` per hook, expression depths at `128/64`, call levels at `32`, strings at 64 KiB, arrays at 16K elements, and maps at 4K entries. Hook overruns or runtime errors increment `faults()`, emit a `script_fault` `GameEvent`, and disable the host if `set_fault_limit` is reached. `reload_script` recompiles and swaps the AST between ticks while preserving `this` while the ECS/host state remains the canonical authority.
- **Script API (`g.*`)**:
  - Clock & RNG: `g.now()` (`tick * 8` ms), `g.rand(count)`.
  - Map & spatial: `g.entities()` returning typed `EntHandle` values, `g.explosives(target)` (`target_explosion` / `func_explosive` blast descriptors), `g.trace(start, end, mins, maxs)`, `g.los(from, to)`, `g.in_world(point)`, `g.radius_damage(origin, radius, damage, falloff)` (all tracing through `MoverWorld`), `g.use_entity(index)`, `g.fire_targets(index)`, `g.set_world_model(id, model, origin, yaw)`, and `g.clear_world_model(id)`.
  - Players & inventory: `g.player_count()`, `g.team(id)`, `g.set_team(id, t)`, `g.alive(id)`, `g.health(id)`, `g.set_health(id, v)`, `g.armor(id)`, `g.set_armor(id, v)`, `g.origin(id)`, `g.velocity(id)`, `g.forward(id)`, `g.spawn_at(id, origin, yaw)`, `g.ghost(id)`, `g.apply_damage(id, amount)`, `g.stat(id, k)`, `g.set_stat(id, k, v)`, `g.clear_weapons(id)`, `g.give_weapon(id, name, ammo)`, `g.select_weapon(id, name)`, `g.weapon(id)`, `g.ammo(id, name)`, `g.set_movement_locked(locked)`, `g.emit(kind, map)`.
  - Static enemies: `g.spawn_enemy(id, origin, yaw, health)` uses the default viciious IQM model and default skin; `g.spawn_enemy_with_model(id, model, skin, origin, yaw, health)` accepts an explicit `.iqm`/`.md3` model path and optional empty skin string (`.skin` overrides are IQM-only); `g.clear_enemy(id)`, `g.set_enemy_visible(id, visible)`, `g.enemy_health(id)`, `g.enemy_alive(id)`, and `g.apply_enemy_damage(id, amount)`. IDs are non-negative `u32`s, finite origin/yaw/damage values and positive finite health are required, paths are non-empty and extension-validated, and unknown mutation/query targets are script errors. Direct Rhai damage dispatches `on_enemy_damage` with attacker `-1`; weapon damage uses the player slot. The script owns hide/clear/respawn lifecycle after zero health; the engine keeps the visual present by default.
  - Vector/parse helpers: `to_num`, `vadd`, `vsub`, `vscale`, `vdot`, `vlen`, `vdist`.

### Bomb and Defuse Rules (`scripts/gametypes/bomb.rhai`)

`bomb.rhai` implements the legacy Warsow Bomb and Defuse ruleset map-agnostically by discovering entities by classname:

- **Match & round flow**: 5 s match countdown -> rounds (5 s pre-round with movement locked at speed 100 -> 60 s live round -> 1.5 s finished -> 3 s post-round) -> postmatch at score limit 16 (win by 2).
- **Spawns & role swaps**: Defenders spawn at `team_CTF_alphaspawn`, attackers at `team_CTF_betaspawn`. Alpha attacks first; roles swap according to the legacy `swap_roles` rule.
- **Carrier & drop/pickup**: One random alive attacker receives the bomb each round; `drop` command, death, or team switch tosses the bomb with 1 s dropper retake lockout; bomb falling out of world bounds awards the round to defenders. `GameHost` keeps a hashed ECS dynamic model synchronized with the objective's dropped/planted/armed visual state, so there is no renderer-specific bomb position/model special case.
- **Plant, arm, defuse, and detonation**: Grounded carrier at speed `<= 400` inside a `trigger_capture_area` plants on the floor; arming takes 4 s (requires an alive attacker within 100 units with LOS, otherwise progress decays). Armed bombs explode after 30 s (`hurry` flag at 12 s remaining), dealing flat 9001 LOS blast damage at the site and triggering linked `target_explosion` / `func_explosive` blasts (emitting `"explosion"` events for client sound/FX). Defenders defuse in 7 s under the same proximity + LOS rule.
- **Loadout & damage**: Players spawn with `100` health, `100` armor, Gunblade, 2 primaries (`RL`/`LG`/`EB`, default `RL`+`EB`), and 1 secondary (`PG`/`RG`/`MG`/`GL`/`GB`, default `PG`), configurable via `primary` and `secondary` commands. Friendly fire during the first 3 s of a round reflects onto the attacker. For single-player usability, a team only counts as eliminated if it had at least one player at round start.

---

## Completed Unification Architecture

`GameHost` and `Sim` share a **single `bevy_ecs::World`** with one 125 Hz clock, shared `MoverWorld` collision, authoritative slot-player components, ECS pickups/visibility, ECS speakers/mover sound specs, dynamic world models, and Bomb/freeplay scripts. `qf-client` owns exactly one `ActiveSession::Local(LocalGameSession)` and one shared `Arc<AssetManager>`; `GamePlayer(Player)`, sync passes, and pickup/client authority shadows are retired.

### Implemented Tier 1

- **Composable ECS components**: `Placement`, `Hitbox`, `Health`, `MaxHealth`, `Alive`, `Damageable`, `Knockback`, `EntityVisible`, `EntityAssets`, and `EntitySkin` replace duplicated `Enemy*` and snapshot authority types. Mover entities expose composed carry/push/crush state; the old `Combatant`/`EnemyCombatant`/`Weapons`/`Roster`/`Res<Movers>` split is retired.
- **Pure `MapTick` schedule**: `qf-sim/src/entities/schedule.rs` adds pure `Query` + `Local` systems and conditional `.run_if` gates to the chained `Movement -> Weapons -> Touch -> Movers -> Objectives -> Finish` schedule. Pmove/Brush models are lent for each tick through unwind-safe resources.
- **Multi-slot mover interactions**: all overlapping/walking/riding players participate in mover carry, push, and crush processing. Rotating movers carry riders but do not rotate rider view yaw.
- **Unified damage and death**: weapon damage, splash/radius blasts, hurt triggers, mover crush, telefrags, and script damage produce the synchronous `SimEvent::Damage`; zero-health transitions emit `SimEvent::Killed` in the same deterministic event order.
- **Projectile and pickup authority**: surviving `Shot` entities step in place with `ShotAssets`; `PickupItem`/`EntityVisible` live in the ECS and emit `SimEvent::Pickup`.
- **Live assets and sound**: ECS asset declarations and speaker/mover sound specs feed rendering and `qf-sim::sound`; no presentation shadow reparses the BSP or duplicates pickup/mover authority.

### Implemented Tier 2

- **Typed Rhai handles & cached catalog**: `qf-game::host::PlayerHandle`, `EntHandle`, and `SiteHandle` validate script targets. `EntityCatalog` provides cached `by_classname` and `by_targetname` indices and replaces repeated/cloned integer entity arrays. `HostScope` is unwind-safe and `GameHost` directly owns `Core` without `Arc<Mutex<Core>>`.
- **ECS Bomb/objective/timer state**: `qf-sim` owns `BombObjective`, `BombSite`/`BombSiteComp`, and `ScheduledTimer`/`ScheduledTimerComp`; the script mutates these typed components through `qf-game/src/host/api/bomb.rs` instead of opaque script-only objective structures.
- **Canonical binary hashing**: `qf-sim/src/entities/hash.rs` implements an allocation-free binary FNV-1a 64 digest, with ordered components and little-endian primitive encoding. `qf-game/src/host/hash.rs`/`GameHost::state_hash` include the simulation digest and canonical Rhai state using the same FNV-1a convention.
- **Bomb/freeplay parity**: `qf-game/scripts/gametypes/bomb.rhai` and `freeplay.rhai` run through the same `GameHost`, ECS schedule, event pipeline, replay log, and `LocalGameSession` path.