# Simulation, ECS, and Gameplay

All gameplay simulation lives in `rust/qf-engine` (`simulation` and `game` modules) and runs without GPU, windowing, or audio-device dependencies.

---

## Fixed 125 Hz ECS Simulation (`Sim` & `MapEntities`)

### Public Boundary vs. Private World

`MapEntities` (`rust/qf-engine/src/simulation/entities/mod.rs`) owns a private `bevy_ecs::World`. `Sim` (`rust/qf-engine/src/simulation/sim.rs`) wraps `MapEntities` as the single simulation entry point used by `qf-client` (`LocalSim`), `GameHost` (`BombSession` and headless tests), and replay harnesses:

- Players are addressed externally by dense **`u8` slot IDs** (`Slot(u8)` component).
- Map entities are addressed externally by **BSP entity-lump index** (`usize`, stored in `LumpIndex` and indexed in `Registry::by_lump`), matching legacy edict numbering.
- Projectiles carry deterministic monotonic `u32` IDs (`ShotIds` resource).
- `bevy_ecs::Entity` IDs never cross the public API and are never included in state hashes.

### The `MapTick` Schedule

Each `Sim::tick(&dyn PmoveWorld, &dyn BrushModels)` advances `Level.tick` by `1` (`TICK_DURATION = 8 ms`, `125 Hz`). `schedule.rs` configures a `bevy_ecs::schedule::Schedule` (`MapTick`) on `SingleThreadedExecutor` with five chained phases:

```text
Phase::Movement  ->  Phase::Weapons  ->  Phase::Touch  ->  Phase::Movers  ->  Phase::Finish
```

1. **`Phase::Movement` (`players::movement`)**: Iterates players in ascending `Slot` order. If `Noclip(true)` is set on the slot, steps `NoclipPlayer`; otherwise constructs a `MoverWorld` over static collision + current `MoverPose`s and runs `WalkPlayer::step_with_outcome` with `TouchHook` (`PmoveTouch`). Records touched mover brush models (`movers::touched_by_player`) and stores `LastTick`.
2. **`Phase::Weapons` (`weapons::step`)**: Collects slot-ordered `Combatant` snapshots (`Walker` pose/angles, `Alive`, `Inventory`, `WeaponCmd`), steps `game::firing::Weapons` against `MoverWorld` using `SimRng` + `Level.tick`, writes updated `Inventory`, consumed one-shot select/cycle inputs, and knockback velocity impulses back to player entities, synchronizes `Shot` projectile entities, and appends `WeaponEvent`s to `Outbox`.
3. **`Phase::Touch` (`thinks` -> `touch_pass`)**: Executes due entity thinks (`trigger_always`, `target_delay`, scheduled actions) and volume touches when invoked outside `pmove` (for example `MapEntities::think`). During player walking ticks, thinks and trigger touches execute inside `TouchHook` at the legacy `PMoveTouchTriggers` point of `pmove`.
4. **`Phase::Movers` (`movers_step`)**: Runs mover team thinks and linear/angular pushers (`movers::step`), carrying riders standing on movers, pushing overlapping players, and reversing or crushing on blocked moves (`TriggerEvent::Crush`).
5. **`Phase::Finish` (`finish`)**: Clears transient per-run flags (`Run`) at the end of the schedule.

Because `PmoveWorld` and `BrushModels` are borrowed from the caller for a single tick rather than `'static`, `Lend` (`schedule.rs`) stores erased `NonNull` trait pointers in the `Borrowed` resource and clears them in `Drop` (including on unwind).

### Determinism & State Hashing

Cross-platform bit-exactness across Windows, Linux, and macOS is enforced by design:

- **Order independence**: `bevy_ecs` query iteration order is never trusted. Players sort by `Slot`; map entities iterate via `Registry::by_lump` or sort by `LumpIndex`; projectiles sort by `Projectile::id`; script-visible maps use `BTreeMap`/`BTreeSet` (or sorted Rhai `Map` keys).
- **Substream RNG**: `Rng` (`game/rng.rs`) is an `xorshift64*` generator with `Rng::substream(seed, tick, purpose)` (`SimRng` resource), isolating weapon spread (`RNG_PURPOSE_FIRE`) and script randomness (`ScriptRng`) so adding or reordering systems cannot shift unrelated random draws.
- **Canonical state hashing & logs**:
  - `MapEntities::state_hash` (`entities/hash.rs`) computes a 64-bit FNV-1a digest over `Level` (`time_ms`, `tick`, `gravity.to_bits()`), `ScriptRng`, every lump slot's components, canonical `Mover` states, `Occupants`, `Outbox`, slot-ordered player components (`Cmd`, `Walker`, `Inventory`, `WeaponCmd`, `Alive`), and `Shot` projectiles.
  - `Sim::start_log` / `SimLog::replay` records every input op and per-tick `state_hash`, failing on the exact tick index if a replay diverges.
  - `GameHost::state_hash` and `game::replay::GameLog` (`qfusion-game-recording 1`) extend this across match joins, team changes, commands, damage, Rhai `ScriptState`, and periodic hash checkpoints.

---

## Map Entities, Triggers, and Movers

### Spawn Filtering

`MapEntities::spawn_for_gametype` (`entities/spawn.rs`) mirrors legacy `G_CanSpawnEntity` filtering (`notfree`, `notduel`, `notteam`, `gametype`, `not_gametype`). `MapEntities::spawn` uses free-for-all rules (used by `qf-client --freeplay`), while `GameHost` spawns with `Gametype::bomb()` (team-based). `info_null` and `info_camp` are discarded at spawn.

### Supported Triggers, Targets, and Movers

| Category | Supported Classnames | Behavior Summary |
|---|---|---|
| Touch & logic triggers | `trigger_push`, `trigger_teleport`, `trigger_hurt`, `trigger_multiple`, `trigger_once`, `trigger_counter`, `trigger_always`, `trigger_relay` | Jump pads (aimed at `target` or `angles`/`speed`, `PUSH_ONCE`, `wait`), teleporters (`SPECTATOR` flag, preserves horizontal speed, sets angles + `PMF_TIME_TELEPORT`, runs `KillBox` telefrag check), hurt volumes (`START_OFF`, `TOGGLE`, `SLOW`, `KILL`, `FALL`), counters, relays. |
| Target actions | `target_relay`, `target_delay`, `target_kill`, `target_print`, `target_teleporter`, `func_killbox` | Trigger chains (`target` / `targetname` / `killtarget` / `message`), timed `Think` delays, forced kill/teleport, telefrag volume. |
| Inert markers | `worldspawn`, `target_position`, `info_notnull`, `target_push`, `misc_teleporter_dest`, `info_teleport_destination`, `trigger_gravity` | Spatial aim/destination markers (spawned without warnings; `trigger_gravity` is inert because `pmove` does not read per-edict gravity). |
| Brush movers | `func_door`, `func_door_rotating`, `func_plat`, `func_button`, `func_rotating` | Port of `g_func.cpp` + `SV_Physics_Pusher`: door speed/wait/lip/dmg/health (`damage_mover`)/team chains/`START_OPEN`/`CRUSHER`/`TOGGLE`/80-unit auto trigger field; plat height/lip/trigger field; touch-pressed buttons firing `target`; continuous/toggled rotating brushes with accel/decel. |

### Intentional Deviations & Current Limits

- **Deterministic target/delay behavior**: `G_PickTarget` selects the first matching `targetname` in lump order rather than choosing randomly, `target_delay` ignores `random` jitter, and `trigger_relay` omits the `RANDOM` flag.
- **Single-lead mover push**: `movers_step` currently carries, pushes, and crushes only the lowest active player slot, and rotating movers do not rotate the rider's view yaw.
- **Unhandled map entities**: Across the 38 official Warsow 2.1 maps, all maps spawn cleanly with zero warnings; entities not simulated in `MapEntities` are reported in `unsupported_classnames()` (such as HUD-only `target_location`, `misc_portal_*`, `misc_particles`, `target_give`, and race timer targets). Movers absent from all official maps (`func_train`, `func_bobbing`, `func_pendulum`, `func_conveyor`, `func_door_secret`, etc.) are intentionally unimplemented.

---

## Weapons, Combat, and Pickups

### Weapons (`game::weapons`, `game::inventory`, `game::firing`)

`WEAPON_DEFS` transcribes all **10 Warsow weapons** from `source/common/facilities/gs_weapondefs.cpp` using their legacy strong-fire parameters (single ammo pool per weapon; legacy weak fire/ammo is omitted):

`Gunblade` (infinite ammo, projectile blast), `Machinegun` (hitscan), `Riotgun` (multi-pellet spread hitscan), `GrenadeLauncher` (gravity + bouncing projectile), `RocketLauncher` (linear splash projectile), `Plasmagun` (rapid splash projectile), `Lasergun` (850-unit continuous beam), `Electrobolt` (high-damage rail hitscan), `Shockwave`, and `Instagun`.

- **`Inventory`**: Tracks owned weapons, ammo counts capped at `ammo_max`, `WeaponState` (`Ready`, `SwitchingDown`, `SwitchingUp`, `Reloading` with `UP_MS = 50` / `DOWN_MS = 50` and `refire_ms`), pending weapon switch requests, and scroll-wheel cycling.
- **`Weapons::step`**: Pure function of `(&mut [Combatant], &dyn PmoveWorld, seed, tick, dt_ms)`. Resolves hitscan rays against both world/mover geometry and live player AABBs (`±16 × ±16 × -24..40`), steps projectiles (`PROJECTILE_PRESTEP = 16`, grenade gravity `800` and bounce restitution `0.5`, 10 s max age), computes linear splash falloff and knockback (`1000 * knockback / 200`, capped at `200`), and emits `WeaponEvent::{Fired, Tracer, Projectile, Impact, Damage}`.

### Combat & Armor Math (`game::combat`)

`apply_damage_amount` implements the legacy Warsow armor rule (`ARMOR_FRACTION = 0.66`): armor absorbs 66% of incoming damage (up to available armor) and degrades by the exact absorbed amount; remaining damage subtracts from health.

### Item Pickups (`game::items`, `game::pickups`)

`ITEM_DEFS` defines 30 world placeable items across weapons (5 s respawn), ammo boxes (20 s), Green/Yellow/Red armor and shards (25 s, tier ceilings 100/125/150/200), small/medium/large/mega/ultra health (15/20/40 s, overheal up to 200 where `ignore_max` is set), and powerups (`Quad`, `Warshell`, `Regen`, 90 s).

Currently `Pickups` is a pure standalone state machine (`from_entities`, `update`, `touch`) exercised by engine unit tests, `world-audit`, and `qf-client::pickup_view` (for hiding taken MD3 models in freeplay). Bomb and Defuse intentionally disables map item pickups (`spawnableItemsMask = 0`).

---

## Rhai Gametype Host (`GameHost`) and Bomb & Defuse

### Sandboxed Host (`game::host`)

`GameHost` compiles and runs a gametype script (`BOMB_SCRIPT` = `scripts/gametypes/bomb.rhai`) on top of `Sim`:

- **Hooks**: `init(g)` and `tick(g)` (required); `start_match(g)`, `on_player_joined(g, id)`, `on_team_change(g, id, team)`, `on_command(g, id, name, args)`, `on_damage(g, victim, attacker, amount)`, `hud(g, id)`, and `on_reload(g, old_version)` (optional).
- **Tick execution (`GameHost::tick`)**:
  1. Steps `Sim::tick` (`sync_gametype_to_physics` -> `MapTick` schedule -> `sync_physics_to_gametype`).
  2. Drains `SimEvent`s, converting weapon `Damage`, `TriggerEvent::Hurt`, `Crush`, `Kill`, and `Telefrag` into `DamageRequest`s and forwarding `TriggerEvent::Used` as `"use"` `GameEvent`s.
  3. Dispatches each `DamageRequest` synchronously to the script's `on_damage` hook.
  4. Runs the script's `tick(g)` hook.
  5. Calls `publish_hud()`, caching each player's `BTreeMap<String, Value>` in `Roster` (`HudState`) so rendering never invokes Rhai at frame rate.
- **Sandbox & Fault Policy**: `sandboxed_engine()` uses `Engine::new_raw()` with core/arithmetic/logic/string/math/array/map/iterator/fn packages only, disables `eval`, caps operations at `2_000_000` per hook, expression depths at `128/64`, call levels at `32`, strings at 64 KiB, arrays at 16K elements, and maps at 4K entries. Hook overruns or runtime errors increment `faults()`, emit a `script_fault` `GameEvent`, and disable the host if `set_fault_limit` is reached. `reload_script` recompiles and swaps the AST between ticks while preserving `this` (`ScriptState`).
- **Script API (`g.*`)**:
  - Clock & RNG: `g.now()` (`tick * 8` ms), `g.rand(count)`.
  - Map & spatial: `g.entities()`, `g.explosives(target)` (`target_explosion` / `func_explosive` blast descriptors), `g.trace(start, end, mins, maxs)`, `g.los(from, to)`, `g.in_world(point)`, `g.radius_damage(origin, radius, damage, falloff)` (all tracing through `MoverWorld`), `g.use_entity(index)`, `g.fire_targets(index)`.
  - Players & inventory: `g.player_count()`, `g.team(id)`, `g.set_team(id, t)`, `g.alive(id)`, `g.health(id)`, `g.set_health(id, v)`, `g.armor(id)`, `g.set_armor(id, v)`, `g.origin(id)`, `g.velocity(id)`, `g.forward(id)`, `g.spawn_at(id, origin, yaw)`, `g.ghost(id)`, `g.apply_damage(id, amount)`, `g.stat(id, k)`, `g.set_stat(id, k, v)`, `g.clear_weapons(id)`, `g.give_weapon(id, name, ammo)`, `g.select_weapon(id, name)`, `g.weapon(id)`, `g.ammo(id, name)`, `g.set_movement_locked(locked)`, `g.emit(kind, map)`.
  - Vector/parse helpers: `to_num`, `vadd`, `vsub`, `vscale`, `vdot`, `vlen`, `vdist`.

### Bomb and Defuse Rules (`scripts/gametypes/bomb.rhai`)

`bomb.rhai` implements the legacy Warsow Bomb and Defuse ruleset map-agnostically by discovering entities by classname:

- **Match & round flow**: 5 s match countdown -> rounds (5 s pre-round with movement locked at speed 100 -> 60 s live round -> 1.5 s finished -> 3 s post-round) -> postmatch at score limit 16 (win by 2).
- **Spawns & role swaps**: Defenders spawn at `team_CTF_alphaspawn`, attackers at `team_CTF_betaspawn`. Alpha attacks first; roles swap according to the legacy `swap_roles` rule.
- **Carrier & drop/pickup**: One random alive attacker receives the bomb each round; `drop` command, death, or team switch tosses the bomb with 1 s dropper retake lockout; bomb falling out of world bounds awards the round to defenders.
- **Plant, arm, defuse, and detonation**: Grounded carrier at speed `<= 400` inside a `trigger_capture_area` plants on the floor; arming takes 4 s (requires an alive attacker within 100 units with LOS, otherwise progress decays). Armed bombs explode after 30 s (`hurry` flag at 12 s remaining), dealing flat 9001 LOS blast damage at the site and triggering linked `target_explosion` / `func_explosive` blasts (emitting `"explosion"` events for client sound/FX). Defenders defuse in 7 s under the same proximity + LOS rule.
- **Loadout & damage**: Players spawn with `100` health, `100` armor, Gunblade, 2 primaries (`RL`/`LG`/`EB`, default `RL`+`EB`), and 1 secondary (`PG`/`RG`/`MG`/`GL`/`GB`, default `PG`), configurable via `primary` and `secondary` commands. Friendly fire during the first 3 s of a round reflects onto the attacker. For single-player usability, a team only counts as eliminated if it had at least one player at round start.

---

## Planned Unification Architecture

The engine has already merged `GameHost` and `Sim` onto a **single `bevy_ecs::World`** with one 125 Hz clock, shared `MoverWorld` collision, published per-tick `HudState`, and `Sim`-driven client execution. However, each player entity currently carries both physics components (`Walker`, `Inventory`, `Alive`) and `GamePlayer(Player)` accessed via `Roster`, bridged around every tick by `sync_gametype_to_physics` and `sync_physics_to_gametype`.

The remaining unification steps complete the single-authority ECS model:

1. **Split `GamePlayer(Player)` into authoritative ECS components**:
   - Promote `TeamC`, `Health`, `Armor`, `Stats`, and `MovementLock` to first-class ECS components/resources on the player entity, retiring `sync_gametype_to_physics` / `sync_physics_to_gametype` and `Roster` duplication (`Player` remains only as a read-only convenience view for tests).
   - Replace the `Debug`-formatted player and `ScriptState` slices in `GameHost::state_hash` with explicit field-by-field canonical hashing (regenerating golden hashes once while proving identical Bomb event fingerprints).
2. **Unified synchronous damage pipeline**:
   - Route weapon damage, `g.radius_damage` blasts, `trigger_hurt`, mover `Crush`, and `Telefrag` through a single `SimEvent::Damage { victim, attacker: Option<Slot>, cause, amount }` event.
   - Dispatch `on_damage` synchronously in slot order at raise time so round-ending kills inside `explode()` preserve exact event ordering while publishing typed damage/death events for HUD, audio, and replay.
3. **ECS `Pickups` system**:
   - Move `game::pickups::Pickups` into `Sim` as item entities and a `Touch`-phase pickup system operating directly on player `Health`, `Armor`, and `Inventory` components, replacing `qf-client::pickup_view`'s client-only shadow.
4. **Typed Rhai handles & Bomb components**:
   - Replace `g.entities()` per-call `Array` cloning and `Arc<Mutex<Core>>` locking with scoped exclusive-system world access, cached per-classname entity indices, and typed `Player` / `Ent` handle wrappers validated against an allow-list of writable fields.
   - Promote network-relevant Bomb state (`Bomb` carrier/site/timers, `BombSite` progress, and scheduled `Timer`s) from opaque `ScriptState` maps into typed ECS components so server snapshots and delta compression can replicate objective state without serializing Rhai `Dynamic` maps.
