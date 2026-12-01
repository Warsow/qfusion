# Game Audio Architecture

Audio is split across three crates so gameplay simulation stays completely device-free and deterministic while real-time mixing runs without locks or allocations on the audio thread:

```text
qf-sim::sound (pure descriptors)
  SoundEvent / SpeakerSet / MoverSounds / pmove & trigger mappers
        │
        ▼
qf-client::audio (frame routing; content mounting is owned by qf-client::content)
  owns AudioDevice, updates listener, routes movement/trigger/mover/explosion events; content mounting is owned by qf-client::content
        │
        ▼
qf-audio (decoding, cache, spatialization, mixer, cpal output)
  AudioSystem + SoundCache<Vfs> ══ rtrb lock-free SPSC queue ══▶ Mixer (128 voices) ──▶ cpal stream
```

---

## Simulation Sound Layer (`qf-sim/src/sound/`)

`rust/qf-sim/src/sound/` (`mod.rs`, `types.rs`, `events.rs`, `speakers.rs`, `movers.rs`, `weapons.rs`) defines pure data types with no dependency on `qf-audio` or `cpal`:

- **`SoundEvent`**:
  - `Play { sound: SoundName, position: SoundPosition, volume: f32, channel: SoundChannel }`
  - `LoopStart { key: u32, sound: SoundName, position: SoundPosition, volume: f32 }`
  - `LoopStop { key: u32 }`
- **`SoundPosition` & Attenuation**: `Local` (full volume, centered) or `World { origin, attenuation }` using legacy OpenAL rolloff constants from `gs_public.h` (`ATTN_NONE = 0.0`, `ATTN_DISTANT = 0.5`, `ATTN_NORM = 1.0`, `ATTN_IDLE = 2.5`, `ATTN_STATIC = 5.0`, `ATTN_WHISPER = 10.0`).
- **`SoundChannel`**: `Auto`, `Pain`, `Voice`, `Item`, `Body`, `MuzzleFlash` (non-`Auto` channels replace any active voice on the same entity + channel).
- **Event mappers**:
  - `sound_for_pmove_event`: Maps `PmEvent::{Jump, DoubleJump, JumpPad}` -> `PlayerSound::Jump`, `Dash` -> `PlayerSound::Dash`, `WallJump` -> `PlayerSound::WallJump`, `WallJumpFailed` -> `sounds/world/ft_walljump_failed`, and `Fall` -> `PlayerSound::Fall(0..=2)` by damage parameter.
  - `sounds_for_trigger_event`: Emits world jump-pad sound (`sounds/world/jumppad`) and teleporter exit/entry sounds (`tele_out` at pre-frame origin, `tele_in` at post-frame origin).
  - `SpeakerSet`: Parses `target_speaker` entities (`LOOPED_ON`, `LOOPED_OFF`, `GLOBAL`, `RELATIVE`, `ACTIVATOR`, `attenuation`, `volume`, `noise`), emitting initial ambient loops and `targetname`-triggered toggles/one-shots while reporting malformed speakers as warnings.
  - `MoverSounds`: Parses `func_door`, `func_door_rotating`, and `func_plat` entities (`G_AssignMoverSounds` defaults: `sounds/movers/door_start`, `door_stop`, looping `elevator_move`, plus `noise_start`/`noise_stop`/`noise` overrides and `silent`). Tracks per-frame `MoverPose` deltas (`0.1 s` idle threshold) to emit positioned start/move/stop `SoundEvent`s at brush-model centers (`ATTN_STATIC`) without adding audio state to `Sim`.
  - `WeaponSounds` & `sound_for_pickup_event`: Translates `WeaponEvent`s, live `Projectile`s, and local `Inventory` transitions into weapon fire sounds, weapon switch (`weapon_switch`) and empty-ammo clicks (`weapon_noammo`), Lasergun fire/continuous hum/stop (`laser_strong_fire` / `laser_strong_hum` / `laser_strong_stop`), moving projectile flyby loops (`rocket_fly_strong`, `plasmagun_strong_fly`), grenade bounce sounds (`gren_strong_bounce*`), impact/ricochet/explosion sounds (with Riotgun pellet and damage hit-ding coalescing), and item pickup/respawn sounds.

---

## Audio Engine (`qf-audio`)

- **Decoding (`decode.rs`)**: Decodes WAV (8/16/24/32-bit PCM and float, mono/stereo) and Ogg Vorbis (`lewton`) into normalized `f32` sample buffers.
- **Caching (`cache.rs`)**: `SoundCache<S: SoundSource>` resolves paths with legacy extension probing (explicit `.ogg`/`.wav` tried first then swapped; extensionless names try `.ogg` then `.wav`). Both loaded `Arc<Buffer>`s and `SoundError`s (`NotFound`, `Decode`) are cached permanently: missing assets never trigger repeated disk/zip lookups, and keeping `Arc<Buffer>` alive in the cache guarantees the real-time audio thread never drops the last reference or deallocates memory.
- **Spatialization (`spatial.rs`)**: Implements legacy OpenAL `AL_INVERSE_DISTANCE_CLAMPED` attenuation (`ref_distance = 250.0`, `max_distance = 8000.0`, `gain = ref / (ref + rolloff * (clamp(d, ref, max) - ref))`) and equal-power stereo panning from the listener's right vector (`Listener::from_yaw`).
- **Real-time Mixer & Device (`mixer.rs`, `device.rs`)**:
  - Preallocates **128 voices** with priority tiers (`Ambient < Loop < OneShot < Local < Stream`); when full, steals the lowest-priority (then oldest) voice.
  - Supports looping, pitch scaling, linear resampling to the output device's sample rate, per-block gain smoothing ramps, click-free stop fade-outs, and output clamping across `cpal` `f32`/`i16`/`u16` streams (mono, stereo, or multi-channel front pair).
  - Commands cross from `MixerHandle` into the `cpal` callback over a lock-free `rtrb` SPSC ring buffer (overflow increments `dropped_commands()` without blocking).
- **Front-end System (`system.rs`)**: `AudioSystem` sets default master volume (`0.8`), resolves `*` player sounds against the active model (`padpork` default, alternating `_1`/`_2` variants for jump/dash/walljump), manages active loop voice IDs, deduplicates missing/decode diagnostics (`take_reports`), and supports explicit opt-in missing-sound fallbacks (`add_fallback`, used only for `NotFound`, never hiding corrupt files).

---

## Client Integration & Testing

`qf-client::audio::GameSound` (`rust/qf-client/src/audio.rs`) content mounted by `qf-client::content` via `--game-dir` packs and the map `.pk3`; `GameSound` registers the `tele_out -> tele_in` stock-pack fallback, preloads built-in player/world/explosion/mover/speaker sounds, starts `LOOPED_ON` map speakers, updates listener position/yaw every frame, and plays:

- Local player `pmove` sounds and `TriggerEvent` sounds.
- `MoverSounds` transitions from live `MoverPose`s.
- `WeaponSounds` fire, switch, no-ammo, Lasergun hum/stop, moving projectile flyby loops, grenade bounces, weapon impacts/explosions, hit confirmation dings, and freeplay item pickup/respawn sounds.
- Bomb-site detonation blasts (`GameSound::play_explosions` -> `sounds/weapons/rocket_strong_explosion` at `ATTN_NORM`).
- On-demand UI test sound (`B` -> `sounds/menu/ok`), retrying `AudioDevice::start_default()` if no audio device was available at startup.

`rust/qf-audio/tests/offline_render.rs` exercises `AudioSystem` + `Mixer` headlessly without an audio device against real Warsow packs when `QF_BASEWSW` (or a default install) is available.

---

## Render-Only Effect Lights

Bomb explosion events also create a warm dynamic light with a 0.6-second linear fade. The render client selects the four brightest lights for the world lightmap stage and lit model shading; no light state is fed back into the simulation. Use repeatable `--shot-light x,y,z` with `--screenshot` for headless visual checks. Projectile flight lights are outside this explosion-light path.

---

## Planned Audio Additions

- **Weapon & pickup events**: Play weapon fire, reload/switch, projectile flyby, impact, and item pickup/respawn sounds directly from `SimEvent::Weapon` and ECS pickup events.
- **Additional player & surface sounds**: Surface-material footsteps, water entry/exit/underwater, pain, death, and selectable player-model sound sets beyond `padpork`.
- **Entity tracking & configuration**: Attach looping/one-shot world sounds to moving entity IDs (projectiles, players), wire `target_speaker` triggering from ECS `Use` events, add per-category volume controls (`effects`, `players`, `music`), and support streaming background music.
