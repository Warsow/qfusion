# Qfusion Rust Port Documentation

This directory documents the Rust implementation of the Qfusion / Warsow engine: how the current workspace is structured and run, the high-level architectural seams between subsystems, and the planned roadmap toward a complete, deterministic multiplayer engine.

The existing C/C++ codebase under `source/` serves as the behavioral and physics reference. The Rust port owns its own runtime, ECS simulation, content loaders, renderer, audio engine, and scripting layer rather than translating C++ files one-for-one or adopting a monolithic game framework.

## Documentation Index

- **[Architecture, Seams, and Roadmap](./architecture.md)** — Design principles, crate boundaries, the nine high-level architectural seams, and the phased engineering plan.
- **[Base Client Launch-to-Game UX](./launch-to-game-ux.md)** — The reference C/C++/QML launch, menu, connection, loading, join, and ready flow, plus the current Rust-client differences.
- **[Menu and UI Surface Inventory](./menu-ui-inventory.md)** — Complete base-client menu inventory, current Rust coverage, Bomb option semantics, and the staged porting plan.
- **[Bomb and Defuse Match UX](./bomb-match-ux.md)** — Warmup, loadouts, ready-up, round states, carrier/plant/arm/defuse flow, outcomes, postmatch, and current Rust-client differences.
- **[Simulation, ECS, and Gameplay](./simulation-and-gameplay.md)** — The fixed 125 Hz `bevy_ecs` schedule, map triggers and movers, weapons, pickups, sandboxed Rhai scripting, Bomb and Defuse rules, and the remaining ECS unification plan.
- **[Movement and Collision](./movement-and-collision.md)** — The `pmove` physics port, brush/patch/submodel collision, `.qfrec` movement recording, and C++ parity verification (`pmove_trace`, `pmove_replay`, `qf-movecmp`).
- **[Content Pipeline and Map IR](./content-and-map-ir.md)** — Virtual filesystem (`Vfs`), `FBSP`/`IBSP` parsing, Quake shaders, images/KTX1, lightmaps, lightgrids, MD3 models, content auditing, and the planned format-agnostic `MapIr`.
- **[Client, Rendering, and UI](./client-rendering-and-ui.md)** — `winit` event loop and input routing, `wgpu` world/model/HUD passes, menus, loadout/team screens, HUD layout editor, and TOML configuration.
- **[Audio](./audio.md)** — Device-free engine `SoundEvent`s, WAV/Ogg decoding, caching, OpenAL-equivalent spatialization, the lock-free 128-voice real-time mixer, and `cpal` output.
- **[Networking](./networking.md)** — Planned authoritative dedicated-server architecture, 125 Hz UDP snapshot/prediction/rewind design, and the standalone `networking-poc` protocol spike.
- **[Performance Profiling and Tracing](./profiling.md)** — Opt-in `profiling` + `tracing-chrome` capture, `wgpu` GPU timestamps, `RUST_LOG` filtering, and real-time audio/determinism constraints.

---

## Workspace Layout

The root `Cargo.toml` defines a seven-crate Rust 2024 workspace under `rust/`:

| Crate | Path | Role |
|---|---|---|
| `qf-math` | `rust/qf-math` | Engine-owned math types (`Vec2`, `Vec3`, `Vec4`, `Mat3`, `Mat4`, `Affine2D`, `Angles`, `ViewAngles`, `Basis`, `Bounds`, `Pose`) with optional `bytemuck` support for GPU buffers. |
| `qf-content` | `rust/qf-content` | Virtual filesystem, BSP parsing, shaders, images, MD3/IQM models, HUD scripts, and headless `bsp-inspect` / `entity-survey` tools. |
| `qf-sim` | `rust/qf-sim` | Deterministic 125 Hz movement, collision, ECS entities, combat, gameplay events, and headless `world-audit` / `qf-movecmp` tools. |
| `qf-game` | `rust/qf-game` | Rules host and sandboxed Rhai gametype orchestration built over `qf-sim`. |
| `qf-render` | `rust/qf-render` | Window-system-agnostic `wgpu` GPU context, map/scene/world/model/fx rendering, canvas/overlay passes, and headless rendering. |
| `qf-audio` | `rust/qf-audio` | WAV and Ogg Vorbis decoding, asset caching, attenuation/panning, a lock-free mixer, and `cpal` device output. |
| `qf-client` | `rust/qf-client` | Thin `winit` shell for CLI/config, content adapters, input/commands, sessions, HUD/UI, audio glue, app orchestration, and screenshots. |

Outside the main Cargo workspace:

- `networking-poc/` (`qfusion-networking-poc`, binary `net-poc`) is an isolated single-client UDP protocol proof of concept exercising datagram framing, sequence handling, and decoupled tick/snapshot rates.
- `source/common/tools/` contains two minimal C++ reference executables (`pmove_trace` and `pmove_replay`) built via CMake to verify movement and collision parity against `source/common/facilities/gs_pmove.cpp`.

## Rust API Reference

The crate, module, and public API documentation is maintained alongside the
Rust source. Generate the workspace reference and run its executable examples
from the repository root:

```sh
cargo doc --workspace --all-features --no-deps
cargo test --workspace --all-features --doc
```

Open a generated crate index, such as `target/doc/qf_game/index.html`, in a
browser, or add `--open` to the `cargo doc` command. The standalone networking
proof of concept is a separate workspace; generate and test its reference from
its own directory:

```sh
cd networking-poc
cargo doc --no-deps
cargo test --doc
```

---

## Content Discovery

The repository does not vendor Warsow game archives. Runtime tools and optional real-asset tests read an existing Warsow 2.1 installation read-only:

1. **Map input**: `qf-client` accepts either a `.pk3` archive or a raw `.bsp` path and natively loads mounted Warsow `huds/*.hud` scripts; `adem` is the default preset. For `.pk3` inputs, the client automatically selects the sole `maps/*.bsp` entry. Use `--entry <bsp-path>` to override detection or disambiguate an archive containing multiple maps.
2. **Game archives (`basewsw`)**: Pass one or more `--game-dir <path>` flags to mount every `*.pk3` in each directory in alphabetical order (later archives override earlier ones), followed by the map `.pk3` itself.
3. **Default search roots**: When `--game-dir` is omitted, the client mounts `C:\Program Files (x86)\Warsow 2.1\basewsw` and `%APPDATA%\Warsow 2.1\basewsw` if present. Maps downloaded through the Warsow client are stored separately under `%APPDATA%\Warsow 2.1\downloads\basewsw` and must be mounted explicitly with `--game-dir`.
4. **Test environment variables**:
   - `WARSOW_BASEWSW` overrides the default `basewsw` path used by `qf-content` / `qf-sim` real-map smoke tests, `entity-survey`, and `qf-movecmp`.
   - `QF_BASEWSW` overrides the `basewsw` path for `qf-audio` headless content tests (`offline_render`).
   - Tests that require external game packs skip cleanly when the directory is absent.

---

## Running the Desktop Client (`qf-client`)

From the repository root, launch Bomb and Defuse (the default mode) on `wbomb1`:

```sh
cargo run -p qf-client --release -- "C:\Program Files (x86)\Warsow 2.1\basewsw\map_wbomb1.pk3"
```

Run in freeplay mode (spawns with all 10 weapons at full ammo on `LocalGameSession` without match rules):

```sh
cargo run -p qf-client --release -- "C:\Program Files (x86)\Warsow 2.1\basewsw\map_wbomb1.pk3" --freeplay
```

Render a single offscreen frame to a PNG without opening a window or initializing audio:

```sh
cargo run -p qf-client --release -- "C:\Program Files (x86)\Warsow 2.1\basewsw\map_wbomb1.pk3" \
  --freeplay --screenshot shot.png --shot-size 1920x1080
```

### Launching Downloaded Bomb Maps on Windows

The following PowerShell commands launch `cocaine_b2`, `wbomb4`, `emsummer`, and
`factory_beta` in Bomb and Defuse mode. The stock base archives provide the
shared textures, shaders, models, and sounds; the downloads directory provides
community maps and their dependencies.

```powershell
$base = "C:\Program Files (x86)\Warsow 2.1\basewsw"
$downloads = "$env:APPDATA\Warsow 2.1\downloads\basewsw"

cargo run -p qf-client --release -- `
  "$downloads\cocaine_b2.pk3" `
  --game-dir $base --game-dir $downloads

cargo run -p qf-client --release -- `
  "$base\map_wbomb4.pk3" `
  --game-dir $base --game-dir $downloads

cargo run -p qf-client --release -- `
  "$downloads\map_emsummer_009.pk3" `
  --game-dir $base --game-dir $downloads

cargo run -p qf-client --release -- `
  "$downloads\map_factory_beta_003.pk3" `
  --game-dir $base --game-dir $downloads
```

For a non-interactive smoke test, append
`--screenshot map-name.png --shot-size 1280x720` to any command. Append
`--freeplay` instead when the map should be explored without Bomb and Defuse
match rules.

### CLI Options

| Option | Description |
|---|---|
| `<map.bsp \| pack.pk3>` | Map file or `.pk3` archive to load. |
| `--entry <path>` | Override automatic BSP selection inside a `.pk3` archive. Required when the archive has multiple `maps/*.bsp` entries. |
| `--game-dir <dir>` | Repeatable `basewsw` directory to mount for textures, shaders, models, and sounds. |
| `--freeplay` | Disable Bomb and Defuse rules; run local freeplay with full weapon inventory. |
| `--hud <name>` | Override `hud.toml` and load a Warsow `.hud` preset (for example `adem`, `default`, `classic`, `spec`, or `default_touch`). With `--screenshot`, renders the scripted HUD into the PNG. |
| `--team <alpha\|beta>` | Initial team in Bomb and Defuse mode (default: `alpha`). |
| `--enemy` | Add one opposing player slot with no AI to Bomb and Defuse mode. |
| `--fullscreen` | Start in borderless fullscreen on the active monitor. |
| `--fov <degrees>` | Horizontal field of view in `(1, 179)` degrees (default: `100`). |
| `--sensitivity <n>` | Mouse look sensitivity multiplier (default: `3.0`, `0.022` degrees per raw count). |
| `--record <file.qfrec>` | Start recording walking movement ticks immediately on launch. |
| `--trace <file.json>` | Write a Chrome/Perfetto trace when built with `--features profile`. |
| `--trace-frames <N>` | Exit after N redraw frames to produce a bounded trace. Requires `--trace` or `QF_TRACE`. |
| `--screenshot <out.png>` | Render one offscreen frame and exit. Supports `--shot-eye x,y,z`, `--shot-angles p,y,r`, `--shot-size WxH` (default `1280x720`), and repeatable `--shot-light x,y,z`. |

### Controls

| Input | Action |
|---|---|
| `W` / `S`, `A` / `D` | Move forward/backward, strafe right/left |
| `Space` / `C` | Jump / Crouch (walking mode) |
| `R` / `F` | Fly up / down (spectator noclip mode) |
| `Right Mouse` | Special movement (ground dash, air walljump) |
| `Left Shift` or `Right Shift` | Zoom (interpolated 100° to 30° FOV with reduced mouse sensitivity) |
| Mouse / `Arrow` keys | Look around |
| `Left Mouse` | Fire current weapon (or re-grab cursor when ungrabbed) |
| `1`–`9`, `0` / Mouse Wheel | Select weapon directly (`1` Gunblade … `0` Instagun) / cycle owned weapons |
| `+` (`=`) / `-` (`_`) | Increase / decrease mouse sensitivity (`0.5` steps) |
| `M` *(configurable)* | Open Team Join menu (`Alpha`, `Beta`, `Spectate` noclip) in Bomb mode |
| `L` *(configurable)* | Open Bomb Loadout menu (2 primaries of `RL`/`LG`/`EB`, 1 secondary of `PG`/`RG`/`MG`/`GL`/`GB`) |
| `G` / `K` *(configurable)* | Drop bomb / Suicide in Bomb mode |
| `H` *(configurable)* | Open **HUD SETTINGS** (preset, speed mode, FPS, minimap, keystate, strafe, timers, and crosshair style/color) |
| `B` *(configurable)* | Play UI test sound (`sounds/menu/ok`) / retry audio device init |
| `F9` | Start / stop `.qfrec` movement recording (freeplay walking ticks) |
| `F11` or `Alt+Enter` | Toggle borderless fullscreen |
| `Esc` / `Shift+Esc` | Open/close Pause menu (releases mouse) / Quit client immediately |

### Configuration Files

Client-only UI preferences are stored under `%APPDATA%\qfusion` (Windows) or `$XDG_CONFIG_HOME/qfusion` / `~/.config/qfusion` (Linux/macOS):

- `hud.toml` — Warsow HUD presets (`hud = "adem"`, `spec_hud = "spec"`), runtime toggles (`show_fps`, `show_speed` 0–3, `show_pickup`, `show_item_timers`, `show_strafe`, `show_pressed_keys`, `show_minimap` 0–2, `show_teammates` 0–2), plus legacy per-element placement/color and `[crosshair]` shape (`style`, `size`, `thickness`, `gap`).
- `keybinds.toml` — `[keys]` overrides for `sound_test`, `drop_bomb`, `suicide`, `loadout_menu`, `team_menu`, and `hud_editor`.

### Diagnostic Environment Variables

- `QF_SHADER_WARNINGS=1` — Print shader script parser warnings on startup.
- `QF_DEBUG_SHADERS=1` — Print compiled world draw batches and stage counts.
- `RUST_LOG=<filter>` — Configure structured diagnostic verbosity; for example `info,qf_client::gpu=debug`.
- `QF_TRACE=<file.json>` — Enable trace output with a `qf-client` built using `--features profile`.

---

## Engine CLI Utilities

The headless utilities live in `rust/qf-content/src/bin/` and `rust/qf-sim/src/bin/` and run without GPU or window dependencies:

```sh
# Inspect BSP header, lump counts, collision stats, world bounds, diagnostics, and optional OBJ export
cargo run -p qf-content --release --bin bsp-inspect -- "<basewsw>/map_wbomb1.pk3" --entry maps/wbomb1.bsp --obj wbomb1.obj

# Audit shader scripts, textures, sounds, and unhandled entity/item classnames across all map_*.pk3 packs
cargo run -p qf-sim --release --bin world-audit -- "<basewsw>" --verbose

# Survey inline brush entity classnames (*1..*N) across all official maps
cargo run -p qf-content --release --bin entity-survey -- --dump "<basewsw>"

# Generate a scripted movement recording or compare a .qfrec run against Rust and/or C++ pmove_replay
cargo run -p qf-sim --release --bin qf-movecmp -- sample --map "<basewsw>/map_wbomb1.pk3" --out sample.qfrec
cargo run -p qf-sim --release --bin qf-movecmp -- compare --recording sample.qfrec --rust-only
```

---

## Building, Linting, and Testing

Run standard checks from the repository root:

```sh
cargo fmt --all -- --check
cargo clippy --workspace --all-targets
cargo build --workspace
cargo test --workspace
```

Linux builds of `qf-audio` and `qf-client` require system headers for ALSA (`libasound2-dev`) and X11/Wayland. Automated unit and integration tests do not require a display, GPU, or audio output device.

Cross-platform simulation determinism is enforced in CI (`.github/workflows/rust-determinism.yml`) across Ubuntu, Windows, and macOS against pinned FNV-1a state-hash checkpoints and legacy movement trace fixtures:

```sh
cargo test -p qf-sim --test pmove_traces --test bomb_synthetic --test game_host --test game_sandbox
```
