# qfusion client crate - Summary

The desktop binary owns the Winit event loop and keyboard input, WGPU BSP rendering, and CPAL audio output. It loads a BSP from a direct file path or a PK3 entry, initializes the engine's noclip player at a map spawn, and advances simulation at a fixed tick.

## What was tested

Automated workspace checks (`cargo fmt --all -- --check`, `cargo clippy --workspace --all-targets`, `cargo build --workspace`, `cargo test --workspace`):

- `math`: view and perspective transforms.
- `tone`: sample count, bounded amplitude, fades, zero duration.
- Engine integration: map parsing, collision, player spawn and fixed-step movement tests.

The installed `wbomb1` map was parsed through the engine smoke test and BSP inspector.

## Bomb and Defuse (local)
By default the client runs the engine's Bomb and Defuse gametype with the player on a team (`--team alpha|beta`, `--freeplay` disables). The HUD shows score, round state, clock, role, bomb status/progress, health and armor. Keys: G drop bomb, K suicide, T switch team. No weapon firing yet. Logic lives in `bomb.rs` (no GPU types, unit tested).

In Bomb mode, `qf-client` now drives the gametype through `GameHost`/`Sim` rather than copying
pose and damage state between `LocalSim` and `BombSession` every frame. Freeplay still uses
`LocalSim` independently.

## Runtime limitations

- The world is textured, lightmapped and has a skybox, loaded from the game's pk3s (see `docs/WORLD_ASSETS.md`); `--screenshot out.png` renders one offscreen frame. Entity models are not drawn.
- Audio is a generated test beep, not a game mixer.
- Window resizing and borderless fullscreen are supported (`--fullscreen` to start fullscreen, F11 or Alt+Enter to toggle; the surface, HUD and mouse grab follow). Gamepad input and per-monitor DPI handling beyond scale-factor changes are not implemented.
- Tests do not require a display, GPU, or audio device.
