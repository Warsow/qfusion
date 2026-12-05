# Qfusion Rust Runtime

These notes describe the current Rust workspace, not a feature roadmap. The legacy C/C++ engine remains a behavioral reference; the Rust client/server now use the same network session path for local and remote play.

## Documentation index

- [Architecture](./architecture.md) — crate boundaries, authority and implemented seams.
- [Launch-to-game UX](./launch-to-game-ux.md) — current client connection journey and the separate C/C++ reference.
- [Menu and UI inventory](./menu-ui-inventory.md) — implemented in-game surfaces versus the base-client menu inventory.
- [Bomb and Defuse UX](./bomb-match-ux.md) — server-owned round state and client presentation.
- [Simulation and gameplay](./simulation-and-gameplay.md) — `qf-sim`, server gametype/bot hosts and their boundaries.
- [Client rendering and UI](./client-rendering-and-ui.md) — network activation, scene visibility and screenshots.
- [Networking](./networking.md) — `qf-protocol` QFNP v2, server setup and verified content.
- [Content and Map IR](./content-and-map-ir.md), [Movement and Collision](./movement-and-collision.md), and [Audio](./audio.md) — domain references.
- [Profiling](./profiling.md) — current client/server traces and opt-in measurements.

## Current implementation

**Implemented:**

- `qf-protocol` defines the bounded, sans-I/O QFNP v2 wire contract; `qf-server` owns the UDP runtime and authoritative 125 Hz `qf-sim` / gametype execution.
- `qf-client` is network-only. A local map launch starts a managed `qf-server` child and connects over loopback; `--connect` reaches a separately running server. The client does not embed game rules or a local simulation host.
- Server-side Rhai gametype and bot hosts are separate seams. The client has no dependency on `qf-server` or Rhai.
- Server content manifests and SHA-256/size checks gate mounted PK3s and map bytes. Missing required packs can be transferred by HTTP and verified before the client enters the game. Pure mode restricts VFS lookup to the server's allowed pack set.
- The client initializes the map scene, HUD and audio only after verified content and the first authoritative snapshot. Snapshot visibility, player-pose redaction, schema options, prediction/interpolation and network-backed screenshots are implemented.

**Conditional or not implemented:** server discovery, matchmaking and accounts; a full disconnected main-menu wizard; custom script spawn-filter replication; complete custom-gametype ambient speaker/loop authority; and a live mid-session map-change transition. See the relevant documents for the exact limits. Do not treat a renderer generation helper as proof of a server transition.

## Workspace crates

| Package | Responsibility |
|---|---|
| `qf-math` | Engine-owned vectors, matrices, angles and bounds. |
| `qf-content` | PK3/directory VFS, BSP and asset parsing, and content utilities. |
| `qf-sim` | Deterministic 125 Hz movement, collision, ECS mechanics and simulation events. |
| `qf-protocol` | QFNP v2 messages/codecs, snapshot deltas and Sans-I/O session driver. |
| `qf-server` | Dedicated UDP server, HTTP content endpoint, gametype host and bot host; binaries `qf-server` and `qf-swarm`. |
| `qf-render` | `wgpu` world/model/effect rendering, canvas, overlays and headless rendering. |
| `qf-audio` | Asset-backed audio decoding, mixing and device output. |
| `qf-client` | Window/input shell, `NetworkSession`, HUD/UI, client audio glue, local-server process owner and screenshots. |

`qf-client` invokes the `qf-server` executable for a local launch; it does not link the server crate. Shared protocol and simulation APIs remain library boundaries.

## Build and run (PowerShell)

Run from the worktree root. Give each worktree/job an isolated Cargo target directory and do not run Cargo commands concurrently against the same target directory.

```powershell
Set-Location 'C:\path\to\qfusion-worktree'
$env:CARGO_TARGET_DIR = 'C:\path\to\isolated-target'
cargo build --locked -p qf-client -p qf-server --bins
```

A local client launch (the client starts a child server and uses the same QFNP session flow as a remote launch):

```powershell
$base = 'C:\Program Files (x86)\Warsow 2.1\basewsw'
& "$env:CARGO_TARGET_DIR\debug\qf-client.exe" "$base\map_wbomb1.pk3" --game-dir $base --bots 1
```

If the server executable is not alongside the client, pass `--server-bin "$env:CARGO_TARGET_DIR\debug\qf-server.exe"`.

Start a dedicated server in one terminal and connect from another:

```powershell
$base = 'C:\Program Files (x86)\Warsow 2.1\basewsw'
& "$env:CARGO_TARGET_DIR\debug\qf-server.exe" "$base\map_wbomb1.pk3" --game-dir $base --bind 0.0.0.0:27960 --pure
& "$env:CARGO_TARGET_DIR\debug\qf-client.exe" --connect 127.0.0.1:27960 --name Ada --game-dir $base
```

For an external gametype or bot script, configure the server process, then connect a normal client:

```powershell
& "$env:CARGO_TARGET_DIR\debug\qf-server.exe" '<map.pk3>' --game-dir '<basewsw>' --gametype-script '.\modes\arena.rhai' --bots 1 --bot-script '.\bots\practice.rhai'
& "$env:CARGO_TARGET_DIR\debug\qf-client.exe" --connect 127.0.0.1:27960 --name Ada --game-dir '<basewsw>'
```

`qf-server --gametype-script` selects the custom script (its file stem is the advertised name). For a local child, `qf-client --gametype` is for the built-in `bomb`/`freeplay` values; the client does not accept a script path or load a custom script. Use a separately configured server for custom scripts.

### Screenshots

A local map screenshot without `--hud` takes the pure headless world path and does not start a server. Adding `--hud` uses the network session. Remote screenshots use `--connect`, with or without `--hud`.

```powershell
& "$env:CARGO_TARGET_DIR\debug\qf-client.exe" "$base\map_wbomb1.pk3" --game-dir $base --screenshot world.png --shot-size 1280x720
& "$env:CARGO_TARGET_DIR\debug\qf-client.exe" "$base\map_wbomb1.pk3" --game-dir $base --hud adem --screenshot match.png
& "$env:CARGO_TARGET_DIR\debug\qf-client.exe" --connect 127.0.0.1:27960 --game-dir $base --hud adem --screenshot remote.png
```

Local Bomb `--hud --screenshot` starts a local child match and waits, with a bounded timeout, for server-reported post-start match setup. Remote `--connect ... --screenshot` captures immediately from the first active verified snapshot, including warmup.

## CLI and utility help

The checked-in client parser generates `qf-client --help`. Its current launch flags include `--connect`, `--name`, `--password`, `--server-bin`, `--bots`, `--enemy`, `--no-downloads`, `--entry`, repeatable `--game-dir`, `--team`, `--gametype`, `--freeplay`, `--hud`, `--fullscreen`, `--fov`, `--sensitivity`, `--record`, `--trace`, `--trace-frames`, `--screenshot`, `--shot-eye`, `--shot-angles`, `--shot-size` and repeatable `--shot-light`. Use `qf-client --help` for generated argument details; the command rejects mixing a positional map and `--connect`.

`qf-server --help` documents `<MAP>`, `--bind`, `--entry`, `--game-dir`, `--gametype {bomb,freeplay}`, `--gametype-script`, `--bots`, `--enemy`, `--bot-script`, `--max-clients`, `--snapshot-hz`, `--password`, `--pure`, `--no-pure`, `--cheats`, `--instagib`, `--http-bind`, `--no-http-content`, `--content-base-url`, `--exit-on-disconnect`, `--idle-timeout-ms`, `--start-match`, `--trace` and `--trace-ticks`. `qf-swarm --help` lists its client-count, duration and expected-rejection options.

Useful test commands (run serially with the isolated target directory above):

```powershell
cargo test --locked -p qf-protocol
cargo test --locked -p qf-server --test virtual_net --test live_udp --test http_content --test gametype_host --test gametype_sandbox --test bot_seam
cargo test --locked -p qf-client
cargo test --locked --workspace
```