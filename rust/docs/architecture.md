# Architecture and Authority Boundaries

## Current shape

The Rust runtime separates deterministic mechanics, protocol, authority, presentation and platform integration. Local and remote launches share one network-only client path.

```mermaid
flowchart LR
  C[qf-client<br/>window, HUD, input, NetworkSession] <-->|QFNP v2| P[qf-protocol<br/>bounded Sans-I/O]
  P <-->|UDP runtime| S[qf-server<br/>authoritative host]
  S --> G[qf-server::gametype<br/>Rhai rules]
  S --> B[qf-server::bot<br/>Rhai bot]
  S --> Sim[qf-sim<br/>125 Hz mechanics]
  C --> Sim
  C --> Content[qf-content<br/>verified VFS / BSP]
  S --> Content
  C --> Render[qf-render<br/>wgpu / headless]
  C --> Audio[qf-audio]
  Render --> Math[qf-math]
  Sim --> Math
  P --> Math
```

| Package | Boundary |
|---|---|
| `qf-math` | Shared engine math and coordinate conventions. |
| `qf-content` | PK3 and loose-directory VFS, BSP parsing, asset references and content identity. |
| `qf-sim` | Deterministic movement, collision, ECS entities, weapons, pickups, movers and typed events. |
| `qf-protocol` | QFNP v2 wire types, bounded codecs, sequencing, snapshot deltas and Sans-I/O session driver; no socket I/O. |
| `qf-server` | UDP transport runtime, match facade, custom gametype host, separate bot host and optional HTTP PK3 serving. |
| `qf-client` | Thin desktop shell, client `NetworkSession`, prediction/interpolation, menus/HUD, audio glue and screenshots. |
| `qf-render` / `qf-audio` | GPU/headless presentation and audio device/mixer integration. |

The client starts a managed `qf-server` subprocess for local map launches; it has no server-library or Rhai dependency. The protocol is shared, so the local loopback and remote paths exercise the same handshake, verification, first-snapshot and active-session lifecycle.

## Implemented seams

### Simulation and rules

`qf-sim` advances deterministic movement and gameplay mechanics at fixed 8 ms (125 Hz) steps. `MapEntities` and the public simulation values keep `bevy_ecs` internals behind engine-owned interfaces. Ordered entity/slot processing and seeded randomness support repeatable state and replay checks. Generic `MapSpawnFilter` configures map entities; it is not itself a gametype authority.

`qf-server::gametype` runs Bomb, Freeplay or a supplied Rhai script over `qf-sim`. The server script owns round/match state, options, HUD values, objectives and rules hooks. `qf-server::bot` is a distinct host with a bounded, read-oriented perception API and staged decisions. Script failures or budget exhaustion do not expose mutable world access to the bot; the host falls back to neutral decisions. Neither host runs in the client process.

### Protocol and authority

`qf-protocol` encodes QFNP v2 datagrams (1,200-byte maximum including a 28-byte header) and validates bounded messages. `qf-server` runs the authoritative simulation at 125 Hz; snapshots default to 125 Hz and can be configured from 1 through 125 Hz. Clients send bounded user-command batches, predict local movement, reconcile acknowledged state, and interpolate remote state. Full and delta snapshots include player/mover/projectile/model data, gametype HUD data and entity visibility.

The client trusts an interpolated player pose only when it is present in the authoritative snapshot. A redacted/missing pose is not reconstructed from roster metadata and is never projected at the origin.

### Content verification and presentation

`qf-content::Vfs` supports case-insensitive lookup and mount precedence. Server content metadata identifies PK3s by name, size and SHA-256. The client verifies required archives and selected map entry/hash before sending `Begin`; pure sessions limit VFS reads to the server's allowed archive digest set. Missing required archives use the advertised HTTP content endpoint, are staged and verified before mounting.

`qf-client` creates a window surface and status overlay before activation. It attaches map scene/HUD/audio from verified assets after a valid first snapshot. Initial visibility is applied before the first scene draw; subsequent visibility deltas update the scene. The renderer uses the same projected world props for live frames and network screenshots.

## Explicit limits

- `ServerData` carries the gametype name and schema, but not an arbitrary custom script's `MapSpawnFilter`. Custom maps therefore use a candidate-only client presentation projection; the replicated visibility baseline/deltas decide what's rendered. The candidate projection is not simulation authority, and indices outside the server's visibility bitset start hidden.
- QFNP v2 carries sound events, but custom speaker/ambient initialization is not derivable from current `ServerData`; the client deliberately does not invent that state. Do not claim complete custom-gametype sound-loop parity.
- `ClientRenderer` has spawn-generation-aware attach/replacement logic on the same surface. The client phase machine does not currently demonstrate a new `ServerData`/active-generation transition during an established session, so live map changes are not a supported/verified behavior.
- No server browser, matchmaking/account service, C++ wire compatibility or full base-client main menu is implemented.

## Related references

See [networking](./networking.md), [simulation and gameplay](./simulation-and-gameplay.md), [rendering and UI](./client-rendering-and-ui.md), [content](./content-and-map-ir.md), and [profiling](./profiling.md).