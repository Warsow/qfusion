# Networking Architecture and Protocol Plan

The Rust port defines a **new custom UDP protocol** rather than interoperating with legacy Qfusion / Warsow network traffic. This allows clean packet framing, typed ECS snapshot/delta serialization, and modern prediction/reconciliation without inheriting legacy wire quirks.

---

## Target Multiplayer Architecture

### Initial Multiplayer Scope

- **Mode & map**: **Bomb and Defuse** first, validated initially on `wbomb1` before expanding the official map pool.
- **Topology**: Headless, authoritative **Linux dedicated server** first (listen servers deferred).
- **Discovery & identity**: Direct IP / hostname connect with accountless player names and optional server passwords; server browsers, matchmaking, accounts, and external anti-cheat are out of scope for the initial release.
- **Tick & snapshot rates**: Fixed **125 Hz** (8 ms) server simulation tick and a **125 Hz** target snapshot rate, configured and measured independently so snapshot frequency can be tuned without altering physics.

### Authority, Prediction, and Lag Compensation

```mermaid
flowchart LR
  subgraph Client["qf-client"]
    IN["Sample WalkCommand + PlayerInput (125 Hz)"]
    PRED["Local Prediction Sub-schedule (pmove + touches + movers)"]
    INTERP["Remote Entity Interpolation"]
  end

  subgraph Server["Dedicated Server (Authoritative)"]
    AUTH["GameHost + Sim (125 Hz Schedule + Rhai Rules)"]
    HIST["Pose History Ring Buffer (<= 75 ms Rewind)"]
    SNAP["Snapshot & Delta Encoder"]
  end

  IN -->|"Unreliable sequenced UserCmd batch"| AUTH
  IN --> PRED
  AUTH --> HIST
  HIST -.->|"Hitscan rewind"| AUTH
  AUTH --> SNAP
  SNAP -->|"Unreliable delta/full Snapshots + acked cmd seq"| PRED
  SNAP --> INTERP
```

1. **Server authority**: Only the server executes `GameHost` Rhai hooks, weapon damage, objective timers, round transitions, and movement-limit validation.
2. **Client-side prediction & reconciliation**:
   - The client maintains a ring buffer of unacknowledged `(cmd_seq, WalkCommand)` inputs and predicts its own slot locally using the exact shared `pmove`, trigger-touch, and mover collision code in `qf-sim`.
   - On receiving a server snapshot acknowledging `cmd_seq`, the client restores its authoritative player/mover state from the snapshot and replays buffered commands `> cmd_seq`. Deterministic `pmove` ensures zero visual correction under loss-free, unmodified movement.
3. **Remote player & projectile interpolation**: Other players, movers, and projectiles render from an interpolation buffer between recent authoritative server snapshots rather than extrapolating rules client-side.
4. **Hitscan lag compensation**: The server records a bounded per-tick player bounding-box history and rewinds target hitboxes to the shooter's estimated view time during `Weapons::step`, clamped to a hard maximum rewind window of **75 ms**.

### Transport & Wire Principles

- **MTU budget**: Every UDP datagram stays `<= 1200` bytes to prevent IP-layer fragmentation.
- **Unreliable latest-wins state**: High-frequency `UserCmd` packets (carrying a small redundant window of recent unacknowledged commands to absorb single-packet drops) and `Snapshot` packets are sequenced and never retransmitted once superseded.
- **Delta snapshots & baselines**: Snapshots delta-compress typed ECS components (`Slot` players, `Mover`s, `Shot` projectiles, `Bomb`/`BombSite` state, `HudState`) against the latest snapshot baseline acknowledged by that client, falling back to periodic or reconnect full baselines when ack history expires.
- **Separate reliable control channel**: Low-frequency match events (connect/handshake, map/config strings, team/loadout commands, round announcements, disconnect) ride a lightweight sequenced reliable sub-channel inside the UDP session.
- **Telemetry & impairment gates**: The server tracks per-client bandwidth, packet loss, snapshot byte size, and prediction-correction rates, validated under automated impairment tests up to **200 ms RTT** and **3% packet loss**.

---

## Standalone Protocol Spike (`networking-poc`)

`networking-poc/` is a self-contained crate (`qfusion-networking-poc`, binary `net-poc`) outside the main Cargo workspace that proves out datagram framing, wrap-safe sequence tracking, malformed-input hardening, and decoupled simulation/snapshot loops ahead of full `Sim` integration.

### `QFNP` v1 Datagram Layout

Every datagram carries one big-endian (network byte order) message capped at `1200` bytes (`HEADER_LEN = 16`):

| Byte Offset | Size | Field |
|---:|---:|---|
| `0` | `4` | Magic bytes `QFNP` |
| `4` | `1` | Protocol version (`1`) |
| `5` | `1` | Message type (`1..=6`) |
| `6` | `2` | Payload length in bytes (`u16`) |
| `8` | `4` | Direction-local sequence number (`u32`, serial-number arithmetic) |
| `12` | `4` | Sender tick number (`u32`) |
| `16` | `N` | Message payload |

| Type | ID | Payload | Purpose |
|---|---:|---|---|
| `HELLO` | `1` | `nonce: u64` | Client initiates handshake (`seq = 1`, `tick = 0`). |
| `WELCOME` | `2` | `client_id: u32`, `nonce: u64` | Server binds peer address and echoes correlation `nonce`. |
| `INPUT` | `3` | `move_x: i16`, `move_y: i16`, `buttons: u16` | Client input frame (`axes` validated in `-1000..=1000`, `buttons == 0`). |
| `SNAPSHOT` | `4` | `client_id: u32`, `acknowledged_input: u32`, `x: i32`, `y: i32` | Authoritative server state + last processed input sequence. |
| `DISCONNECT` | `5` | `client_id: u32` | Client requests session teardown. |
| `DISCONNECTED` | `6` | `client_id: u32` | Server acknowledges clean session close. |

Decoders reject truncated, oversized, bad-magic, bad-version, unknown-type, mismatched-length, out-of-range, stale-sequence, and wrong-peer packets without panicking or terminating the server.

### Simulation Seam in the Spike

`networking-poc/src/main.rs` interacts with state stepping solely through `networking_poc::simulation::{InputFrame, AuthoritativeState, step}` (currently a placeholder integer accumulator). Replacing this placeholder with `qf-game`'s `GameHost` / `qf-sim`'s `Sim`—feeding `WalkCommand` + `PlayerInput` at 125 Hz and encoding `SimView` + ECS components into snapshots—is the planned bridge into production multiplayer.

### Running and Testing `networking-poc`

From `networking-poc/`:

```sh
# Run the 11 protocol unit tests and local subprocess lifecycle integration test
cargo test --all-targets

# Terminal 1: start the headless server (independent sim and snapshot rates)
cargo run -- server --bind 127.0.0.1:27960 --sim-hz 125 --snapshot-hz 60

# Terminal 2: run the mock client for 1 second at 125 Hz input rate
cargo run -- mock-client 127.0.0.1:27960 --duration-ms 1000 --input-hz 125 --move-x 1000
```
