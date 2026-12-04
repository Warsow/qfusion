# Networking and QFNP v2

## Implemented topology

`qf-protocol` is the bounded Sans-I/O contract; `qf-server` owns UDP sockets and authoritative match execution; `qf-client` owns a nonblocking UDP socket and a `NetworkSession`. Local play starts a `qf-server` child on loopback. `qf-client --connect HOST:PORT` connects to an already-running server. Both paths use the same handshake and activation flow; the client never embeds the server host.

The protocol is new and custom; it is not compatible with legacy Qfusion/Warsow packets.

## Timing and state

- **Simulation:** fixed 125 Hz (8 ms) in the server.
- **Snapshots:** default 125 Hz, independently configured by `qf-server --snapshot-hz` (valid 1–125 Hz).
- **Commands:** bounded batches of up to four user commands with sequence acknowledgement and retransmission/redundancy support in the session driver.
- **Snapshots:** full baselines and acknowledged-baseline deltas carry local-player state, roster, movers, projectiles, dynamic models, gametype HUD values and visibility. Missing-baseline recovery requests a full snapshot.
- **Presentation:** the client predicts local movement and reconciles acknowledgements; remote poses are interpolated. A roster entry with no pose is explicitly non-renderable, not an origin position.

## QFNP v2 wire envelope

The protocol constants in `qf-protocol/src/types.rs` are authoritative:

| Property | Value |
|---|---:|
| Magic / version | `QFNP` / 2 |
| Header | 28 bytes |
| Maximum UDP datagram | 1,200 bytes including header |
| Maximum payload | 1,172 bytes |
| User-command batch | 1–4 commands |
| Snapshot fragments | At most 4 datagrams |
| Reliable message | At most 65,536 bytes |

Integers and floating-point bit patterns use big-endian wire order. Decoders reject unknown tags, invalid UTF-8, trailing bytes, malformed lengths and invalid values. The crate provides codecs and deterministic session logic, not sockets or cryptographic authentication.

Reliable messages include server/map/content metadata and gametype option schema, option status, server prints and typed gameplay events. Snapshot state is bounded and may use a `CMP1`-qualified delta-body encoding. Entity visibility is a full bitset on a full snapshot and an indexed change list on deltas; visibility indices not included by the server are not implicitly visible.

## Server and client commands

The following `qf-server --help` output was checked from the existing built executable in this worktree. The server requires `<MAP>` (raw BSP or PK3). Key options include `--bind` (default `0.0.0.0:27960`), `--entry`, repeatable `--game-dir`, `--gametype bomb|freeplay`, `--gametype-script`, `--bots 0..63`, `--enemy`, `--bot-script`, `--max-clients 1..64`, `--snapshot-hz 1..125`, `--password`, `--pure`, `--no-pure`, `--cheats`, `--instagib`, `--http-bind`, `--no-http-content`, `--content-base-url`, `--exit-on-disconnect`, `--idle-timeout-ms`, `--start-match`, `--trace` and `--trace-ticks`.

A PK3 map is pure by default unless `--no-pure` is selected; `--pure` requires a PK3 input. In pure mode the server advertises the allowed pack set as required and constrains its VFS to that set. `--no-pure` does not mean “no map verification”: the selected map pack and map bytes are still checked by the client.

Example dedicated server (built-in HTTP serving remains enabled):

```powershell
qf-server.exe 'C:\Warsow\basewsw\map_wbomb1.pk3' --game-dir 'C:\Warsow\basewsw' --bind 0.0.0.0:27960 --pure
```

Then connect a client from another terminal:

```powershell
qf-client.exe --connect 127.0.0.1:27960 --name Ada --game-dir 'C:\Warsow\basewsw'
```

`qf-server --help` and `qf-swarm --help` are the CLI authority. `qf-client` requires exactly one positional map or `--connect`; its generated `--help` includes `--name`, `--password`, `--no-downloads`, `--team`, repeatable `--game-dir`, `--hud`, `--screenshot` and rendering/profiling flags. The executable parser is in `qf-client/src/cli.rs`.

## HTTP content and pure VFS

When the server has distributable PK3s, it starts its built-in HTTP content service unless `--no-http-content` is set. `--http-bind` selects its bind address (otherwise the UDP bind IP with an ephemeral port). The server binds each transfer to an active session and serves only indexed archives; `--content-base-url` advertises an external HTTP mirror instead of starting the built-in listener.

The client accepts only safe `.pk3` manifest entries, checks file size and SHA-256, mounts verified packs, then verifies map name/entry and BSP SHA-256 before `Begin`. Downloads use the managed Qfusion cache; `--no-downloads` turns a missing required pack into a connection failure. Pure VFS lookup is limited to the server's allowed archive digests, so loose/unapproved overrides do not replace verified pure content.

## Gametype options and bot seam

`qf-protocol` carries `GametypeOptionDef` schemas (`Toggle`, `SingleSelect`, `MultiSelect`) and authoritative option values. Menus issue a `SetOption` command; displayed values update from server status rather than optimistic client state. A custom gametype's wire identity is its script-derived name, and its behavior remains server-authoritative.

`--gametype-script` and `--bot-script` configure separate server-side sandbox hosts. The client CLI can request built-in local Bomb/Freeplay and bots, but it does not supply a custom script to the managed child. Run a separately configured `qf-server` for custom scripts, then connect with `--connect`.

## Verification commands

Use an isolated `CARGO_TARGET_DIR` and run Cargo commands serially when sharing a target directory:

```powershell
cargo test --locked -p qf-protocol
cargo test --locked -p qf-server --test virtual_net --test live_udp --test http_content --test snapshot_consistency --test gametype_host --test gametype_sandbox --test bot_seam
cargo test --locked -p qf-client
```

No latency-compensation, Internet-scale impairment, discovery, account or matchmaking guarantee is implied by these tests.