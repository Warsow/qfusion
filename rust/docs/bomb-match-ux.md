# Bomb and Defuse match UX

## Authority and launch

Bomb and Defuse runs as a `qf-server` gametype over `qf-sim`; the client is a networked presentation/input endpoint. A local `qf-client <MAP>` still starts a separate server process and then connects through QFNP v2. The default dedicated server mode is Bomb. Its script-defined map filter is `mode_tag=bomb`, team-based, no map pickups, and a five-player team limit.

The server-side rule and option source is [`qf-server/scripts/gametypes/bomb.rhai`](../qf-server/scripts/gametypes/bomb.rhai). The client receives the gametype HUD and events from the active session; it does not own round timers or objective state.

## Match flow presented by the server

The Bomb script owns warmup, ready negotiation/countdown, pre-round setup, live round, objective progression, outcomes and match end. In the live round it publishes the state needed for the HUD, including team scores, round/match labels, clock, attack role, carrier state, bomb/site/progress and readiness. Death, team changes, bomb state and round outcome are authoritative server changes.

The high-level player journey is:

1. A spectator opens the in-game lobby and requests Alpha, Beta, Any Team or Spectate. The menu closes only in response to the active client flow; the server remains the authority for accepted team state.
2. If the gametype permits readiness, the client sends the ready toggle. The countdown and transition to active play are driven by the server script.
3. The server assigns roles/spawns and publishes round state. The client presents the received HUD and world state.
4. Carrier, plant/arm, defuse, elimination and timer results are resolved by the server's rules and mechanics. The client displays the authoritative bomb/HUD state and replicated events rather than predicting objective outcomes.
5. Round score and match completion remain server-owned; the map can remain visible after a match ends.

Exact timings and options are script configuration, not hard-coded client constants. Do not infer a round duration from the renderer or claim that a client-side countdown is authoritative.

## Options and world presentation

The server sends a `GametypeOptionDef` schema plus current values. The client builds an `OPTIONS` page from that schema: toggles are inline; single-select values and supported two-choice multi-select options open bounded submenus. The client sends the schema command and arguments, and selection markers follow server-reported option values.

Dynamic model snapshots and player metadata can render the visible carrier with a carried bomb prop. A dropped/planted bomb model is presented when the authoritative server publishes it. Player props are built only from snapshot entries with a non-redacted pose; roster-only metadata is not a position. Entity visibility full baselines and deltas control eligible map-entity presentation.

## Current Rust UX and controls

The Rust build does not reproduce the base client's full QML pages. It supports the connection status screens, active lobby/pause/team actions, server-defined options, HUD runtime/editor, and active world/HUD presentation. `M` opens the team/lobby surface and `L` opens the options/loadout surface in the current window shell; Escape routes through the menu or cancels an unactivated connection.

The local client can request bots with `--bots N` or `--enemy` (one bot). A custom server bot uses `qf-server --bot-script`; the client process does not load bot scripts.

## Implemented and conditional behavior

**Implemented:** server-side Bomb script, network-authoritative HUD/options/events, local and remote QFNP sessions, visibility-driven map presentation, player/carrier projection, and headless network screenshots.

**Not claimed:**

- A complete base-client post-match scoreboard/menu, server browser or local-game wizard.
- A custom script's exact map spawn filter on the client. `ServerData` does not carry the arbitrary filter; custom maps use a candidate-only client projection and the visibility baseline/deltas. This projection never spawns simulation entities.
- Authoritative custom-gametype ambient speaker/loop state. QFNP carries sound events, but the current server metadata omits custom filter/ambient initialization; the client leaves custom speaker initialization empty rather than fabricating it.
- A working live map-change transition after `Active`. Renderer scene replacement is generation-aware, but the client network phase does not yet demonstrate a new active generation.

See [networking](./networking.md), [client rendering](./client-rendering-and-ui.md), and [menu inventory](./menu-ui-inventory.md).