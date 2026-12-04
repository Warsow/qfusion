# Simulation, ECS, and Gameplay

## Authority split

`qf-sim` contains deterministic mechanics; `qf-server` owns the match and runs its rules; `qf-client` consumes authoritative snapshots and predicts only the local movement path needed for presentation. There is no client-embedded gametype host.

## Fixed-step simulation

The server advances the simulation at a fixed 125 Hz (8 ms per tick). The `qf-sim` crate owns movement, collision queries, ECS map entities, weapons, damage, pickups, triggers, movers and typed simulation events. It remains usable without a window, GPU or audio device. Public session/protocol values avoid exposing ECS implementation identities.

Deterministic step inputs, stable iteration and seeded randomness are used for repeatable simulation. Hash/replay checks and movement trace fixtures cover core behavior; see [movement and collision](./movement-and-collision.md). Rendering, network timing and audio output are not inputs to the server's simulation state.

## Map entities and spawn filtering

`MapSpawnFilter` is a generic map-entity selection policy used by `MapEntities::spawn_with_filter`; it does not itself define gameplay. The built-in server scripts provide the policy for Bomb and Freeplay. The client has its own presentation map projection after content verification.

The server's `ServerData` does not transmit an arbitrary custom-script spawn filter. For a custom gametype, the client prepares candidate presentation entities from the map, then applies the server's visibility full baseline before drawing and later deltas. Candidates outside the server's visibility index range default hidden. That projection is presentation-only: it does not create client-side simulation entities or assert which entities the script considers gameplay objects.

## Server-side gametype seam

`qf-server::gametype` provides the `GametypeProgram`/`RhaiGametypeHost` seam. The built-in scripts are in `qf-server/scripts/gametypes/`. The script's required hooks define its spawn filter, initialization and tick behavior; optional hooks handle match start, join/leave/team changes, commands, damage, options schema/status, HUD, public objectives and reloads. Mechanics remain in Rust `qf-sim`; the script owns higher-level match/rule decisions.

`qf-server --gametype-script PATH` loads a custom server script and advertises its basename as the custom gametype name. This flag belongs to the dedicated server CLI. `qf-client` does not pass a custom script to the managed local server child; run a configured server separately and connect with `--connect`.

## Bot seam

`qf-server::bot` is separate from the gametype host. `BotProgram` has bounded `init_bot`/`tick_bot` hooks and optional event/reload hooks. Its view contains filtered teammate, enemy, pickup, projectile, HUD and objective data plus trace/line-of-sight queries; staged decisions produce movement, weapon input and commands. The bot does not receive mutable simulation or gametype state. A host error or operation-budget exhaustion discards the staged result and falls back to neutral input.

The server has a built-in practice bot script; `--bots`/`--enemy` request bots and `--bot-script` selects an external bot script. The client does not execute bot code.

## Network replication and client prediction

QFNP v2 snapshots carry local-player state, roster, mover/projectile/dynamic-model updates, gametype HUD values and visibility. Client prediction/reconciliation is local-player movement only; server rules, damage, objective timing and accepted menu commands remain authoritative. Remote models require a present, non-redacted pose. Visibility deltas and mover poses are applied to presentation, not fed back as rule authority.

Server gameplay events include typed weapon, trigger, pickup, sound, explosion, kill-feed and announcement data. This supports replicated sound events, but not every ambient loop can be reconstructed from snapshots. In particular custom server metadata omits ambient speaker initialization; no custom ambient authority is claimed.

## Current limitations

- Custom spawn filtering is not part of `ServerData`; client candidate filtering is not exact script authority.
- Custom ambient speaker/loop state is not sent as map initialization metadata.
- A client renderer can replace scene state by active spawn generation, but the client network phase does not currently demonstrate a new `ServerData` after activation; live map changes remain unverified.
- Bot behavior is a bounded server-side script interface, not a guarantee of sophisticated navigation or competitive AI.