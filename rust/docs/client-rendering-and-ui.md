# Client Runtime, Rendering, and UI

## Runtime boundary

`qf-client` owns the `winit` window, input, `NetworkSession`, status UI, in-game menus, HUD, audio glue and screenshots. `qf-render` owns `wgpu` world/model/effect rendering and the Canvas/overlay passes. The client does not own a local gameplay simulation host: a local map launch manages a separate `qf-server` process; a remote launch supplies only `--connect`.

## Two-stage renderer lifecycle

The client opens a single surface and status-capable overlay before the network handshake is complete. While connecting, downloading, validating/loading the map or waiting for the first snapshot, it draws a status/error panel. After verified content and an authoritative baseline make the session Active, it attaches the BSP scene, HUD and audio to the existing renderer/surface. The initial scene visibility is applied before its first draw. Resize and scene attachment do not require a second surface.

Connection statuses include the endpoint, current PK3 download progress, map load, waiting for snapshot and visible errors. Escape cancels before activation; Enter/Escape exits an error screen. Closing the window and bounded trace exit shut down the network session and local child.

## World projection

- Static map geometry and assets come from `LoadedMap` and the session's verified `AssetManager`.
- Full snapshot visibility and subsequent deltas update entity visibility. Full bitsets cover the server's encoded range; candidate map entities beyond that range start hidden. A delta can reveal or hide an indexed entity.
- Movers, projectiles, dynamic models and players use server snapshots/interpolation. Dynamic model skins are preserved.
- Remote player and carrier props are projected only for living snapshot players with an authoritative pose. The roster decorates a pose; it cannot manufacture one. Redacted enemy poses do not render at `[0,0,0]`.
- Remote laser beams use the visible player's pose plus replicated firing metadata and stop when that player becomes redacted or disappears. The local weapon retains its immediate local trace path.
- Visibility updates change model visibility; mover geometry remains driven by authoritative mover poses.

For custom gametypes, the server sends `GametypeWire::Custom` but does not send its arbitrary spawn filter. The client prepares a presentation-only candidate projection, defaults candidates to hidden and applies the server baseline/deltas. This is not a client simulation or gametype authority.

## HUD, menus and audio

`HudController` builds the same Canvas for windowed and screenshot output. Server-provided gametype HUD data and option schema feed presentation; menu actions become network commands and values remain server-authoritative. See [menu inventory](./menu-ui-inventory.md).

The engine audio backend is implemented, and QFNP v2 carries typed sound events. The active client also initializes map-bound audio from verified content. However, custom gametype speaker/ambient initialization is not present in the server metadata; the client deliberately leaves those custom initial lists empty. Full authoritative custom ambient/loop behavior is therefore not claimed.

## Screenshots

`qf-client --screenshot FILE` has three relevant modes:

1. Positional map + no `--hud`: direct headless world rendering; no network session or server process.
2. Positional map + `--hud`: managed local server, verified network session, first active snapshot, then HUD/world rendering.
3. `--connect HOST:PORT`: remote network screenshot, with optional HUD. Without `--hud`, an empty overlay is used; there is no local-map fallback.

Network screenshots use the same visible-player/carrier projection, authoritative mover/projectile state and visibility inputs as the window renderer. They have bounded activation, Bomb-start and cleanup behavior.

## Generation handling and known limits

`ClientRenderer` keys attached map-bound scene state by server `spawn_count` and can replace a scene when a different generation becomes Active, while retaining the window surface. This only describes renderer-side capability: the current client phase machine does not accept a new `ServerData` during an already Active session, so live map changes have not been established.

PVS/frustum culling, full skeletal player animation/viewweapons, all legacy QML screens and complete custom-gametype ambient authority are not implied by the implemented renderer.