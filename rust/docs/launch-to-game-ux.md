# Launch-to-game UX flow

This document traces the **base C/C++ Qfusion client** from process launch to
active gameplay. It is intended to be the behavioral reference for client and
UI rewrites. The Rust client has a different, currently shorter path; see
[Rust client delta](#rust-client-delta).

Once the active gametype is Bomb and Defuse, continue with the
[Bomb and Defuse match UX flow](./bomb-match-ux.md).

The exact visual composition is owned by the QML files in
[`source/client/ui/`](../../source/client/ui/). The native client bridges user
intent into console commands and connection/session state in
[`cl_main.cpp`](../../source/client/cl_main.cpp) and
[`uisystem.cpp`](../../source/client/ui/uisystem.cpp).

## Flow at a glance

```mermaid
flowchart TD
    A[Launch executable] --> B[Load config, content, video, audio, QML]
    B --> C{Update available?}
    C -- yes --> D[Update screen]
    D -- Skip --> E[Intro / conduct screen]
    D -- Download --> X[Open update URL and quit]
    C -- no --> E
    E -- Agree --> F[Disconnected primary menu]
    E -- Disagree --> X

    F --> G[Play online]
    F --> H[Local game wizard]
    G --> I[connect address]
    H --> J[map selected gametype/map/rules]

    I --> K[Connection screen]
    J --> L[Start built-in server]
    L --> M[Loopback connect]
    M --> K

    K --> N[Challenge and handshake]
    N --> O[Server data, config strings, baselines]
    O --> P{Missing server assets?}
    P -- yes --> Q[Download and validate files]
    Q --> R[Load map and client game module]
    P -- no --> R
    R --> S[Send begin]
    S --> T[Server spawns client]
    T --> U[First valid snapshot]
    U --> V[CA_ACTIVE: world and HUD enabled]
    V --> W[In-game menu]
    W -- Join / choose team / ready --> Y[Gameplay input]
```

Explicit startup commands such as `+connect <address>` or `+map <map>` skip the
update and intro gates and enter the connection path directly.

## 1. Boot and first interaction

The platform entry point initializes SDL and enters the engine's frame loop:

1. `Qcommon_Init()` parses command-line cvars and commands and loads the
   default, user, auto-exec, and post-init configuration.
2. The client initializes video, audio, input, networking, the server-list
   model, the persistent CGame state, and the QML UI.
3. `CL_Init()` performs the update check before entering the main event loop.
   The async-stream request is waited on synchronously, with the configured
   short timeout, so a slow response delays the first rendered frame.
4. The main loop runs `Qcommon_Frame()` and `CL_Frame()`. UI state is refreshed
   immediately before rendering, so the active QML screen is derived from
   client state rather than being selected by the connection code itself.

For a normal disconnected launch, the client presents these gates:

1. **Update screen**, but only if the version check found a newer version.
   `Skip` continues; `Download` opens the project URL and quits.
2. **Intro/conduct screen**. `Agree` continues; `Disagree` quits.
3. **Disconnected primary menu**, drawn over the 3D background map with menu
   music active.

The update/intro flags are process-local UI state. Late command-line commands
that move the client beyond `CA_DISCONNECTED` also mark both gates complete for
that process.

Relevant code:

- [`sdl_client.cpp`](../../source/client/platform/sdl/sdl_client.cpp)
- [`lifecycle.cpp`](../../source/common/lifecycle.cpp)
- [`CL_Init`](../../source/client/cl_main.cpp)
- [`UpdateScreen.qml`](../../source/client/ui/UpdateScreen.qml)
- [`IntroScreen.qml`](../../source/client/ui/IntroScreen.qml)
- UI state selection in
  [`QtUISystem::refreshProperties`](../../source/client/ui/uisystem.cpp)

## 2. Disconnected primary menu

[`PrimaryMenu.qml`](../../source/client/ui/PrimaryMenu.qml) exposes four top-level
areas:

- **Play online**: server discovery and direct connection.
- **Local game**: gametype, map, and rules wizard that starts a built-in
  server.
- **Demos**: demo playback.
- **Settings**: client configuration.

The upper-right action is **Quit** while disconnected. Escape closes a nested
page; at the outermost disconnected page it remains in the primary menu.

The primary menu is a QML overlay, but it is not a separate application state.
Its two stack views expose either main-menu pages while disconnected or the
in-game action menu while connected.

## 3. Online path

[`PlayOnlinePage.qml`](../../source/client/ui/PlayOnlinePage.qml) starts server
discovery and optionally filters out full or empty servers. The user sees
server cards with address, map, gametype, population, match time, scores, and
team/player lists.

The connection action is the server-address link on a card. It invokes:

1. `UI.ui.connectToAddress(address)` in
   [`ServerBrowserCard.qml`](../../source/client/ui/ServerBrowserCard.qml).
2. `QtUISystem::connectToAddress()`, which appends `connect <address>` to the
   client command buffer.
3. `CL_Connect_f()`, which parses the address, disconnects any old session,
   selects the UDP socket, stores the destination, and changes to
   `CA_CONNECTING`.

If discovery finds no servers, **Play offline** replaces the online page with
the local-game wizard.

## 4. Local-game path

[`LocalGamePage.qml`](../../source/client/ui/LocalGamePage.qml) is a three-step
wizard:

1. **Select the gametype** from `.gtd` definitions. Only gametypes with at
   least one installed map are listed.
2. **Select the map**. The gametype definition supplies the allowed maps and
   their suggested player counts.
3. **Set rules**: Instagib, LAN visibility, bot count, and bot skill.

`Start` calls `QtUISystem::launchLocalServer()`, which sets
`g_gametype`, `g_instagib`, `g_numbots`, `sv_public`, and `sv_skilllevel`, then
queues `map <name>`.

Starting a new local server:

1. `SV_Map_f()` validates the map and calls `SV_Map()`.
2. `SV_InitGame()` initializes server state and the loopback socket.
3. `SV_SpawnServer()` loads collision and entity data, spawns the gametype
   world, and moves the server to `ss_game`.
4. The built-in server signals the client to disconnect old session state and
   begin its loading presentation.
5. `CL_CheckForResend()` notices the running local server and connects over
   loopback.

From that point, local and remote games use the same client handshake, asset,
and snapshot path.

Relevant code:

- [`LocalGamePage.qml`](../../source/client/ui/LocalGamePage.qml)
- [`QtUISystem::launchLocalServer`](../../source/client/ui/uisystem.cpp)
- [`SV_Map_f`](../../source/server/sv_main.cpp)
- [`SV_SpawnServer`](../../source/server/sv_main.cpp)
- [`CL_CheckForResend`](../../source/client/cl_main.cpp)

## 5. Connection and loading

The QML connection screen is intentionally sparse: it shows the loading logo
during normal connection and a modal error dialog after a failure. The current
UI does not present handshake, download, map-load, or percentage status text.

The client state progresses as follows:

| Client state | User-visible stage | Main work |
|---|---|---|
| `CA_DISCONNECTED` | Primary menu and background map | No active session |
| `CA_CONNECTING` | Connection screen | UDP/loopback challenge and connect packet retries |
| `CA_HANDSHAKE` | Connection screen | Net channel established; request the initial server payload |
| `CA_CONNECTED` | Connection screen/loading presentation | Receive server data, config strings, baselines, downloads, map, and CGame |
| `CA_ACTIVE` | World rendered; in-game menu initially opens | First valid snapshot has reached CGame |

`CA_LOADING` is part of the public state enum and is recognized by the UI mask,
but the current connection trace transitions from `CA_CONNECTED` to
`CA_ACTIVE` without assigning `CA_LOADING`.

### Network setup

For a remote session, the client requests a challenge, sends the connect
packet, establishes the net channel, and queues `new`. The server replies with
server data. The client then requests config strings in chunks, followed by
entity baselines.

### Downloads and CGame initialization

When the server sends `precache`, the client:

1. Checks the server's pure-file list.
2. Requests missing maps, models, or sounds. HTTP or in-protocol transfer is
   selected by the server and client capabilities.
3. Validates checksums, mounts newly downloaded files, and restarts affected
   media when needed.
4. Loads the server-selected map into the client collision model and verifies
   its checksum.
5. Initializes CGame (`CG_Init`), then sends `begin <spawn-count>`.
6. On acceptance, the server marks the connection as spawned and calls
   `G_ClientBegin()`.

These operations remain under the connection screen. A remote user who presses
Escape while establishing a session is routed to `disconnect`.

### The active threshold

The first valid snapshot is not merely data arrival. `CG_NewFrameSnap()` must
accept the pending snapshot. Only then does `CL_AdjustServerTime()` transition
the client from `CA_CONNECTED` to `CA_ACTIVE`.

That distinction is important for future clients:

- `CA_CONNECTED` means the session exists and CGame may be loading.
- `CA_ACTIVE` means there is a valid client game view that may receive
  gameplay input and display the HUD.

## 6. First frame in a match

When the client becomes `CA_ACTIVE`, the world renderer and HUD are available.
The UI controller still opens the primary menu over the view and refreshes the
gametype option models.

The server's generic `G_ClientBegin()` initially places a new client in
spectator state with noclip movement and emits the gametype `enterGame` event.
Gametype-specific rules may immediately modify that state, but the normal
user-controlled continuation is:

1. Open the **in-game General** menu.
2. Select **Join**.
3. For a two-team match, select Alpha, Beta, or Any Team; otherwise join
   directly.
4. Wait for replicated team state to confirm the request.
5. If readiness is required, select **Ready**.
6. Return from the menu and resume gameplay input.

The menu retries join commands briefly and shows a failure card if no
confirmation arrives. Warmup permits some team changes immediately;
mid-match team changes and disconnects may require confirmation. **Spectate**
keeps the player out of the active roster.

Relevant code:

- in-game branches in
  [`PrimaryMenu.qml`](../../source/client/ui/PrimaryMenu.qml)
- `UI.ui.join()`, `joinAlpha()`, `joinBeta()`, `setReady()`, and `spectate()`
  in [`uisystem.cpp`](../../source/client/ui/uisystem.cpp)
- [`G_ClientBegin`](../../source/server/game/client.cpp)
- snapshot-to-active transition in
  [`CL_AdjustServerTime`](../../source/client/cl_main.cpp)

## 7. Input ownership

Input is captured by the currently active presentation:

- An open modal menu, connection dialog, console, chat popup, or action-request
  UI is served before gameplay bindings.
- Opening a menu clears held input states to avoid stuck movement or fire.
- Gameplay mouse and keyboard commands are passed to CGame only when the UI
  does not grab them.
- Escape has a state-dependent meaning:
  - during connection, disconnect;
  - while a QML page is open, move back in the UI;
  - during active play, open the primary/in-game menu;
  - in post-match, show the primary menu/scoreboard presentation.

This routing is why the "world is rendering" and "the user can play" conditions
must remain separate.

## 8. Failure and exit routes

- Connection refusal, timeout, server termination, wrong protocol, missing
  content, and checksum failures all exit the normal connection path.
- A server-directed failure can request no reconnect, user-choice reconnect, or
  password retry. QML then changes the connection logo to a dialog with the
  server's message.
- `disconnect` tears down CGame and server-specific media, resets client
  session state, and returns to the disconnected primary menu.
- **Disconnect** is immediate for spectators/warmup and confirmed for active
  players.
- **Quit** writes configuration, disconnects, shuts down client media and UI,
  and exits.

## UX invariants to preserve

1. **The update/intro gates are launch gates, not match state.** Explicit
   connect/map commands bypass them.
2. **The local and online paths converge before asset loading.** A future
   client should not duplicate map/content preparation for loopback versus
   network sessions.
3. **A valid socket is not a valid game view.** UI should remain in a
   connection/loading context until server data, assets, CGame, and the first
   snapshot are complete.
4. **Connection-to-active is different from spectator-to-player.** The game
   can be active and render HUD while the user still needs to join, choose a
   team, or ready up.
5. **QML owns presentation; commands own mutation.** User actions should not
   directly mutate replicated game state. They queue commands and wait for
   authoritative state to confirm the result.
6. **Every state must release input capture on exit.** Menu, connection,
   gameplay, and focus-loss transitions must not retain movement, fire, or
   modal input.

## UX risks and migration notes

- **Startup can appear stalled.** The update check runs before the normal
  frame loop. A timeout is bounded but still delays visible progress.
- **Loading feedback is minimal.** Handshake, missing-asset downloads, map
  loading, and CGame setup share the same logo-only screen. The existing
  download cvars could support progress without changing the connection
  protocol.
- **"In game" has two user gates.** `CA_ACTIVE` proves that the first snapshot
  is valid, but the player is often still in a menu and/or spectator state
  until Join, Team, and Ready complete.
- **UI flow is state-derived.** This avoids keeping QML and C++ navigation in
  sync manually, but it means every transition must have an unambiguous client
  state. The currently unused `CA_LOADING` is a source of ambiguity for a
  reimplementation.
- **Server-address interaction is narrow.** The online card exposes the
  address text as the connect target; the surrounding card is informational.

## Rust client delta

The Rust port implements a unified local game path through `GameHost` and
`LocalGameSession`:

1. `qf-client` requires a `.bsp` or `.pk3` positional argument and parses all
   CLI options.
2. `LoadedMap::load` parses the map and world mesh before the window exists.
3. `LocalGameSession::new()` selects the authoritative gametype script:
   `bomb.rhai` for Bomb and Defuse or `freeplay.rhai` for team Freeplay.
   `--gametype bomb|freeplay` selects the mode; `--freeplay` is its alias.
4. Launching without `--team` creates the local player as authoritative
   `Team::Spectator`. The first frame renders the world with the state-dependent
   in-game lobby menu over it. Spectators can `Join`, choose `Alpha`, `Beta`,
   `Any Team`, or `Spectate`; team players can `Ready` / `Not Ready`, open
   `Loadout`, `Switch Team`, or `Spectate`.
5. `--team alpha|beta` optionally auto-joins that team. In Bomb this starts in
   warmup; in Freeplay it starts active team play with all weapons and infinite
   ammo, instant respawns, map pickups, and the Freeplay damage/team rules.
6. Spectator mode is now authoritative `Team::Spectator` rather than a standalone
   noclip flag. It drops a carried Bomb, updates elimination checks on team
   change, supports WASD free-fly with `Space`/`C` or `R`/`F`, and exposes
   Chasecam. Left-click cycles living players and right-click toggles
   Chasecam versus Free-Fly. `HudEnv` receives spectator/chase move types and
   `chasing`; `spec_hud` or the regular-HUD fallback supplies the presentation.
7. The first window-resume event creates the GPU renderer and begins rendering.
   There is no update screen, intro/conduct screen, remote server browser,
   local-game wizard, network connection/loading screen, or network handshake.

Bomb warmup parity improvements are implemented: it starts in warmup with
practice firing and instant warmup respawn, ready negotiation starts the 5-second
countdown (with `--enemy` auto-ready and `Not Ready` aborting countdown),
loadout includes Preferred Carrier, and `can_shoot` gates firing by phase and
spectator state. The fallback pre-round label is `ROUND <round> - GET READY`.

Remaining gaps are presentation/network rather than the local host rules:
`--enemy` is a standard opposing player slot with neutral input and no AI; it
receives normal movement, collision, and weapon knockback but does not navigate or
fire by itself. There is no remote network session or base update/intro, no carrier
backpack model or authoritative player-list `is_carrier` flag, and postmatch
remains on the map until quit. The Rust menu implementation is immediate-mode
rather than base C/C++ QML.

The existing `ClientSession`/`SessionSnapshot` seam carries local match,
roster, spectator, HUD, and lobby state for a future network-backed outer client
state machine, but it does not itself provide the base boot/menu/network journey.