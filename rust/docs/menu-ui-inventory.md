# Menu and UI Surface Inventory

This inventory separates the legacy base-client reference from the current Rust client. The Rust client has no disconnected main-menu stack and does not reproduce the C++ QML flow.

## Base C/C++ reference surfaces

The original client exposes online server discovery/direct connect, a local-game gametype/map/rules wizard, demos, settings, quit/disconnect, and a connected in-game stack for joining, teams, readiness, loadout and match actions. Its QML pages remain useful UX references, but they are not Rust implementations.

## Rust surfaces currently implemented

| Surface | Current behavior |
|---|---|
| Connection/status | Connecting, HTTP download progress, map loading, waiting for first snapshot and visible error states. Escape cancels before activation; Enter/Escape exits an error. |
| In-game lobby/pause | Opened after activation for spectators; provides active session actions such as join/team, ready state, options and resume/back routes. |
| Team selection | Requests Alpha, Beta, Any Team or Spectate through a command; accepted state comes from the server. |
| Gametype options | Constructed from the server-provided schema. No schema means no options row. |
| HUD | Runtime HUD rendering/settings and layout editing using the Canvas overlay. |
| Screenshot | Headless world-only mode for local map input without `--hud`; network-backed projection for HUD/local-server or remote screenshots. |

The window shell's title documents the current quick keys: `M` team/lobby, `L` options, and Escape menu/cancel. Keyboard and pointer navigation are routed to UI actions, not direct simulation mutations.

## Schema-driven options

`qf-protocol::GametypeOptionDef` provides an option id, label, command, kind and choices. The client:

- draws `Toggle` options inline and sends the schema command with arguments;
- draws `SingleSelect` choices in a paged submenu;
- supports bounded `MultiSelect { count: 2 }` pair menus;
- refreshes markers from server-authoritative `OptionsStatus`, not optimistic local state;
- filters invalid/empty definitions and returns to a safe root page if an option is no longer present.

This supports built-in and custom server-defined options without hard-coding Bomb-specific choices. It is not a general server-authored arbitrary screen/layout language.

## Not ported / not claimed

The Rust client currently has no server browser, matchmaking/account flow, disconnected primary-menu background, update/intro gates, demos browser, full settings wizard or local map/gametype browser. A positional map is a local server launch, not a local simulation mode. See [launch UX](./launch-to-game-ux.md) and [Bomb UX](./bomb-match-ux.md).