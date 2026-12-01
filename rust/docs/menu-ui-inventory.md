# Menu and UI surface inventory

This document inventories the user-facing menus in the base C/C++ Qfusion
client and explains how the Rust client should grow toward that behavior. It
complements the [launch-to-game UX flow](./launch-to-game-ux.md) and the
[Bomb and Defuse match UX flow](./bomb-match-ux.md).

The base client is the behavioral reference:

- [`MenuRootItem.qml`](../../source/client/ui/MenuRootItem.qml) selects the
  top-level menu surface.
- [`PrimaryMenu.qml`](../../source/client/ui/PrimaryMenu.qml) owns the main-menu
  and in-game navigation stacks.
- [`uisystem.cpp`](../../source/client/ui/uisystem.cpp) supplies replicated data,
  owns top-level visibility, handles input, and translates UI intent into
  client commands.
- Individual pages under
  [`source/client/ui/`](../../source/client/ui/) define the controls and nested
  flows.

"Menu" in this inventory includes modal or input-capturing overlays such as
scoreboard, chat, connection errors, and confirmation cards. Reusable controls
such as combo boxes and color pickers are not counted as standalone menus.

## 1. Base-client UI layers

```mermaid
flowchart TD
    ROOT[MenuRootItem]
    ROOT --> UPDATE[Update]
    ROOT --> INTRO[Intro / conduct]
    ROOT --> PRIMARY[PrimaryMenu]
    ROOT --> CONNECT[Connection / error]
    ROOT --> SCORE[Scoreboard]
    ROOT --> DEMO[Demo playback controls]

    PRIMARY --> MAIN[Main-menu stack]
    PRIMARY --> INGAME[In-game stack]
    MAIN --> ONLINE[Play online]
    MAIN --> LOCAL[Local game]
    MAIN --> DEMOS[Demos]
    MAIN --> SETTINGS[Settings]
    MAIN --> QUIT[Quit confirmation]

    INGAME --> GENERAL[General actions]
    INGAME --> VOTES[Callvotes]
    INGAME --> CHAT[Chat]
    INGAME --> OPTIONS[Gametype options]
    INGAME --> TEAM[Join / switch / queue / spectate]

    HUD[HUD sandbox] --> HUDCHAT[Compact chat input]
    HUD --> REQUESTS[Action requests]
```

The native `QtUISystem` has five mutually selected top-level masks:
`UpdateScreen`, `IntroScreen`, `PrimaryMenu`, `ConnectionScreen`, and
`DemoPlaybackMenu`. The scoreboard and HUD-owned surfaces use separate state so
they can be layered with, or replace, ordinary menu content.

There are two stacks inside `PrimaryMenu`:

- `mainMenuStackView` contains the Play Online, Local Game, Demos, Settings,
  and Quit pages.
- `inGameMenuStackView` contains the connected-client General page and all of
  its nested action, confirmation, waiting, and failure pages.

Selecting a main-menu tab clears the in-game stack. Escape pops a nested page,
collapses the main page, or closes the connected menu, depending on the active
stack depth.

## 2. Launch and session-level surfaces

| Surface | Entry and visibility | Contents and exit paths |
|---|---|---|
| Update | Shown first when update checking reports a newer version. | Skip continues to intro; Download opens the project URL and quits. See [`UpdateScreen.qml`](../../source/client/ui/UpdateScreen.qml). |
| Intro / conduct | Shown after the update gate on a normal disconnected launch. | Agree continues; Disagree quits. Explicit `connect`/`map` commands bypass both startup gates. See [`IntroScreen.qml`](../../source/client/ui/IntroScreen.qml). |
| Disconnected primary menu | Default after the startup gates. | Play Online, Local Game, Demos, Settings, and Quit. The background map and menu music remain active. |
| Connection / loading | Selected for client states from connection through loading. | Loading logo by default. A dropped-connection state replaces it with an error dialog. |
| Connection error dialog | Driven by the native reconnect policy. | No-reconnect: OK. User choice: Go Back or Retry. Password retry: password field plus Retry. Escape clears the reaction and disconnects. See [`ConnectionScreen.qml`](../../source/client/ui/ConnectionScreen.qml). |
| Connected primary menu | Selected when an ordinary session becomes active. | Main-menu tabs plus an in-game action stack. A connected session remains underneath the overlay. |
| Scoreboard | Requested independently of the primary-menu mask; automatic during postmatch. | Player list, team tables, challengers, spectators, and statistics. Layout changes among mixed, side-by-side, and column views. See [`ScoreboardScreen.qml`](../../source/client/ui/ScoreboardScreen.qml). |
| Demo playback overlay | Active while a demo is playing. | Draggable metadata/control panel with seek, pause, and stop. Unlike the other modal surfaces, the demo overlay does not capture all gameplay input. See [`DemoPlaybackMenu.qml`](../../source/client/ui/DemoPlaybackMenu.qml). |

The connection screen intentionally has little progress detail: handshake,
downloads, map loading, and CGame initialization share one loading
presentation. A port may add progress, but it should not let a valid socket
short-circuit the transition to an authoritative, renderable game view.

## 3. Main-menu stack

### 3.1 Play Online

[`PlayOnlinePage.qml`](../../source/client/ui/PlayOnlinePage.qml) owns:

- asynchronous server discovery with a "Discovering servers" state;
- Show Full and Show Empty filters;
- server cards containing address, map, gametype, player counts, time, scores,
  teams, players, and spectators;
- an address action that queues `connect <address>`;
- a No Servers state that switches to the local-game wizard through
  Play Offline.

There is no general-purpose, editable address dialog in the current QML page.

### 3.2 Local Game

[`LocalGamePage.qml`](../../source/client/ui/LocalGamePage.qml) is a three-step
wizard:

1. Select a gametype from `.gtd` definitions that have installed maps.
2. Select a map and inspect its video, title, name, and suggested player count.
3. Set Instagib, LAN/public visibility, bot count, and bot skill.

Start queues a local `map` command after setting the gametype/server cvars. Local
and remote play then converge on the same connection and asset-loading path.

### 3.3 Demos

[`DemosPage.qml`](../../source/client/ui/DemosPage.qml) owns:

- a query field over the demo catalog;
- list columns for name, server, map, gametype, and timestamp;
- a selected-demo detail pane with map image and tags;
- Play, which hands the selected filename to the demo player.

The selected page can be cleared with Escape without leaving Demos.

### 3.4 Settings

[`SettingsPage.qml`](../../source/client/ui/SettingsPage.qml) has seven tabs. A
shared pending-cvar bar offers Revert and Accept, while page navigation is
locked until pending changes are resolved.

| Settings tab | Included controls |
|---|---|
| Player | Nickname, clan, player model, color, and fullbright skin. |
| Teams | Force-own-team-to-Alpha display preference and separate Alpha, Players, and Beta model/color settings. |
| Graphics | Resolution, FPS cap, fullscreen, vertical sync, dynamic lighting, particles, detail textures, explosion wave/smoke, flat world rendering, and flat wall/floor colors. |
| Sound | Master/music and category volumes, environment effects, HRTF, background playback, chat beep, and heavy explosion variants. |
| Mouse | Sensitivity, smoothing, regular/strong crosshair selection, color, size, and optional per-weapon crosshair settings. |
| Keyboard | Visual key/command binding, two-way bind selection, multi-bind control, and cancellation with Escape. |
| HUD | FOV/zoom, regular and miniview HUD selection, counters and feed visibility, player/team information visibility, and the HUD editor entry point. |

The HUD tab's editor is a second four-step stack:

1. choose Primary or Miniview HUD flavor;
2. select an existing HUD file;
3. arrange/edit the live layout;
4. save to the source file or a new name, with explicit overwrite permission.

The editor is not just a menu theme: it modifies HUD model geometry and
persists a layout file. See
[`HudSettings.qml`](../../source/client/ui/HudSettings.qml) and
[`HudEditorWizard.qml`](../../source/client/ui/HudEditorWizard.qml).

### 3.5 Quit and disconnect

The upper-right tab is Quit while disconnected and Disconnect while connected.

- Disconnected Quit opens [`QuitPage.qml`](../../source/client/ui/QuitPage.qml),
  a modal confirmation that quits or returns to the previous page.
- Connected spectators and warmup players disconnect immediately.
- Active players receive the in-game Disconnect confirmation.

## 4. In-game stack

The connected General page is the root of
`inGameMenuStackView`. Its buttons are state-dependent; absent or unavailable
actions are not merely disabled decorations, they are removed from the flow.

| Route | Nested flow and behavior |
|---|---|
| Callvotes | Select group, select vote, then provide no argument, boolean, number, minutes, player, option-list, or map-list argument. The final screen emits a regular vote or operator call and closes the menu. See [`InGameCallvotesPage.qml`](../../source/client/ui/InGameCallvotesPage.qml). |
| Chat | Switch between common and team history when team chat exists. The text entry supports a 200-character message and sends on Enter. See [`InGameChatPage.qml`](../../source/client/ui/InGameChatPage.qml). |
| Gametype options | Rendered from server-provided option config strings rather than QML-specific entries. Bomb uses it for carrier preference and loadout. See [`InGameGametypeOptionsPage.qml`](../../source/client/ui/InGameGametypeOptionsPage.qml). |
| Ready | Toggles ready/not ready and closes the menu. Availability comes from match/roster state. |
| Join | Joins directly for a single roster, or opens Alpha / Any Team / Beta selection when both teams are available. |
| Switch team | Chooses the only available team immediately in warmup; otherwise shows a confirmation before an asynchronous switch. |
| Challengers queue | Enters or leaves the queue and waits for an authoritative status change. Bomb disables the challengers queue. |
| Spectate | Immediate in warmup, otherwise confirmed. |
| Disconnect | Confirmation followed by a client disconnect. |

The join, switch, and queue paths can show a waiting spinner, retry their
commands briefly, and end in an OK/auto-dismiss failure card if replicated
state does not confirm the request.

The in-game menu also exposes the four main tabs, so a connected player can
open Settings or browse servers, local games, and demos without changing the
underlying session state until an action explicitly disconnects or connects
elsewhere.

## 5. HUD-owned input surfaces

These are not pages in the primary-menu stacks, but a menu port must reserve
input ownership for them.

| Surface | Behavior |
|---|---|
| Compact chat popup | Toggled during gameplay; common or team mode; text entry and recent messages. See [`HudChat.qml`](../../source/client/ui/HudChat.qml). |
| Action requests | Timed title/description cards with one of several numeric actions. Input is accepted before normal CGame commands when no QML window owns focus. See [`ActionRequestArea.qml`](../../source/client/ui/ActionRequestArea.qml). |
| Console | Native engine UI, not QML. Console keyboard focus is checked before gameplay bindings. |
| Settings popups | Color picker and option popups are temporary controls inside a page, but they must preserve the parent page's focus and Escape behavior. |

Holding Tab for scoreboard does not mutate game state or pause simulation.
Opening a modal menu, chat popup, or console clears or stops gameplay bindings
while that surface owns input.

## 6. Server-authored gametype menus

The AngelScript gametypes can describe a quick menu as label/command pairs:

| Gametype | Quick-menu intent |
|---|---|
| Generic postmatch | Good game, Thanks, Yeehaa, Oops, and Sorry voice commands. Defined in [`quickmenu.as`](../../source/server/game/progs/gametypes/generic/quickmenu.as). |
| Team Deathmatch | Team voice shortcuts for quad/powerup, backup, weapon, health, armor, offense, and defense state. Defined in [`tdm.as`](../../source/server/game/progs/gametypes/tdm.as). |
| CTF | Attack, defend, secured, quad/powerup, offense, and defense voice commands. Defined in [`ctf_main.as`](../../source/server/game/progs/gametypes/ctf/ctf_main.as). |
| Race | State-dependent Restart, practice-mode, noclip, save/load/clear-position entries. Defined across [`race_main.as`](../../source/server/game/progs/gametypes/race/race_main.as) and [`race_player.as`](../../source/server/game/progs/gametypes/race/race_player.as). |
| Bomb and Defuse | No Bomb-specific active quick menu is defined. [`main.as`](../../source/server/game/progs/gametypes/bomb/main.as) clears the slot when the client ghosts; the generic postmatch menu is still selected by the [common match-state code](../../source/server/game/progs/gametypes/generic/matchstates.as). |

This path is only partially wired in the current tree. The server setter writes
`Client::quickMenuItems`, but no later reader or serialization step appears in
`source/`. The native client exposes `cls.quickmenu`, yet no current QML page or
current C++ reader consumes the stored label/command string.

The Rust HUD parser recognizes `QUICKMENU` and `touchquickmenu` for old HUD
scripts, but `HudEnv::quick_menu` defaults to false and the runtime treats
`TouchQuickMenu` as unsupported/no-op. The port should not claim quick-menu
parity until the data path is specified end to end.

## 7. Bomb menu contract

Bomb's [`main.as`](../../source/server/game/progs/gametypes/bomb/main.as) defines
the gametype-options schema and the [`player.as`](../../source/server/game/progs/gametypes/bomb/player.as)
server-side validation:

| Option | Protocol value | Selection command |
|---|---|---|
| Preferred bomb carrier | `0` Off or `1` On | `carrier <0\|1>` |
| Primary pair | Bit mask: RL `1`, LG `2`, EB `4`; exactly two bits | `primary <mask>` |
| Secondary weapon | Index `0` PG, `1` RG, `2` MG, `3` GL, `4` GB | `secondary <index>` |

The client UI is expected to:

1. parse `CS_GAMETYPE_OPTIONS` definitions, including labels, icons,
   selection limit, and command name;
2. send `requestoptionsstatus`;
3. consume the quoted `optionsstatus` response;
4. hide options represented by negative status values;
5. queue the associated command only for a valid selection;
6. update the visible selection when the server confirms it.

[`GametypeOptionsModel`](../../source/client/ui/gametypeoptionsmodel.cpp) is the
base-client parser, availability filter, current-value store, and command
emitter. A Rust port should preserve that split between server schema and
client rendering even if it does not reproduce the Qt model API.

In the base Bomb script, the primary and secondary options are omitted under
Instagib. Selection persists for later rounds; inventory is reissued immediately
only in the pre-round path.

The current Rust [`loadout.rs`](../qf-client/src/ui/loadout.rs) hard-codes
the primary pair and secondary weapon menus and does not expose carrier
preference. That is adequate for the local standalone slice, but a network
port must use the generic option schema instead of permanently embedding the
Bomb weapons into the menu shell.

## 8. Current Rust-client coverage

The Rust client currently uses immediate-mode menu drawing:

- [`UiManager`](../qf-client/src/ui/mod.rs) owns one `Menu` and at most
  one `HudEditor`.
- [`Menu`](../qf-client/src/ui/menu.rs) owns a label/action list,
  selection, keyboard/click hit testing, and `Canvas` drawing.
- [`ClientCommand`](../qf-client/src/command.rs) is the boundary from
  menu/editor input back to `App`.
- `App::process_commands` applies menu commands at frame boundaries.

The implemented modal surfaces are:

| Rust surface | Current behavior |
|---|---|
| Pause | Resume, simplified HUD Settings, legacy layout editor, and Quit. |
| HUD Settings | HUD preset, speed mode, FPS, minimap, pressed keys, strafe HUD, item timers, and crosshair style/color. |
| Legacy HUD editor | Drag, toggle, scale, color, reset, and save/cancel for six Rust HUD elements. |
| Team | Alpha, Beta, and Spectate, applied to the local session immediately. |
| Bomb loadout | Primary and secondary selectors, applied to the local session immediately. |

The following base-client surfaces do not exist in the Rust client yet:

- update and intro gates;
- disconnected primary-menu shell;
- online server browser and direct remote connect;
- local-game gametype/map/rules wizard;
- demos catalog, demo selection, and playback controls;
- connection/loading and reconnect/password presentation;
- the seven full Settings tabs;
- connected General menu and state-gated join/ready/team/queue/spectate flows;
- callvotes and chat;
- dynamic gametype-options discovery and authoritative status updates;
- scoreboard, action-request, and compact chat input surfaces;
- server-authored quick menus.

The Rust HUD receives a `scoreboard` boolean for script compatibility, but
that boolean does not implement the QML scoreboard screen or its replicated
models.

## 9. How the port should adjust

### 9.1 Add an outer client phase before adding more visual menus

The existing `ActiveSession` abstraction covers simulation after a world and
local session exist. It does not cover the base launch journey. A future port
needs an outer phase such as:

```text
Boot -> FrontEnd -> MatchSelection -> Connecting/Loading
     -> AuthoritativeActive -> DemoPlayback
     \-> Exit
```

Within `FrontEnd` and `AuthoritativeActive`, a typed route/stack can own the
currently selected page. A `ClientPhase` and a `UiRoute` are separate state:
the client can still be authoritative and active while the UI route is
Settings, Team, Callvote, or Scoreboard.

This separation is more important than copying QML syntax into another GUI
framework.

### 9.2 Replace the single `Menu` as the only router

`Menu::new(title, Vec<MenuItem>)` is sufficient for short action lists. It is
not sufficient for the complete menu system, which also needs:

- nested push/pop/replace navigation;
- text entry, scrolling, grids, lists, and tabs;
- pending and authoritative values;
- async scanning/connecting/waiting states;
- transient dialogs and failures;
- independent scoreboard, chat, action-request, and console ownership.

The port can retain immediate-mode drawing, but `UiManager` should become a
router/coordinator over screen-specific view state. Generic button/list drawing
can remain shared.

### 9.3 Keep presentation read-only and commands authoritative

QML and the Rust immediate-mode views read snapshots. User actions should emit
typed commands and wait for state confirmation. In particular:

- server browsing emits a connect request, not an assumed active session;
- join/team/queue/ready actions wait for replicated roster state;
- settings apply through a transaction or explicit rollback model;
- gametype options wait for `optionsstatus`;
- callvotes and chat send protocol commands without fabricating success;
- demo and local-server launch converge on normal loading/session setup.

This preserves the existing `ClientCommand -> CommandQueue -> App` seam and
prevents the UI from becoming a second source of gameplay truth.

For the local standalone Rust session, direct application is a valid adapter.
When `NetworkSession` is added, the same UI actions should be translated into
network requests rather than mutating local rules.

### 9.4 Add narrow model seams for pages

Each broad menu area needs a stable read model instead of depending directly on
renderer, socket, cvar, or script internals:

| UI area | Read model / data seam |
|---|---|
| Online | asynchronous server list, filters, discovery status, server metadata |
| Local | gametype definitions, map catalog, videos/images, rules and bot configuration |
| Demos | async catalog/query state and demo-player metadata/progress |
| Settings | registered setting descriptors, staged values, apply/restart requirements, rollback |
| Connection | phase/progress, failure policy, title/message, optional password |
| In-game | roster, legal actions, team state, readiness, queue status, chat, callvotes |
| Gametype options | definitions, current authoritative values, allowed rows, selection command |
| Scoreboard | schema, rows, spectators/challengers, postmatch state, POV statistics |

These models should remain consumable in tests without a window or GPU.

### 9.5 Make Bomb options generic but preserve the local adapter

The network-compatible Bomb menu should:

- parse all option definitions and show the server-supplied title;
- include preferred-carrier preference as well as primary/secondary;
- accept negative status values as "not currently allowed";
- validate `ExactlyNOfList` values before sending;
- issue `carrier`, `primary`, and `secondary` commands;
- retain pending selection only until an authoritative `optionsstatus` reply;
- omit primary/secondary in Instagib exactly as the Bomb script does.

The standalone Rust session can implement the same data model locally. It
should not expose different labels or selection rules merely because no
network is present.

### 9.6 Define quick menus only when the wire path exists

A compatible quick menu should be a typed list:

```text
QuickMenuItem { label, action-command, enabled }
```

The server-side source currently stores quoted label/command text. A port
should either preserve and strictly parse that format or replace it with a
typed reliable event in the new protocol. It must also define lifecycle
behavior: clear on team/match transitions, refresh on state changes, and
select a new postmatch list when play ends.

Do not silently map Bomb's loadout menu onto the legacy quick menu. They are
different mechanisms: Bomb loadouts are dynamic gametype options; quick menus
are mode-defined shortcuts.

### 9.7 Preserve input ownership and Escape behavior

Every phase and overlay needs an explicit input context. At minimum:

| Context | Gameplay input | Menu/demo behavior |
|---|---|---|
| Modal menu | blocked; held states cleared | keyboard and mouse owned by the route stack |
| Connection dialog | blocked | text input and retry/back actions own focus |
| Chat | movement/fire blocked while text is active | Escape closes chat |
| Scoreboard | gameplay remains live unless another modal blocks it | hold/release controls only the overlay |
| Demo controls | controls overlay do not consume every game/demo command | seek/pause/stop remain available |
| HUD editor | gameplay blocked | editor key/pointer state owns input |

Escape should consistently mean:

1. cancel current text/editor/popup state;
2. pop the current nested page;
3. close the in-game menu back to play;
4. disconnect while connecting;
5. use the active top-level exit policy when nothing else handles it.

The base client clears held input when a modal menu becomes active. The Rust
port already releases the cursor for menu/editor contexts, but this invariant
must cover future text entry, chat, console, reconnect, and nested screens too.

## 10. Suggested migration order

1. **UI router and input ownership**: typed phases, routes, nested back stack,
   transient dialogs, and held-input clearing.
2. **Authoritative in-game parity**: state-gated General page, team/ready/
   spectate flows, generic gametype options including Bomb carrier preference,
   and a real scoreboard.
3. **Session shell parity**: connection/loading, password/reconnect errors, and
   demo playback.
4. **Frontend parity**: server browser, local-game wizard, demo browser, and
   update/intro gating.
5. **Settings and editors**: migrate current Rust HUD controls into the wider
   settings registry, then add player, graphics, sound, mouse, keyboard, and
   team models.
6. **Legacy quick menus**: add only after the server/client protocol and
   command lifecycle are fixed.

Callvote and chat can be developed alongside the authoritative in-game work;
they are protocol features as much as presentation pages.

## 11. Parity acceptance checklist

A menu port should be considered complete for a surface when:

- it appears from the same authoritative client/game state;
- all keyboard, Escape, pointer, and focus transitions are testable without a
  live GPU;
- each visible action maps to one typed command;
- unavailable actions are hidden or explicitly rejected;
- pending actions cannot be mistaken for confirmed replicated state;
- successful and failed async transitions both leave the UI recoverable;
- held movement/fire state cannot leak through or remain stuck after exit;
- menu state is cleared or reconstructed correctly after disconnect,
  reconnect, map change, team change, and postmatch;
- the Bomb dynamic option schema round-trips carrier, primary, and secondary
  values through a simulated authoritative session;
- visual-only menus do not create new gameplay authority.
