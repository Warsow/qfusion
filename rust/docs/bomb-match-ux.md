# Bomb and Defuse match UX flow

This document traces a **Bomb and Defuse match** from team entry through
postmatch. It complements the [launch-to-game UX flow](./launch-to-game-ux.md):
that document ends when a client has joined a server; this one begins when the
active gametype is Bomb and Defuse.

The base C/C++ and AngelScript implementation is the behavioral reference.
The current Rust client implements the same round rules locally but exposes a
smaller UX; the differences are documented in
[Rust client delta](#rust-client-delta).

## Flow at a glance

```mermaid
flowchart TD
    A[Enter Bomb server] --> B[Join Alpha, Beta, or spectate]
    B --> C[Choose loadout]
    C --> D[Warmup]
    D --> E[Ready]
    E --> F[Match countdown]
    F --> G[5 second pre-round]
    G --> H[Round starts]

    H --> I[One attacker carries bomb]
    I --> J{Valid site and ground contact}
    J -- No --> K[Combat, movement, drop or pickup]
    K --> I
    J -- Yes --> L[Automatic placement]
    L --> M{Attacker nearby with line of sight}
    M -- Yes --> N[Arming progress increases]
    M -- No --> O[Arming progress decays]
    N --> P{Four seconds complete}
    O --> M
    P -- No --> M
    P -- Yes --> Q[Bomb armed: 30 second fuse]
    Q --> R{Defuse completes before fuse}
    R -- Yes --> S[Defenders win round]
    R -- No --> T[Bomb explodes: attackers win]

    H --> U{Team eliminated}
    U -- Defenders eliminated --> V[Attackers win round]
    U -- Attackers eliminated before arm --> S
    U -- Attackers eliminated after arm --> Q
    H --> W{Plant time expires}
    W -- Bomb not armed --> S

    S --> X[1.5 second finished state]
    V --> X
    T --> X
    X --> Y[3 second post-round state]
    Y --> Z{Match has a 2-round winner at score limit}
    Z -- No --> G
    Z -- Yes --> AA[Postmatch scoreboard]
```

There are three nested state machines:

1. **Match state**: warmup, countdown, playtime, and postmatch.
2. **Round state**: pre-round, live round, finished, and post-round.
3. **Bomb state**: idle, carried, dropping/dropped, planting/planted, armed,
   defused, and exploding.

The UI should not collapse these into a single "playing" boolean. A client can
be rendering the world while the match is in warmup, rendering a valid match
while the local player is spectating, or showing the round as finished while
the objective's explosion animation is still running.

## 1. Team entry and warmup

In the base client, a newly connected player starts as a spectator and uses the
in-game menu to join:

1. Open the primary/in-game menu with Escape.
2. Select **Join**.
3. Select **Alpha**, **Beta**, or **Any Team** when both team choices are
   available.
4. Wait for replicated team state to confirm the action.

Bomb and Defuse is team-based with no challengers queue and no fixed team-size
limit. The gametype definition exposes `wbomb1`, `wbomb2`, `wbomb4`, and
`wbomb6`, and requests nine bots for the local-game configuration.

During warmup:

- Teams are unlocked and movement is available.
- The player can practice and fire.
- Team changes are allowed without the mid-match confirmation flow.
- Players can open the **Loadouts** page from the in-game menu.
- A player may mark themselves ready. When every occupied team is fully ready,
  the server begins the match countdown.

If a player joins a server waiting for enough participants, the client remains
in warmup-style presentation until both teams have players.

## 2. Loadout and carrier preference

The Bomb script exposes three gametype options:

| Choice | Rule |
|---|---|
| Preferred bomb carrier | Off or On |
| Primary weapons | Exactly two of Rocket Launcher, Lasergun, and Electrobolt |
| Secondary weapon | Exactly one of Plasmagun, Riotgun, Machinegun, Grenadelauncher, or Gunblade |

The default loadout is `RL + EB + PG`. A player also receives Gunblade and 100
armor. Selection is authoritative on the server and reflected in the
scoreboard's loadout column.

Changing the loadout during the pre-round immediately reissues inventory.
Changing it during a live round persists the choice, but the new inventory is
normally not issued until the next respawn/pre-round. The carrier preference is
used when assigning the bomb: if at least one attacker opted in, the carrier
is selected from that group.

The relevant UI is generated from server config strings rather than hard-coded
in QML. This keeps the command names and valid selections owned by the
gametype:

- `InGameGametypeOptionsPage.qml` renders the selectors.
- `GametypeOptionsModel` queues `carrier`, `primary`, or `secondary` commands.
- `bomb/main.as` validates and stores the requested values.

## 3. Match countdown

All players ready triggers `MATCH_STATE_COUNTDOWN`:

- Both teams are locked.
- The HUD labels the match state as **COUNTDOWN**.
- The match clock counts down.
- Shooting is disabled.
- A "get ready" announcer cue plays.

If the countdown loses its required players or is explicitly aborted, the
server returns to warmup. If the countdown completes, the gametype enters
playtime and starts its first pre-round.

## 4. Pre-round

Every round begins with a five-second pre-round:

1. The round role ownership is calculated. Alpha attacks first; Beta defends.
2. The level is reset.
3. Every active player is respawned at a spawn point for their current role.
4. Inventory is restored from the player's selected loadout.
5. Shooting is disabled.
6. Movement is limited to speed 100; jump, dash, and walljump are disabled.
7. One attacker receives the bomb.
8. The ready/countdown announcer begins the round countdown.

Attackers use the map's `team_CTF_betaspawn` locations and defenders use the
`team_CTF_alphaspawn` locations. This is role-based even though the Alpha and
Beta team colors can swap attacker/defender roles later in the match.

At round start, the player receives a role prompt:

- Defenders: "Protect the bomb sites!"
- Attackers: "Destroy the targets!"

The pre-round is the user's last low-pressure opportunity to inspect or alter
the selected loadout for the next live round.

## 5. Live round: before planting

The live round lasts 60 seconds unless the server's Bomb cvars are changed. A
round may end early through elimination.

The bomb carrier is communicated in several ways:

- A bomb backpack is attached to the carrier's model.
- Carrier-related entity effects make the carrier identifiable to the HUD and
  spectator/chase systems.
- The carrier receives an award/message that they have the bomb.
- An announcement names the carrier and the objective.

The carrier can:

- Move to either valid bomb site.
- Issue the gametype `drop bomb` / `drop flag` command to throw the bomb.
- Lose the bomb on death.
- Drop the bomb when changing teams.

A dropped bomb becomes a physical object and can be picked up by an attacking
player. The player who dropped it has a one-second retake delay. A bomb that is
lost outside the playable world awards the round to the defenders.

### Planting is automatic

There is no separate "use", "hold E", or plant button in the base rules. The
objective transitions when the carrier satisfies all of these conditions:

1. The carrier is inside a bomb site's `trigger_capture_area`, or the map's
   fallback indicator proximity/line-of-sight check succeeds.
2. Velocity magnitude is at most 400 units per second.
3. The player is grounded.
4. The ground is sufficiently level.

On a successful transition, the bomb is placed on the floor beneath the
carrier and the carrier loses the backpack. The HUD and world indicators begin
the planting/arming presentation.

This automatic behavior is important for client tutorials and prompts:
describing planting as a held input would misrepresent the authoritative
rules.

## 6. Arming the bomb

After placement, the planted bomb takes a short 300 ms visual transition and
then can be armed. Arming takes four seconds.

Arming progresses when at least one living attacker is:

- within 100 units of the bomb, and
- has line of sight to it.

One or multiple attackers advance the same four-second timer; it does not
accelerate per player. If nobody remains in range, progress decays at the same
rate rather than instantly resetting.

The attacking team sees the bomb objective indicator with:

- the bomb icon,
- the **Planting** status string,
- action animation, and
- progress from 0 to 100.

Once armed:

- the bomb model and light become active,
- the objective marker becomes visible to both teams,
- a global center message identifies the planted site,
- the fuse starts at 30 seconds.

If the live-round clock was nearly expired, arming still changes the decisive
timer from the 60-second round clock to the 30-second bomb fuse.
This is a rules transition, but the base client does not have a separately
refreshed Bomb clock override: `round.as` stops updating the displayed match
clock override once the bomb is armed, so the clock falls back to the global
match clock (often elapsed match time rather than fuse time). The accelerated
bomb beeps and objective state are therefore the reliable base-client urgency
cues. The Rust HUD does publish a dedicated remaining fuse clock.

## 7. Armed objective and defusing

The defenders can win an armed round by standing within the same 100-unit,
line-of-sight radius for seven seconds. Defuse progress:

- advances while at least one eligible defender is present,
- decays while none are present, and
- is displayed as the **Defusing** objective progress to defenders.

The defending HUD and world cues must therefore communicate both urgency and
position:

- the armed bomb model/light and active objective state,
- the site letter,
- objective icons/minimap markers,
- bomb beeps that accelerate as detonation approaches, and
- a hurry-up announcement at 12 seconds remaining.

The first frame on which a completed defuse and the fuse deadline both occur is
handled in favor of the defender because the script checks completed defuse
before detonation.

If the fuse reaches zero:

1. The attackers receive the round.
2. The base bomb blast is applied.
3. The bomb site's mapped explosion targets run, or the script falls back to
   generated explosion points.
4. Visual and audio effects continue during the post-round interval.

## 8. Death and elimination

Bomb and Defuse uses held rounds: normal player death does not immediately
respawn the player.

Consequences while live:

- A dead player remains out until the next pre-round.
- Killing the carrier drops the bomb and awards a visible carrier-frag cue.
- Losing all defenders awards the round to the attackers.
- Losing all attackers awards the round to the defenders only while the bomb
  is not armed.
- Once armed, attacker elimination does not stop the fuse.
- A late defender death cannot cancel a defuse that has already completed.

The "1v1", "1vN", impressive kill, and round-victory awards are generated from
the same elimination tracking and appear in the HUD's message/award feeds.

Spawn protection is three seconds. Friendly fire during that window is
reflected toward the attacker, scaled more harshly in the first third and less
harshly in the final third.

## 9. Round outcomes

### Attackers win when

- Every living defender is eliminated, or
- an armed bomb detonates.

### Defenders win when

- The attacking team is eliminated before the bomb is armed.
- The carrier/team loses the bomb.
- The 60-second plant window expires with no armed bomb.
- Defenders complete the seven-second defuse.

On a round result:

1. The winner's team score increments.
2. A center message says **Offense wins!** or **Defense wins!**
3. Team-specific announcer sounds play.
4. Victory, objective, and clutch-style awards are added.
5. Shooting is disabled.
6. The round remains in `ROUNDSTATE_FINISHED` for 1.5 seconds.
7. A three-second post-round state follows.

The match clock and scoreboard must distinguish a decided round from the next
round's pre-state. The world may still be showing an explosion while the
score already belongs to the winning team.

## 10. Role changes, score limit, and match end

Alpha starts as the attacking team. At the next-round transition, the script
applies its legacy role-swap rule from `round.as`. With the default score limit
of 16, roles do not change for rounds 1-15 and swap before round 16. The
historical script later swaps again at round 31 and then on every subsequent
pre-round because of its `roundCount >= 2 * (scoreLimit - 1)` branch. A parity
implementation should reproduce that behavior deliberately rather than
replacing it with a generic "every N rounds" rule.

The match ends when a team:

- reaches the score limit (16 by default), and
- leads by more than one round.

The extra lead requirement produces win-by-two/overtime behavior rather than
ending at 16-15.

At postmatch:

- Movement/weapon authority is disabled.
- Remaining players become ghosts.
- The match scoreboard is shown automatically.
- The server supplies a postmatch quick menu with "Good game", "Thanks",
  "Yeehaa", "Oops", and "Sorry".
- Chat and final score remain available while the server waits for map
  rotation/exit.

## Presentation contract

The base client should continue to expose the following feedback:

| Information | Normal presentation |
|---|---|
| Team score and alive status | Top team score elements |
| Match/round time | Match clock |
| Current global phase | Warmup/countdown/overtime label; round/objective announcers |
| Role | Center prompt, announcer, team/world context |
| Carrier | Backpack, carrier marker, minimap/objective cues |
| Site A/B | World indicator, minimap icon, and planted-site message |
| Arming/defusing | Bomb objective indicator, action animation, and progress bar |
| Bomb urgency | Active clock, model/light, increasingly frequent beeps, hurry-up audio |
| Elimination/frag | Kill feed, team status, 1vN and award messages |
| Round outcome | Score update, team announcement, center message |
| Match outcome | Forced scoreboard and postmatch quick menu |

The base HUD receives authoritative objective indicator state from the
gametype through `STAT_INDICATOR_*` values. It must not infer plant/defuse
progress from camera proximity or local timers.

## Input ownership during a match

Bomb-specific player actions are split between CGame controls, QML menu actions,
and authoritative commands:

- **Movement/fire/weapon selection**: normal gameplay input only while the
  match state and UI ownership allow it.
- **Join/team/spectate**: QML menu queues `join`, `join alpha`, `join beta`, or
  `spec`.
- **Ready/not ready**: QML menu and ready action request during warmup.
- **Loadout**: QML options page queues `primary`, `secondary`, and `carrier`.
- **Drop bomb**: queues the Bomb command with a bomb/flag argument.
- **Plant/arm/defuse**: proximity-derived server state; no local action command.
- **Scoreboard**: temporary HUD overlay; it does not pause the match.
- **Escape/menu**: captures gameplay input and clears held states while the
  overlay is active.

## UX invariants to preserve

1. **Do not make plant/defuse a local held action.** The server owns spatial
   eligibility and progress.
2. **Keep role separate from team color.** Alpha attacks first, but the
   attacker/defender assignment can change.
3. **Show the objective state, not only the bomb icon.** Carried, dropped,
   planting, armed, defused, and exploded are materially different.
4. **Make the decisive timer explicit at arming.** The round timeout no longer
   controls the outcome after the bomb is armed; the UI must not imply that it
   still does. The Rust HUD switches to the fuse, while the base match clock
   currently stops refreshing its override.
5. **Do not respawn a dead player during the round.** The next pre-round is the
   normal spawn boundary.
6. **Attacker elimination is not a win condition after arming.** The bomb must
   still be defused or allowed to explode.
7. **Treat round completion and match completion separately.** A team can win
   a round while the match immediately continues to post-round and role/squad
   preparation.
8. **Confirm loadout persistence separately from inventory application.** A
   live-round choice may be accepted for next round without changing current
   weapons.

## Rust client delta

`qf-client` has a unified local implementation backed by `GameHost` and
`LocalGameSession`, not separate one-off Bomb and Freeplay clients:

- [`bomb.rhai`](../qf-game/scripts/gametypes/bomb.rhai) provides Bomb and
  Defuse round rules; [`freeplay.rhai`](../qf-game/scripts/gametypes/freeplay.rhai)
  provides team-based Freeplay. Both use the same `GameHost` session path, and
  `--gametype bomb|freeplay` selects the script (`--freeplay` is a shorthand).
- Freeplay gives all weapons and infinite ammo, is team-based, respawns players
  instantly, preserves map pickups, disables self-damage while retaining
  knockback, and disables friendly fire.
- Launching without `--team` adds the local player as authoritative
  `Team::Spectator`. The rendered world remains visible while the state-aware
  in-game lobby menu is open. Spectator lobby actions are `Join`, team choices
  (`Alpha`, `Beta`, or `Any Team`), and `Spectate`; team/ready players see
  `Ready` / `Not Ready`, `Loadout`, `Switch Team`, and `Spectate`.
- `--team alpha|beta` is optional and auto-joins that team: into Bomb warmup or
  directly into Freeplay active play. `Alpha`, `Beta`, `Any Team`, and
  `Spectate` menu choices update the authoritative roster/team state.
- Spectator mode is a first-class team state, replacing local-only noclip. A
  spectator drops a carried bomb and updates Bomb elimination checks on team
  change. It can free-fly with WASD plus `Space`/`C` or `R`/`F`, and can use
  Chasecam. Left-click cycles living players; right-click toggles Chasecam and
  Free-Fly. HUD state reports `PMOVE_TYPE_SPECTATOR`,
  `PMOVE_TYPE_CHASECAM`, and `chasing`; the configured `spec_hud` (or the
  regular HUD fallback) provides the spectator presentation.

### Bomb warmup and lobby behavior

1. Bomb starts in `"warmup"` with free movement and practice firing. Warmup
   deaths, suicides, and loadout changes re-spawn or re-issue the player
   immediately.
2. `Ready` / `Not Ready` is authoritative. The optional `--enemy` dummy is
   auto-ready, so the local player can trigger the 5-second countdown by
   becoming ready; `Not Ready` during the countdown aborts back to warmup.
3. The loadout menu includes Primary, Secondary, and `Preferred Carrier`
   (`carrier on/off`). Selecting a supported loadout in warmup/pre-round
   reissues it immediately.
4. Firing is phase-gated through authoritative `can_shoot`: it is disabled
   during countdown, pre-round, finished/post-round, postmatch, and while
   spectating. It is enabled for warmup practice and active live rounds.
5. The fallback HUD pre-round label uses the one-based round directly:
   `ROUND <round> - GET READY`.

### Current HUD and presentation

The authoritative scripts publish match/round state, clocks, scores, role and
alive state, health/armor, bomb and plant/defuse state, and per-player
spectator/loadout/readiness data. `HudController` maps those values into Warsow
HUD environments and fallback Bomb/Freeplay drawing supplies local presentation
when a scripted HUD is unavailable.

Round/objective events update kill feeds, announcements, explosions, and audio.
For Bomb, the script emits round/match outcomes and bomb carrier, plant, arm,
defuse, and explosion events.

### Important parity gaps

- **No remote server browser, update, or intro flow:** `qf-client` remains a
  local launch path. There is no network session, connection/loading screen,
  remote server discovery, or base update/intro gate.
- **Bot population is not implemented:** `--enemy` is an ordinary player slot
  with neutral input, normal movement/collision/knockback, and no AI controller;
  it does not navigate or fire by itself.
- **Carrier presentation is incomplete:** there is no Rust player backpack
  model and authoritative snapshots do not include a player-list
  `is_carrier` flag.
- **Postmatch stays on the map:** the process remains in postmatch until the
  player pauses or quits; it does not return to a lobby or score presentation.
- **Announcement coverage is smaller:** some countdown, hurry-up, carrier,
  and award strings from the base client are not mirrored as distinct client
  announcements.
- **No base QML flow:** immediate-mode Pause, lobby/team/loadout, and HUD
  menus intentionally replace the base C/C++ QML navigation.

These are the remaining differences between the Rust local implementation and
the base match UX. The `ClientSession`/`SessionSnapshot` seam already exposes
local and network-ready match, roster, HUD, input, and lobby state; the outer
network/boot state machine remains future work.
## Reference implementation map

### Base client

- [`bomb.gtd`](../../source/server/game/progs/gametypes/bomb.gtd) - title, maps,
  team/round flags, and bot configuration.
- [`bomb.gt`](../../source/server/game/progs/gametypes/bomb.gt) - script
  composition.
- [`main.as`](../../source/server/game/progs/gametypes/bomb/main.as) - gametype
  options, commands, HUD config strings, warmup/countdown hooks, and scoring.
- [`player.as`](../../source/server/game/progs/gametypes/bomb/player.as) -
  loadouts, carrier preference, spawns, and per-player state.
- [`round.as`](../../source/server/game/progs/gametypes/bomb/round.as) - pre/live/
  finished/post round states, outcomes, timers, and role swaps.
- [`bomb.as`](../../source/server/game/progs/gametypes/bomb/bomb.as) - carrier,
  drop, plant, arm, defuse, explosion, and objective progress.
- [`site.as`](../../source/server/game/progs/gametypes/bomb/site.as) - site
  discovery, trigger entry, world indicators, and explosion targets.
- [`PrimaryMenu.qml`](../../source/client/ui/PrimaryMenu.qml) - team, ready,
  spectate, and loadout entry points.
- [`InGameGametypeOptionsPage.qml`](../../source/client/ui/InGameGametypeOptionsPage.qml)
  - loadout selection UI.
- [`HudObjectiveStatus.qml`](../../source/client/ui/HudObjectiveStatus.qml) -
  objective icon/action/progress display.

### Rust port

- [`bomb.rhai`](../qf-game/scripts/gametypes/bomb.rhai) - complete local
  Bomb match, round, bomb, warmup/readiness, and HUD state machine.
- [`freeplay.rhai`](../qf-game/scripts/gametypes/freeplay.rhai) - team
  Freeplay spawning, weapons/ammo, damage/team rules, and instant respawns.
- [`GameHost`](../qf-game/src/host/mod.rs) and
  [`LocalGameSession`](../qf-client/src/session/local.rs) - unified
  authoritative host/session integration for both gametypes.
- [`ActiveSession::Local`](../qf-client/src/session/active.rs) - client/session
  integration, event-to-presentation mapping, spectator, team, and loadout commands.
- [`BombHud`](../qf-client/src/session/types.rs) - ECS Bomb/freeplay state to client
  HUD conversion and text formatting.
- [`HudController`](../qf-client/src/hud/mod.rs) - mapping Bomb state into
  legacy Warsow HUD scripts and fallback Bomb/Freeplay drawing.
- [`loadout.rs`](../qf-client/src/ui/loadout.rs) - Primary, Secondary,
  and Preferred Carrier lobby/loadout menu options.
- [`menu.rs`](../qf-client/src/ui/menu.rs) - state-aware lobby, team,
  ready, loadout, HUD, and spectator menu presentation.
- [`hud/mod.rs`](../qf-client/src/hud/mod.rs) - spectator/chase `HudEnv`
  population, `spec_hud` lookup, and fallback HUD selection.