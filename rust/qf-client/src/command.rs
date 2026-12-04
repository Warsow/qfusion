//! Queueable client commands and input-context identifiers.
//!
//! Input and UI code produce [`crate::command::ClientCommand`] values rather than mutating the simulation or
//! window directly.  [`crate::command::CommandQueue`] preserves FIFO order for a frame boundary, and the
//! application command handler in [`crate::app_commands`] applies them to the session, window,
//! HUD, recording, or UI.
//!
//! # Example
//!
//! ```
//! use qf_client::command::{ClientCommand, CommandQueue};
//!
//! let mut queue = CommandQueue::default();
//! queue.push(ClientCommand::OpenTeamMenu);
//! queue.extend([ClientCommand::SetTeam(qf_client::command::TeamChoice::Beta)]);
//! let commands: Vec<_> = queue.drain().collect();
//! assert_eq!(commands, [
//!     ClientCommand::OpenTeamMenu,
//!     ClientCommand::SetTeam(qf_client::command::TeamChoice::Beta),
//! ]);
//! ```

/// The input-routing mode currently controlling keyboard and gameplay input.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum InputContext {
    /// Gameplay movement, weapon, and character-keybind handling is active.
    Game,
    /// A menu owns keyboard navigation and character-key global shortcuts are limited.
    Menu,
    /// The legacy HUD layout editor owns keyboard editing.
    HudEditor,
    /// A console context reserved by the input-routing API.
    Console,
}

/// Team choices emitted by team and spectating UI commands.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum TeamChoice {
    /// Join the Alpha team.
    Alpha,
    /// Join the Beta team.
    Beta,
    /// Let the session assign or retain an available team.
    AnyTeam,
    /// Switch to spectator state.
    Spectator,
}

/// Identifiers for the generic options menu and its schema-defined submenus.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum LoadoutMenuId {
    /// Top-level options menu.
    Loadout,
    /// Paged submenu for one server-defined option, identified by its owned schema id.
    Option { id: String, page: usize },
}

/// An action to apply to the client, session, HUD, or window.
#[derive(Clone, Debug, PartialEq)]
pub enum ClientCommand {
    /// Close UI state and restore mouse grabbing for gameplay.
    ResumeGame,
    /// Request event-loop exit.
    Quit,
    /// Open the lobby/in-game menu for the current session state.
    OpenPauseMenu,
    /// Return from a submenu or settings screen to the in-game menu.
    BackToPause,
    /// Open HUD settings.
    OpenHudSettings,
    /// Open the legacy movable HUD layout editor.
    OpenHudEditor,
    /// Open the team-selection menu.
    OpenTeamMenu,
    /// Open the identified schema-driven options page.
    OpenLoadoutMenu(LoadoutMenuId),
    /// Advance to the next available HUD preset.
    CycleHudPreset,
    /// Cycle the speed-display mode.
    CycleSpeedMode,
    /// Toggle the FPS display.
    ToggleHudFps,
    /// Toggle the minimap.
    ToggleHudMinimap,
    /// Toggle the pressed-key HUD.
    ToggleHudKeys,
    /// Toggle the strafe HUD.
    ToggleHudStrafe,
    /// Toggle item timers.
    ToggleHudTimers,
    /// Advance to the next crosshair style.
    CycleCrosshairStyle,
    /// Advance to the next crosshair color.
    CycleCrosshairColor,
    /// Toggle borderless fullscreen.
    ToggleFullscreen,
    /// Set and report mouse sensitivity to this positive value.
    AdjustSensitivity(f32),
    /// Set the horizontal camera FOV in degrees.
    SetFov(f32),
    /// Initialize or play the test menu sound.
    PlayTestSound,
    /// Start or stop movement recording.
    ToggleRecording,
    /// Change team or spectator choice.
    SetTeam(TeamChoice),
    /// Toggle ready state in modes that support lobby readiness.
    ToggleReady,
    /// Cycle the spectator chase target.
    SpectateCycleTarget,
    /// Toggle spectator view mode.
    SpectateToggleMode,
    /// Request a server-defined option update; the UI is refreshed only from authoritative values.
    SetOption {
        /// Server-declared option command.
        command: String,
        /// Arguments encoded for the server option command.
        args: String,
    },
    /// Refresh an open options menu while waiting briefly for an authoritative status update.
    RefreshOptionsMenu {
        /// Option command whose authoritative value is being awaited.
        command: String,
        /// Requested value; this is never displayed optimistically.
        args: String,
        /// Remaining redraws before polling stops.
        remaining: u8,
    },
    /// Forward a free-form named command and argument string to the simulation.
    GameCommand {
        /// Game-command name.
        name: String,
        /// Game-command argument text.
        args: String,
    },
}

/// FIFO queue for commands emitted during event handling.
#[derive(Default)]
pub struct CommandQueue {
    commands: Vec<ClientCommand>,
}

impl CommandQueue {
    /// Append one command to the end of the queue.
    pub fn push(&mut self, command: ClientCommand) {
        self.commands.push(command);
    }

    /// Append commands from an iterator in iteration order.
    pub fn extend(&mut self, commands: impl IntoIterator<Item = ClientCommand>) {
        self.commands.extend(commands);
    }

    /// Drain commands in FIFO order, clearing the queue.
    ///
    /// The returned `Drain` borrow ends when it is dropped or exhausted.  Because the queue
    /// is no longer internally reordered, commands are yielded in the exact push/extend order.
    pub fn drain(&mut self) -> std::vec::Drain<'_, ClientCommand> {
        self.commands.drain(..)
    }

    /// Return whether no commands are queued.
    pub fn is_empty(&self) -> bool {
        self.commands.is_empty()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn queue_preserves_order_and_drains() {
        let mut queue = CommandQueue::default();
        assert!(queue.is_empty());
        queue.push(ClientCommand::OpenPauseMenu);
        queue.extend([ClientCommand::ResumeGame, ClientCommand::Quit]);
        assert_eq!(
            queue.drain().collect::<Vec<_>>(),
            [
                ClientCommand::OpenPauseMenu,
                ClientCommand::ResumeGame,
                ClientCommand::Quit,
            ]
        );
        assert!(queue.is_empty());
    }

    #[test]
    fn generic_option_action_owns_exact_command_and_arguments() {
        let action = ClientCommand::SetOption {
            command: "primary".to_owned(),
            args: "lg eb".to_owned(),
        };
        assert_eq!(
            action,
            ClientCommand::SetOption {
                command: "primary".to_owned(),
                args: "lg eb".to_owned(),
            }
        );
        assert_eq!(
            LoadoutMenuId::Option {
                id: "primary".to_owned(),
                page: 0,
            },
            LoadoutMenuId::Option {
                id: String::from("primary"),
                page: 0,
            }
        );
    }
}
