#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum InputContext {
    Game,
    Menu,
    HudEditor,
    Console,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum TeamChoice {
    Alpha,
    Beta,
    AnyTeam,
    Spectator,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum LoadoutMenuId {
    Loadout,
    Primary,
    Secondary,
}

#[derive(Clone, Debug, PartialEq)]
pub enum ClientCommand {
    ResumeGame,
    Quit,
    OpenPauseMenu,
    BackToPause,
    OpenHudSettings,
    OpenHudEditor,
    OpenTeamMenu,
    OpenLoadoutMenu(LoadoutMenuId),
    CycleHudPreset,
    CycleSpeedMode,
    ToggleHudFps,
    ToggleHudMinimap,
    ToggleHudKeys,
    ToggleHudStrafe,
    ToggleHudTimers,
    CycleCrosshairStyle,
    CycleCrosshairColor,
    ToggleFullscreen,
    AdjustSensitivity(f32),
    SetFov(f32),
    PlayTestSound,
    ToggleRecording,
    SetTeam(TeamChoice),
    ToggleReady,
    SetCarrierPref(bool),
    SpectateCycleTarget,
    SpectateToggleMode,
    SetPrimary([&'static str; 2]),
    SetSecondary(&'static str),
    GameCommand { name: String, args: String },
}

#[derive(Default)]
pub struct CommandQueue {
    commands: Vec<ClientCommand>,
}

impl CommandQueue {
    pub fn push(&mut self, command: ClientCommand) {
        self.commands.push(command);
    }

    pub fn extend(&mut self, commands: impl IntoIterator<Item = ClientCommand>) {
        self.commands.extend(commands);
    }

    pub fn drain(&mut self) -> std::vec::Drain<'_, ClientCommand> {
        self.commands.drain(..)
    }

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
}
