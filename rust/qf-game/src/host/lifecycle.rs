use qf_math::Vec3;
use qf_sim::combat::player::{DamageCause, DamageRequest, Team};
use qf_sim::movement::player::NoclipPlayer;
use qf_sim::movement::walk::WalkPlayer;

use super::GameHost;
use super::event::GameError;
use super::handles::Game;

impl GameHost {
    /// Add a player to the simulation roster and call `on_player_joined(g, id)`.
    ///
    /// The new player starts at origin `(0, 0, 0)` with no view angles, is alive
    /// false initially, and has noclip enabled for a spectator team. The script hook
    /// is responsible for spawn and inventory setup. HUD caches are cleared after the
    /// hook.
    ///
    /// # Errors
    ///
    /// Returns [`crate::host::GameError`] if an invoked hook faults or is
    /// rejected by the fault limit. The inserted player is not rolled back.
    ///
    /// # Panics
    ///
    /// Panics if all player slots are occupied.
    pub fn add_player(&mut self, team: Team) -> Result<usize, GameError> {
        let id = {
            let core = &mut self.core;
            let id = core.sim.map_mut().add_roster_player(team);
            core.sim.add_player(
                u8::try_from(id).expect("maximum player slot count exceeded"),
                WalkPlayer::from_noclip(&NoclipPlayer {
                    position: Vec3::ZERO,
                    view_angles: qf_math::ViewAngles::ZERO,
                }),
            );

            let slot = u8::try_from(id).expect("maximum player slot count exceeded");
            core.sim.set_noclip(slot, team.is_spectator());
            core.sim.set_alive(slot, false);
            id
        };
        let result = self.call("on_player_joined", (Game, id as i64)).map(drop);
        self.core.sim.map_mut().clear_hud();
        result?;
        Ok(id)
    }

    /// Dispatch a team-change request through `on_team_change(g, id, team)`.
    ///
    /// This method does not mutate the [`qf_sim::combat::player::Player`] directly.
    /// The gametype script owns team semantics and normally calls the script API
    /// `set_team`; the host clears player HUD caches after the hook returns.
    ///
    /// # Errors
    ///
    /// Returns [`crate::host::GameError`] if the hook faults or the gametype is disabled.
    pub fn change_team(&mut self, id: usize, team: Team) -> Result<(), GameError> {
        let result = self
            .call("on_team_change", (Game, id as i64, team.index() as i64))
            .map(drop);
        self.core.sim.map_mut().clear_hud();
        result
    }

    /// Runs a player command such as `drop` or `primary rl eb`; returns whether the
    /// script handled it.
    pub fn command(&mut self, id: usize, name: &str, args: &str) -> Result<bool, GameError> {
        let result = self.call(
            "on_command",
            (Game, id as i64, name.to_owned(), args.to_owned()),
        );
        self.core.sim.map_mut().clear_hud();
        let handled = result?.as_bool().unwrap_or(false);
        Ok(handled)
    }

    /// Damage from another player (or the world when `attacker` is `None`).
    pub fn damage(
        &mut self,
        victim: usize,
        attacker: Option<usize>,
        amount: f32,
    ) -> Result<(), GameError> {
        self.dispatch_player_damage(DamageRequest {
            victim,
            attacker,
            amount,
            cause: DamageCause::World,
        })?;
        self.flush_pending_dispatches()
    }
}
