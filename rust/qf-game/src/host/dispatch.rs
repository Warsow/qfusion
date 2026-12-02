use std::sync::Arc;

use qf_content::assets::{AssetManager, AssetReference};
use qf_math::Vec3;
use qf_sim::combat::firing::{PlayerInput, Projectile, WeaponEvent};
use qf_sim::combat::player::{DamageCause, DamageRequest};
use qf_sim::combat::weapons::WeaponId;
use qf_sim::entities::MoverPose;

use qf_sim::movement::pmove::PmTrace;
use qf_sim::movement::walk::{WalkCommand, WalkPlayer};
use qf_sim::sim::SimView;

use super::GameHost;
use super::event::GameError;
use super::handles::Game;
use super::sandbox::script_error;

const MAX_DAMAGE_DISPATCHES: usize = 4096;

impl GameHost {
    pub(super) fn dispatch_player_damage(
        &mut self,
        request: DamageRequest,
    ) -> Result<(), GameError> {
        self.core
            .sim_events
            .push(qf_sim::sim::SimEvent::Damage(request));
        self.dispatch_existing_player_damage(request)
    }

    pub(super) fn dispatch_existing_player_damage(
        &mut self,
        request: DamageRequest,
    ) -> Result<(), GameError> {
        let previous = self.core.active_damage.replace(request);
        let result = self.call_raw(
            "on_damage",
            (
                Game,
                request.victim as i64,
                request.attacker.map_or(-1, |attacker| attacker as i64),
                f64::from(request.amount),
            ),
        );
        self.core.active_damage = previous;
        result.map(drop)
    }
    pub(super) fn flush_pending_dispatches(&mut self) -> Result<(), GameError> {
        let mut dispatched = 0;
        loop {
            let players = std::mem::take(&mut self.core.pending_damage);
            if players.is_empty() {
                return Ok(());
            }
            for request in players {
                dispatched += 1;
                if dispatched > MAX_DAMAGE_DISPATCHES {
                    let core = &mut self.core;
                    core.pending_damage.clear();
                    return Err(script_error(
                        "damage callbacks exceeded the per-call dispatch limit",
                    ));
                }
                if let Err(error) = self.dispatch_existing_player_damage(request) {
                    let core = &mut self.core;
                    core.pending_damage.clear();
                    return Err(error);
                }
            }
        }
    }
    /// Dispatch weapon damage events through the script's player `on_damage` rule.
    ///
    /// Only [`qf_sim::combat::firing::WeaponEvent::Damage`] variants are routed here. The method records each
    /// damage request as a simulation event and calls the script, then flushes damage
    /// requests generated while hooks execute. Non-damage weapon events are left for
    /// rendering/audio consumers and are not script-dispatched.
    ///
    /// # Errors
    ///
    /// Returns [`crate::host::GameError`] if a damage hook faults, the host is disabled, or pending
    /// damage callbacks exceed the 4096 per-call dispatch limit.
    pub fn apply_weapon_events(&mut self, events: &[WeaponEvent]) -> Result<(), GameError> {
        for event in events {
            if let WeaponEvent::Damage {
                victim,
                attacker,
                amount,
                ..
            } = event
            {
                self.dispatch_player_damage(DamageRequest {
                    victim: *victim,
                    attacker: Some(*attacker),
                    amount: *amount,
                    cause: DamageCause::Weapon,
                })?;
                self.flush_pending_dispatches()?;
            }
        }
        Ok(())
    }

    /// Replace the external motion snapshot for an existing player.
    ///
    /// `origin` and `velocity` are engine-coordinate values; `yaw` and `pitch` are
    /// passed unchanged to the simulation. The operation updates the map player motion
    /// if the slot fits in the engine's `u8` player index.
    ///
    /// # Panics
    ///
    /// Panics if `id` is not an existing player slot.
    pub fn set_player_motion(
        &mut self,
        id: usize,
        origin: Vec3,
        velocity: Vec3,
        yaw: f32,
        pitch: f32,
    ) {
        let core = &mut self.core;
        assert!(
            core.sim.map_mut().get_player(id).is_some(),
            "no such player"
        );
        if let Ok(slot) = u8::try_from(id) {
            core.sim
                .map_mut()
                .set_player_motion(slot, origin, velocity, yaw, pitch);
        }
    }

    /// Queue a walking command for a player for the next simulation tick.
    ///
    /// The command is queued in the engine and is not applied immediately. IDs outside
    /// the engine's `u8` player range are ignored.
    pub fn push_input(&mut self, id: usize, command: WalkCommand) {
        if let Ok(slot) = u8::try_from(id) {
            self.core.sim.push_input(slot, command);
        }
    }

    /// Queue one weapon input frame for a player.
    ///
    /// The input is consumed by later simulation ticks; it is not applied immediately.
    /// IDs outside the engine's `u8` player range are ignored.
    pub fn push_weapon_input(&mut self, id: usize, input: PlayerInput) {
        if let Ok(slot) = u8::try_from(id) {
            self.core.sim.push_weapon_input(slot, input);
        }
    }

    /// Set whether an existing player slot is alive in the simulation.
    ///
    /// IDs outside the engine's `u8` player range are ignored.
    pub fn set_alive(&mut self, id: usize, alive: bool) {
        if let Ok(slot) = u8::try_from(id) {
            self.core.sim.set_alive(slot, alive);
        }
    }

    /// Enable or disable noclip movement for an existing player slot.
    ///
    /// IDs outside the engine's `u8` player range are ignored.
    pub fn set_noclip(&mut self, id: usize, noclip: bool) {
        if let Ok(slot) = u8::try_from(id) {
            self.core.sim.set_noclip(slot, noclip);
        }
    }

    /// Return whether a player slot currently has noclip movement enabled.
    ///
    /// Invalid or out-of-range IDs return `false`.
    pub fn noclip(&self, id: usize) -> bool {
        if let Ok(slot) = u8::try_from(id) {
            let core = &self.core;
            core.sim.noclip(slot)
        } else {
            false
        }
    }

    /// Return the most recent movement tick outcome for a player.
    ///
    /// Invalid or out-of-range player IDs return `None`.
    pub fn last_outcome(&self, id: usize) -> Option<qf_sim::movement::walk::TickOutcome> {
        let slot = u8::try_from(id).ok()?;
        let core = &self.core;
        core.sim.map().last_outcome(slot).cloned()
    }

    /// Return a cloned walking state snapshot for a player.
    ///
    /// Mutating the returned value does not change the host. Invalid or out-of-range
    /// player IDs return `None`.
    pub fn walk(&self, id: usize) -> Option<WalkPlayer> {
        let slot = u8::try_from(id).ok()?;
        let core = &self.core;
        core.sim.map().player(slot).cloned()
    }

    /// Request selection of a named weapon for a player.
    ///
    /// `name` must match a recognized [`qf_sim::combat::weapons::WeaponId`] short name.
    /// The returned boolean reports whether the inventory accepted the request. An
    /// unknown weapon name is a [`crate::host::GameError`]; a missing player slot yields `false`.
    pub fn select_weapon(&mut self, id: usize, name: &str) -> Result<bool, GameError> {
        let weapon = WeaponId::from_name(name)
            .ok_or_else(|| script_error(format!("no such weapon {name}")))?;
        let core = &mut self.core;
        Ok(core
            .sim
            .map_mut()
            .with_player_mut(id, |player| player.inventory.request_select(weapon))
            .unwrap_or(false))
    }
    /// Return a cloned inventory for a valid player slot.
    ///
    /// Invalid or out-of-range IDs return `None`.
    pub fn inventory(&self, id: usize) -> Option<qf_sim::combat::inventory::Inventory> {
        let slot = u8::try_from(id).ok()?;
        let core = &self.core;
        core.sim.inventory(slot).cloned()
    }

    /// Snapshot all active projectiles currently held by the simulation.
    pub fn projectiles(&self) -> Vec<Projectile> {
        self.core.sim.map().projectiles()
    }

    /// Snapshot the current pose of every brush mover.
    ///
    /// Poses are suitable for rendering and collision-state inspection; mutating the
    /// returned vector does not change the host.
    pub fn movers(&self) -> Vec<MoverPose> {
        self.core.sim.map().mover_poses().to_vec()
    }

    /// Install an asset manager used for entity models and runtime asset metadata.
    pub fn set_asset_manager(&mut self, assets: Arc<AssetManager>) {
        self.core.sim.set_asset_manager(assets);
    }

    /// Return the currently installed asset manager, if one has been supplied.
    pub fn asset_manager(&self) -> Option<Arc<AssetManager>> {
        self.core.sim.asset_manager()
    }

    /// Return static asset references discovered by the simulation, if available.
    pub fn static_asset_references(&self) -> Option<Arc<[AssetReference]>> {
        self.core.sim.static_asset_references()
    }

    /// Snapshot asset requirements declared or discovered for map entities.
    pub fn entity_asset_requirements(&self) -> Vec<qf_sim::entities::EntityAssetRequirements> {
        self.core.sim.entity_asset_requirements()
    }

    /// Snapshot `(entity index, visible)` pairs for dynamic map entities.
    ///
    /// The vector is derived from the simulation entity visibility state and is not a
    /// catalog lookup API.
    pub fn entity_visibility(&self) -> Vec<(usize, bool)> {
        self.core.sim.entity_visibility()
    }

    /// Snapshot dynamic model state used for entity rendering.
    pub fn dynamic_models(&self) -> Vec<qf_sim::entities::DynamicModelView> {
        self.core.sim.dynamic_models()
    }

    /// Snapshot names of queued or active speaker sounds.
    ///
    /// The returned strings are the simulation's current speaker names, not newly
    /// emitted audio; it is a point-in-time snapshot.
    pub fn speaker_sounds(&self) -> Vec<String> {
        self.core.sim.speaker_sounds()
    }

    /// Snapshot initial speaker events queued by map/entity setup.
    pub fn initial_speaker_events(&self) -> Vec<qf_sim::sound::SoundEvent> {
        self.core.sim.initial_speaker_events()
    }

    /// Snapshot speaker warnings produced by current asset or sound setup.
    pub fn speaker_warnings(&self) -> Vec<qf_sim::sound::SpeakerWarning> {
        self.core.sim.speaker_warnings().to_vec()
    }

    /// Snapshot mover sound specifications available to the audio/simulation systems.
    pub fn mover_sound_specs(&self) -> Vec<qf_sim::sound::MoverSound> {
        self.core.sim.mover_sound_specs()
    }

    /// Trace a solid-content collision from `start` to `end`.
    ///
    /// `mins` and `maxs` are the traced body's bounds in engine coordinates. Static BSP
    /// geometry and current mover poses are included, and the result contains the
    /// fraction, end position, plane normal, and start-solid state.
    pub fn trace_solid(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3) -> PmTrace {
        self.core.trace(start, mins, maxs, end)
    }

    /// Return a point-in-time read-only view of the authoritative simulation.
    ///
    /// The view exposes engine state for rendering or host integration and does not
    /// itself mutate the host.
    pub fn view(&self) -> SimView {
        self.core.sim.view()
    }

    /// Clone and conditionally replace a player's walking state.
    ///
    /// `edit` receives a mutable [`qf_sim::movement::walk::WalkPlayer`]. If it returns `true`, the edited
    /// walking state is installed through [`qf_sim::sim::Sim::add_player`]; if it returns
    /// `false`, the host leaves the player's state unchanged. Invalid or out-of-range
    /// player IDs are ignored.
    pub fn edit_walk(&mut self, id: usize, edit: impl FnOnce(&mut WalkPlayer) -> bool) {
        let Ok(slot) = u8::try_from(id) else {
            return;
        };
        let core = &mut self.core;
        if let Some(mut walk) = core.sim.map().player(slot).cloned()
            && edit(&mut walk)
        {
            core.sim.add_player(slot, walk);
        }
    }
}
