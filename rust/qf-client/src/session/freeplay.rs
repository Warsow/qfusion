//! Local freeplay session: a fixed-tick wall-clock runner around the engine `Sim`.

use std::collections::BTreeMap;
use std::sync::Arc;
use std::time::Duration;

use qf_content::assets::{AssetManager, AssetReference};
use qf_math::Vec3;
use qf_sim::combat::{Inventory, PlayerInput, Projectile, Team, WeaponEvent, WeaponId};
use qf_sim::entities::{
    BrushModels, DynamicModelView, EnemyView, EntityAssetRequirements, MapEntities, MoverPose,
    TriggerEvent,
};
use qf_sim::movement::player::{NoclipPlayer, StepError};
use qf_sim::movement::pmove::{PmoveState, PmoveWorld};
use qf_sim::movement::walk::{TickLogEntry, WalkCommand, WalkPlayer};
use qf_sim::sim::{Sim, SimEvent};

use crate::command::TeamChoice;
use crate::content::LoadedMap;
use crate::input::weapon::WeaponInput;
use crate::session::types::{
    AudioInitData, ClientSession, FixedTickAccumulator, Loadout, SessionError, SessionEvents,
    SessionPlayer, SessionSnapshot, SessionStepOutput,
};

pub const LOCAL_SLOT: u8 = 0;
const NOCLIP_EYE_HEIGHT: f32 = 30.0;
const SEED: u64 = 0;

pub struct FreeplaySession {
    sim: Sim,
    accumulator: FixedTickAccumulator,
    walk: WalkPlayer,
    tick_log: Option<Vec<TickLogEntry>>,
    alive: bool,
}

pub type LocalSim = FreeplaySession;

impl FreeplaySession {
    pub fn new(player: &NoclipPlayer, entities: MapEntities) -> Self {
        let walk = WalkPlayer::from_noclip(player);
        let mut sim = Sim::new(entities, SEED);
        sim.add_player(LOCAL_SLOT, walk.clone());
        if let Some(inventory) = sim.inventory_mut(LOCAL_SLOT) {
            for weapon in WeaponId::ALL {
                inventory.give_weapon(weapon, weapon.def().ammo_max);
            }
            inventory.select_best();
        }
        Self {
            sim,
            accumulator: FixedTickAccumulator::default(),
            walk,
            tick_log: None,
            alive: true,
        }
    }

    pub fn set_asset_manager(&mut self, assets: Arc<AssetManager>) {
        self.sim.set_asset_manager(assets);
    }

    pub fn asset_manager(&self) -> Option<Arc<AssetManager>> {
        self.sim.asset_manager()
    }

    pub fn static_asset_references(&self) -> Option<Arc<[AssetReference]>> {
        self.sim.static_asset_references()
    }

    pub fn entity_asset_requirements(&self) -> Vec<EntityAssetRequirements> {
        self.sim.entity_asset_requirements()
    }

    pub fn dynamic_models(&self) -> Vec<DynamicModelView> {
        self.sim.dynamic_models()
    }

    pub fn enemy_views(&self) -> Vec<EnemyView> {
        self.sim.enemies()
    }

    pub fn speaker_sounds(&self) -> Vec<String> {
        self.sim.speaker_sounds()
    }

    pub fn initial_speaker_events(&self) -> Vec<qf_sim::sound::SoundEvent> {
        self.sim.initial_speaker_events()
    }

    pub fn speaker_warnings(&self) -> &[qf_sim::sound::SpeakerWarning] {
        self.sim.speaker_warnings()
    }

    pub fn mover_sound_specs(&self) -> Vec<qf_sim::sound::MoverSound> {
        self.sim.mover_sound_specs()
    }

    pub fn health_armor(&mut self) -> (i32, i32) {
        let Some((health, armor)) = self.sim.player_health_armor(LOCAL_SLOT) else {
            return (0, 0);
        };
        (health.round() as i32, armor.round() as i32)
    }

    pub fn is_walking(&mut self) -> bool {
        !self.sim.noclip(LOCAL_SLOT)
    }

    pub fn walk(&mut self) -> Option<&WalkPlayer> {
        if self.is_walking() {
            Some(&self.walk)
        } else {
            None
        }
    }

    pub fn set_alive(&mut self, alive: bool) {
        self.alive = alive;
        self.sim.set_alive(LOCAL_SLOT, alive);
    }

    pub fn view(&mut self) -> ([f32; 3], [f32; 3]) {
        if self.is_walking() {
            (
                self.walk.eye_position().to_array(),
                self.walk.view_angles.to_array(),
            )
        } else {
            let mut eye = self.walk.state.origin.to_array();
            eye[2] += NOCLIP_EYE_HEIGHT;
            (eye, self.walk.view_angles.to_array())
        }
    }

    pub fn velocity(&mut self) -> Vec3 {
        if self.is_walking() {
            self.walk.state.velocity
        } else {
            Vec3::ZERO
        }
    }

    pub fn zoom_time(&mut self) -> i32 {
        if self.is_walking() {
            self.walk.state.stats.zoom_time
        } else {
            0
        }
    }

    pub fn inventory(&mut self) -> Option<&Inventory> {
        self.sim.inventory(LOCAL_SLOT)
    }

    pub fn projectiles(&mut self) -> Vec<Projectile> {
        self.sim.view().projectiles
    }

    pub fn movers(&self) -> Vec<MoverPose> {
        self.sim.map().mover_poses()
    }

    pub fn set_tick_logging(&mut self, enabled: bool) {
        self.tick_log = enabled.then(Vec::new);
    }

    pub fn take_tick_log(&mut self) -> Vec<TickLogEntry> {
        self.tick_log
            .as_mut()
            .map(std::mem::take)
            .unwrap_or_default()
    }

    pub fn advance(
        &mut self,
        world: &dyn PmoveWorld,
        models: &dyn BrushModels,
        elapsed: Duration,
        command: WalkCommand,
        weapons: &mut WeaponInput,
    ) -> Result<FrameEvents, StepError> {
        profiling::scope!("client::local_sim_advance");
        let ticks = match self.accumulator.advance_ticks(elapsed) {
            Ok(ticks) => ticks,
            Err(crate::session::types::SessionError::Step(error)) => return Err(error),
            Err(crate::session::types::SessionError::Game(_)) => {
                return Err(StepError::ElapsedTimeOverflow);
            }
        };
        self.sim.push_input(LOCAL_SLOT, command);
        let mut frame = FrameEvents {
            ticks,
            ..FrameEvents::default()
        };
        let mut teleported = false;
        let weapon_input = if ticks > 0 {
            weapons.take()
        } else {
            PlayerInput::default()
        };
        for tick in 0..ticks {
            let input = if tick == 0 {
                weapon_input
            } else {
                PlayerInput {
                    select: None,
                    cycle: 0,
                    ..weapon_input
                }
            };
            self.sim.push_weapon_input(LOCAL_SLOT, input);
            self.sim.tick(world, models)?;
            let mut fired = 0;
            for event in self.sim.drain_events() {
                match event {
                    SimEvent::Pmove { slot, event } if slot == LOCAL_SLOT => {
                        frame.movement.push(event)
                    }
                    SimEvent::Pmove { .. } => {}
                    SimEvent::Trigger(trigger) => {
                        fired += 1;
                        teleported |= matches!(trigger, TriggerEvent::Teleport { .. });
                        frame.triggers.push(trigger);
                    }
                    SimEvent::Weapon(event) => frame.weapons.push(event),
                    SimEvent::Pickup { event, origin } => {
                        frame.pickup_events.push(event);
                        let (pickup, visible) = match event {
                            qf_sim::combat::pickups::PickupEvent::PickedUp { pickup, .. } => {
                                (pickup, false)
                            }
                            qf_sim::combat::pickups::PickupEvent::Respawned { pickup, .. } => {
                                (pickup, true)
                            }
                        };
                        frame.visibility.push((pickup, visible));
                        frame
                            .pickup_sounds
                            .push(qf_sim::sound::sound_for_pickup_event(
                                &event,
                                origin,
                                LOCAL_SLOT as usize,
                            ));
                    }
                    SimEvent::Sound(sound) => frame.sounds.push(sound),
                }
            }
            if let Some(walk) = self.sim.map_mut().player(LOCAL_SLOT) {
                self.walk = walk.clone();
            }
            if self.tick_log.is_some() && self.is_walking() {
                let outcome = self.sim.map_mut().last_outcome(LOCAL_SLOT).cloned();
                if let (Some(log), Some(outcome)) = (&mut self.tick_log, outcome) {
                    log.push(TickLogEntry {
                        outcome,
                        state: self.walk.state,
                        trigger_events: fired,
                    });
                }
            }
        }
        if teleported {
            let angles =
                qf_math::Angles::from_array(self.walk.state.view_angles.to_array()).to_view();
            self.walk.adopt_view_angles(angles);
            self.sim.add_player(LOCAL_SLOT, self.walk.clone());
        }
        self.accumulator.commit_remainder();
        Ok(frame)
    }
}

#[derive(Debug, Default)]
pub struct FrameEvents {
    pub ticks: usize,
    pub triggers: Vec<TriggerEvent>,
    pub weapons: Vec<WeaponEvent>,
    pub movement: Vec<qf_sim::movement::pmove::PredictedEvent>,
    pub visibility: Vec<(usize, bool)>,
    pub pickup_events: Vec<qf_sim::combat::pickups::PickupEvent>,
    pub pickup_sounds: Vec<qf_sim::sound::SoundEvent>,
    pub sounds: Vec<qf_sim::sound::SoundEvent>,
}

impl ClientSession for FreeplaySession {
    fn set_asset_manager(&mut self, assets: Arc<AssetManager>) {
        FreeplaySession::set_asset_manager(self, assets);
    }
    fn asset_manager(&self) -> Option<Arc<AssetManager>> {
        FreeplaySession::asset_manager(self)
    }
    fn static_asset_references(&self) -> Option<Arc<[AssetReference]>> {
        FreeplaySession::static_asset_references(self)
    }
    fn entity_asset_requirements(&self) -> Vec<EntityAssetRequirements> {
        FreeplaySession::entity_asset_requirements(self)
    }
    fn audio_init_data(&self) -> Option<AudioInitData> {
        Some(AudioInitData {
            assets: self.asset_manager()?,
            static_assets: self.static_asset_references()?,
            speaker_sounds: self.speaker_sounds(),
            initial_speaker_events: self.initial_speaker_events(),
            speaker_warnings: self.speaker_warnings().to_vec(),
            mover_specs: self.mover_sound_specs(),
        })
    }
    fn movers(&self) -> Vec<MoverPose> {
        FreeplaySession::movers(self)
    }
    fn step(
        &mut self,
        map: &LoadedMap,
        elapsed: Duration,
        walk: WalkCommand,
        take_weapon_input: &mut dyn FnMut() -> PlayerInput,
    ) -> Result<SessionStepOutput, SessionError> {
        let ticks = self.accumulator.advance_ticks(elapsed)?;
        self.set_alive(self.can_shoot());
        let world = qf_sim::movement::bsp_world::BspWorld::new(map.bsp());
        self.sim.push_input(LOCAL_SLOT, walk);
        let weapon_input = if ticks > 0 {
            take_weapon_input()
        } else {
            PlayerInput::default()
        };
        let mut events = SessionEvents {
            ticks,
            ..SessionEvents::default()
        };
        let mut teleported = false;
        let mut last_fired = BTreeMap::new();
        for tick in 0..ticks {
            let input = if tick == 0 {
                weapon_input
            } else {
                PlayerInput {
                    select: None,
                    cycle: 0,
                    ..weapon_input
                }
            };
            self.sim.push_weapon_input(LOCAL_SLOT, input);
            self.sim.tick(&world, map.bsp())?;
            let mut trigger_events = 0;
            for event in self.sim.drain_events() {
                if let SimEvent::Trigger(ref trigger) = event {
                    trigger_events += 1;
                    teleported |= matches!(trigger, TriggerEvent::Teleport { .. });
                }
                events.record_sim_event(event, LOCAL_SLOT as usize, Some(&mut last_fired));
            }
            if let Some(walk_player) = self.sim.map_mut().player(LOCAL_SLOT) {
                self.walk = walk_player.clone();
            }
            if self.tick_log.is_some() && self.is_walking() {
                let outcome = self.sim.map_mut().last_outcome(LOCAL_SLOT).cloned();
                if let (Some(log), Some(outcome)) = (&mut self.tick_log, outcome) {
                    log.push(TickLogEntry {
                        outcome,
                        state: self.walk.state,
                        trigger_events,
                    });
                }
            }
        }
        if teleported {
            let angles =
                qf_math::Angles::from_array(self.walk.state.view_angles.to_array()).to_view();
            self.walk.adopt_view_angles(angles);
            self.sim.add_player(LOCAL_SLOT, self.walk.clone());
        }
        self.accumulator.commit_remainder();
        Ok(SessionStepOutput {
            events,
            view_rewritten: teleported,
            ..SessionStepOutput::default()
        })
    }
    fn snapshot(&mut self) -> SessionSnapshot {
        let (eye, sim_angles) = self.view();
        let (health, armor) = self.health_armor();
        let view = self.sim.view();
        let velocity = self.velocity();
        let inventory = self.inventory().cloned();
        SessionSnapshot {
            local_slot: LOCAL_SLOT as usize,
            eye,
            sim_view_angles: sim_angles,
            velocity,
            zoom_time: self.zoom_time(),
            health,
            armor,
            alive: self.alive,
            is_walking: self.is_walking(),
            is_spectating: false,
            can_shoot: self.can_shoot(),
            inventory,
            projectiles: view.projectiles,
            movers: view.movers,
            dynamic_models: self.dynamic_models(),
            enemies: view.enemies,
            entity_assets: self.entity_asset_requirements(),
            players: view
                .players
                .iter()
                .map(|player| SessionPlayer {
                    slot: player.slot as usize,
                    name: format!("PLAYER {}", player.slot + 1),
                    team: Team::Alpha,
                    origin: player.origin,
                    alive: self.alive && health > 0,
                    is_local: player.slot == LOCAL_SLOT,
                })
                .collect(),
            team_alive_counts: (if health > 0 { 1 } else { 0 }, 0),
            team_choice: TeamChoice::Alpha,
            bomb_hud: None,
            loadout: None,
        }
    }
    fn walk_state(&mut self) -> Option<PmoveState> {
        self.walk().map(|walk| walk.state)
    }
    fn is_walking(&mut self) -> bool {
        FreeplaySession::is_walking(self)
    }
    fn can_shoot(&self) -> bool {
        self.alive
    }
    fn zoom_time(&mut self) -> i32 {
        FreeplaySession::zoom_time(self)
    }
    fn view(&mut self) -> ([f32; 3], [f32; 3]) {
        FreeplaySession::view(self)
    }
    fn set_team(&mut self, _choice: TeamChoice) -> Result<(), SessionError> {
        Ok(())
    }
    fn set_primary(&mut self, _primary: [&'static str; 2]) -> Result<(), SessionError> {
        Ok(())
    }
    fn set_secondary(&mut self, _secondary: &'static str) -> Result<(), SessionError> {
        Ok(())
    }
    fn game_command(&mut self, _name: &str, _args: &str) -> Result<(), SessionError> {
        Ok(())
    }
    fn loadout(&self) -> Option<Loadout> {
        None
    }
    fn team_choice(&self) -> TeamChoice {
        TeamChoice::Alpha
    }
    fn is_spectating(&self) -> bool {
        false
    }
    fn set_tick_logging(&mut self, enabled: bool) {
        self.set_tick_logging(enabled)
    }
    fn take_tick_log(&mut self) -> Vec<TickLogEntry> {
        self.take_tick_log()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use qf_math::Vec3;
    use qf_sim::movement::player::TICK_DURATION;
    use qf_sim::movement::pmove::PmTrace;

    struct Void;
    impl PmoveWorld for Void {
        fn trace(&self, _: Vec3, _: Vec3, _: Vec3, end: Vec3, _: u32) -> PmTrace {
            PmTrace::miss(end)
        }
        fn point_contents(&self, _: Vec3) -> u32 {
            0
        }
    }
    struct NoModels;
    impl BrushModels for NoModels {
        fn model_bounds(&self, _: usize) -> Option<(Vec3, Vec3)> {
            None
        }
        fn box_touches_model(&self, _: usize, _: Vec3, _: Vec3, _: Vec3) -> bool {
            false
        }
    }

    fn local() -> FreeplaySession {
        FreeplaySession::new(
            &NoclipPlayer {
                position: Vec3::ZERO,
                view_angles: qf_math::ViewAngles::ZERO,
            },
            MapEntities::spawn(&[], &NoModels),
        )
    }

    #[test]
    fn starts_with_full_inventory() {
        let mut sim = local();
        assert_eq!(sim.health_armor(), (100, 0));
        let inventory = sim.inventory().expect("local inventory");
        assert_eq!(inventory.owned().count(), WeaponId::ALL.len());
        assert!(inventory.selected().is_some());
    }

    #[test]
    fn firing_spends_ammo_and_reports_weapon_events() {
        let mut sim = local();
        let mut input = WeaponInput::default();
        input.select_key("2");
        let before = sim.inventory().unwrap().ammo(WeaponId::Machinegun);
        let mut fired = false;
        for _ in 0..30 {
            input.set_fire(true);
            let frame = sim
                .advance(
                    &Void,
                    &NoModels,
                    TICK_DURATION * 4,
                    WalkCommand::default(),
                    &mut input,
                )
                .unwrap();
            fired |= frame
                .weapons
                .iter()
                .any(|event| matches!(event, WeaponEvent::Fired { .. }));
        }
        assert!(fired);
        assert!(sim.inventory().unwrap().ammo(WeaponId::Machinegun) < before);
    }

    #[test]
    fn zoom_input_updates_zoom_time() {
        let mut sim = local();
        let mut input = WeaponInput::default();
        sim.advance(
            &Void,
            &NoModels,
            TICK_DURATION,
            WalkCommand {
                zoom: true,
                ..WalkCommand::default()
            },
            &mut input,
        )
        .unwrap();
        assert_eq!(sim.zoom_time(), TICK_DURATION.as_millis() as i32);
        sim.advance(
            &Void,
            &NoModels,
            TICK_DURATION,
            WalkCommand::default(),
            &mut input,
        )
        .unwrap();
        assert_eq!(sim.zoom_time(), 0);
    }

    #[test]
    fn same_inputs_give_same_state() {
        let run = || {
            let mut sim = local();
            let mut input = WeaponInput::default();
            input.select_key("2");
            input.set_fire(true);
            for _ in 0..20 {
                sim.advance(
                    &Void,
                    &NoModels,
                    TICK_DURATION * 3,
                    WalkCommand {
                        forward: 1.0,
                        ..WalkCommand::default()
                    },
                    &mut input,
                )
                .unwrap();
            }
            (sim.sim.state_hash(), sim.view())
        };
        assert_eq!(run(), run());
    }

    #[test]
    fn select_survives_frames_without_ticks() {
        let mut sim = local();
        let mut input = WeaponInput::default();
        input.select_key("3");
        let frame = sim
            .advance(
                &Void,
                &NoModels,
                Duration::from_millis(1),
                WalkCommand::default(),
                &mut input,
            )
            .unwrap();
        assert_eq!(frame.ticks, 0);
        assert_eq!(input.take().select, Some(WeaponId::Riotgun));
    }
}
