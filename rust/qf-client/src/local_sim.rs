//! The client's local player on the engine [`Sim`].
//!
//! Replaces the client's use of `ModeSimulation`: this keeps the wall-clock accumulator
//! (the `Sim` owns none) and turns each fixed 8 ms tick's output into what the client
//! consumes: trigger events, weapon events, movement events and the per-tick log the
//! `.qfrec` recorder needs. The local player is slot 0, as before.

use std::sync::Arc;
use std::time::Duration;

use qf_content::assets::{AssetManager, AssetReference};
use qf_sim::combat::{PlayerInput, WeaponEvent, WeaponId};
use qf_sim::entities::{BrushModels, MapEntities, TriggerEvent};
use qf_sim::movement::player::{NoclipPlayer, StepError, TICK_DURATION};
use qf_sim::movement::pmove::{PmoveWorld, PredictedEvent};
use qf_sim::movement::walk::{TickLogEntry, WalkCommand, WalkPlayer};
use qf_sim::sim::{Sim, SimEvent};

use crate::weapon_input::WeaponInput;

pub const LOCAL_SLOT: u8 = 0;
const NOCLIP_EYE_HEIGHT: f32 = 30.0;
const SEED: u64 = 0;

/// What a frame's ticks produced, in tick order.
#[derive(Debug, Default)]
pub struct FrameEvents {
    #[allow(dead_code)]
    pub ticks: usize,
    pub triggers: Vec<TriggerEvent>,
    pub weapons: Vec<WeaponEvent>,
    pub movement: Vec<PredictedEvent>,
    pub visibility: Vec<(usize, bool)>,
    pub pickup_events: Vec<qf_sim::combat::pickups::PickupEvent>,
    pub pickup_sounds: Vec<qf_sim::sound::SoundEvent>,
    pub sounds: Vec<qf_sim::sound::SoundEvent>,
}

pub struct LocalSim {
    sim: Sim,
    remainder: Duration,
    /// The local player after the last tick; `Sim` only hands out copies.
    walk: WalkPlayer,
    tick_log: Option<Vec<TickLogEntry>>,
}

impl LocalSim {
    /// Starts walking at the pose of `player` with every weapon at full ammo.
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
            remainder: Duration::ZERO,
            walk,
            tick_log: None,
        }
    }

    pub fn set_asset_manager(&mut self, assets: Arc<AssetManager>) {
        self.sim.set_asset_manager(assets);
    }

    pub fn asset_manager(&self) -> Arc<AssetManager> {
        self.sim
            .asset_manager()
            .expect("client asset manager is registered during startup")
    }

    pub fn static_asset_references(&self) -> Arc<[AssetReference]> {
        self.sim
            .static_asset_references()
            .expect("static asset references are registered during startup")
    }

    pub fn entity_asset_requirements(&self) -> Vec<qf_sim::entities::EntityAssetRequirements> {
        self.sim.entity_asset_requirements()
    }

    pub fn dynamic_models(&self) -> Vec<qf_sim::entities::DynamicModelView> {
        self.sim.dynamic_models()
    }

    pub fn enemy_views(&self) -> Vec<qf_sim::entities::EnemyView> {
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

    /// The walking player, `None` while flying.
    pub fn walk(&mut self) -> Option<&WalkPlayer> {
        if self.is_walking() {
            Some(&self.walk)
        } else {
            None
        }
    }

    pub fn set_alive(&mut self, alive: bool) {
        self.sim.set_alive(LOCAL_SLOT, alive);
    }

    /// Eye position and view angles for rendering.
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

    /// Velocity in units per second; flying has none.
    pub fn velocity(&mut self) -> qf_math::Vec3 {
        if self.is_walking() {
            self.walk.state.velocity
        } else {
            qf_math::Vec3::ZERO
        }
    }

    pub fn zoom_time(&mut self) -> i32 {
        if self.is_walking() {
            self.walk.state.stats.zoom_time
        } else {
            0
        }
    }

    pub fn inventory(&mut self) -> Option<&qf_sim::combat::Inventory> {
        self.sim.inventory(LOCAL_SLOT)
    }

    pub fn projectiles(&mut self) -> Vec<qf_sim::combat::Projectile> {
        self.sim.view().projectiles
    }

    pub fn movers(&self) -> Vec<qf_sim::entities::MoverPose> {
        self.sim.map().mover_poses()
    }

    /// Starts or stops logging walking ticks for the recorder. Logging only copies tick
    /// results, so it never changes the simulation.
    pub fn set_tick_logging(&mut self, enabled: bool) {
        self.tick_log = enabled.then(Vec::new);
    }

    pub fn take_tick_log(&mut self) -> Vec<TickLogEntry> {
        self.tick_log
            .as_mut()
            .map(std::mem::take)
            .unwrap_or_default()
    }

    /// Runs the whole 8 ms ticks that `elapsed` adds, applying `command` and `weapons`
    /// to every one of them.
    pub fn advance(
        &mut self,
        world: &dyn PmoveWorld,
        models: &dyn BrushModels,
        elapsed: Duration,
        command: WalkCommand,
        weapons: &mut WeaponInput,
    ) -> Result<FrameEvents, StepError> {
        profiling::scope!("client::local_sim_advance");
        let accumulated = self
            .remainder
            .checked_add(elapsed)
            .ok_or(StepError::ElapsedTimeOverflow)?;
        let ticks = accumulated.as_nanos() / TICK_DURATION.as_nanos();
        let ticks = usize::try_from(ticks).map_err(|_| StepError::TooManyTicks)?;
        self.sim.push_input(LOCAL_SLOT, command);
        let mut frame = FrameEvents {
            ticks,
            ..FrameEvents::default()
        };
        let mut teleported = false;
        // One-shot select/cycle stay pending until a frame actually runs a tick.
        let weapons = if ticks > 0 {
            weapons.take()
        } else {
            PlayerInput::default()
        };
        for tick in 0..ticks {
            // Select and cycle apply once; only the first tick of the frame sees them.
            let input = if tick == 0 {
                weapons
            } else {
                PlayerInput {
                    select: None,
                    cycle: 0,
                    ..weapons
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
        self.remainder =
            Duration::from_nanos((accumulated.as_nanos() % TICK_DURATION.as_nanos()) as u64);
        Ok(frame)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use qf_content::bsp::entities::Entity;
    use qf_math::Vec3;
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

    struct TeleporterModels;

    impl BrushModels for TeleporterModels {
        fn model_bounds(&self, index: usize) -> Option<(Vec3, Vec3)> {
            match index {
                0 => Some((Vec3::ZERO, Vec3::ZERO)),
                1 => Some((Vec3::new(-64.0, -64.0, -8.0), Vec3::new(64.0, 64.0, 8.0))),
                _ => None,
            }
        }

        fn box_touches_model(&self, index: usize, origin: Vec3, mins: Vec3, maxs: Vec3) -> bool {
            let Some((lo, hi)) = self.model_bounds(index) else {
                return false;
            };
            (0..3).all(|axis| {
                mins[axis] <= hi[axis] + origin[axis] && maxs[axis] >= lo[axis] + origin[axis]
            })
        }
    }

    fn local() -> LocalSim {
        let player = NoclipPlayer {
            position: qf_math::Vec3::ZERO,
            view_angles: qf_math::ViewAngles::ZERO,
        };
        LocalSim::new(&player, MapEntities::spawn(&[], &NoModels))
    }

    #[test]
    fn starts_with_a_loadout_for_the_hud() {
        let mut sim = local();
        assert_eq!(sim.health_armor(), (100, 0));
        let inventory = sim.inventory().expect("local inventory");
        assert_eq!(inventory.owned().count(), WeaponId::ALL.len());
        assert!(inventory.selected().is_some());
    }

    #[test]
    fn hud_draws_inside_the_screen_after_a_frame() {
        use crate::hud::{Canvas, Screen};
        use crate::weapon_hud::{WeaponHud, WeaponSnapshot};
        let mut sim = local();
        let mut input = WeaponInput::default();
        sim.advance(
            &Void,
            &NoModels,
            TICK_DURATION * 3,
            WalkCommand::default(),
            &mut input,
        )
        .unwrap();
        let mut hud = WeaponHud::new();
        hud.snapshot = sim.inventory().map(WeaponSnapshot::from_inventory);
        let screen = Screen {
            width: 1280.0,
            height: 720.0,
            scale: 1.0,
        };
        let mut canvas = Canvas::default();
        hud.draw(&screen, &mut canvas);
        assert!(!canvas.rects.is_empty());
        for r in &canvas.rects {
            assert!(r.x >= 0.0 && r.y >= 0.0, "{r:?}");
            assert!(
                r.x + r.w <= screen.width && r.y + r.h <= screen.height,
                "{r:?}"
            );
        }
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
    fn same_inputs_give_the_same_state() {
        let run = || {
            let mut sim = local();
            let mut input = WeaponInput::default();
            input.select_key("2");
            input.set_fire(true);
            for _ in 0..20 {
                let command = WalkCommand {
                    forward: 1.0,
                    ..WalkCommand::default()
                };
                sim.advance(&Void, &NoModels, TICK_DURATION * 3, command, &mut input)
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

    #[test]
    fn teleporter_turn_is_not_applied_twice_on_the_next_frame() {
        fn entity(properties: &[(&str, &str)]) -> Entity {
            Entity {
                properties: properties
                    .iter()
                    .map(|(key, value)| ((*key).to_owned(), (*value).to_owned()))
                    .collect(),
            }
        }

        let entities = [
            entity(&[
                ("classname", "trigger_teleport"),
                ("model", "*1"),
                ("target", "dest"),
            ]),
            entity(&[
                ("classname", "misc_teleporter_dest"),
                ("targetname", "dest"),
                ("origin", "1000 2000 3000"),
                ("angle", "90"),
            ]),
        ];
        let mut sim = LocalSim::new(
            &NoclipPlayer {
                position: Vec3::new(0.0, 0.0, 24.0),
                view_angles: qf_math::ViewAngles::ZERO,
            },
            MapEntities::spawn(&entities, &TeleporterModels),
        );
        let mut input = WeaponInput::default();

        sim.advance(
            &Void,
            &TeleporterModels,
            TICK_DURATION * 3,
            WalkCommand::default(),
            &mut input,
        )
        .unwrap();
        assert_eq!(sim.view().1[1], 90.0);
        assert_eq!(sim.walk.state.delta_angles, [0, 0, 0]);

        sim.advance(
            &Void,
            &TeleporterModels,
            TICK_DURATION,
            WalkCommand {
                view_angles: qf_math::ViewAngles::new(0.0, 95.0, 0.0),
                ..WalkCommand::default()
            },
            &mut input,
        )
        .unwrap();
        assert_eq!(sim.view().1[1], 95.0);
    }
}
