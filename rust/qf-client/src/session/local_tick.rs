use std::time::Duration;

use qf_game::GameError;
use qf_math::{Vec3, ViewAngles};
use qf_sim::combat::{PlayerInput, WeaponEvent};
use qf_sim::entities::TriggerEvent;
use qf_sim::movement::walk::{TickLogEntry, WalkCommand};
use qf_sim::sim::SimEvent;

use crate::input::weapon::WeaponInput;
use crate::session::types::SessionError;

use super::BombFrameEvents;
use super::LocalGameSession;

impl LocalGameSession {
    pub(crate) fn advance_core(
        &mut self,
        elapsed: Duration,
        command: WalkCommand,
        take_weapon_input: &mut dyn FnMut() -> PlayerInput,
    ) -> Result<(BombFrameEvents, bool, bool), SessionError> {
        self.refresh_hud();
        let actual_alive = self.host.player(self.player).alive && !self.is_spectating();
        self.host.set_alive(self.player, actual_alive);
        self.apply_movement_lock();

        let ticks = self.accumulator.advance_ticks(elapsed)?;
        self.host.push_input(self.player, command);
        let mut weapon_input = if ticks > 0 {
            take_weapon_input()
        } else {
            PlayerInput::default()
        };
        if !self.can_shoot() {
            weapon_input.fire = false;
        }

        let mut frame = BombFrameEvents {
            ticks,
            ..BombFrameEvents::default()
        };
        let mut respawned = false;
        let mut teleported = false;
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
            self.host.push_weapon_input(self.player, input);
            self.host.tick()?;

            for event in self.host.take_sim_events() {
                match event {
                    SimEvent::Pmove { slot, event } if slot as usize == self.player => {
                        frame.movement.push(event)
                    }
                    SimEvent::Trigger(trigger) => {
                        teleported |= matches!(trigger, TriggerEvent::Teleport { .. });
                        frame.triggers.push(trigger);
                    }
                    SimEvent::Weapon(event) => {
                        if let WeaponEvent::Fired { player, weapon, .. } = &event {
                            self.last_fired_weapon.insert(*player, *weapon);
                        }
                        frame.weapons.push(event);
                    }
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
                                self.player,
                            ));
                    }
                    SimEvent::Sound(sound) => frame.sounds.push(sound),
                    SimEvent::Pmove { .. } => {}
                }
            }

            let extracted = super::hud_sync::extract_hud_events(
                self.host.take_events(),
                self.player,
                &self.last_fired_weapon,
            );
            if let Some((origin, yaw)) = extracted.spawn {
                self.host.edit_walk(self.player, |walk| {
                    walk.state.origin = origin;
                    walk.state.velocity = Vec3::ZERO;
                    walk.adopt_view_angles(ViewAngles::new(0.0, yaw, 0.0));
                    true
                });
                self.host
                    .set_player_motion(self.player, origin, Vec3::ZERO, yaw, 0.0);
                respawned = true;
            }
            self.explosions.extend(extracted.explosions);
            self.hud_kills.extend(extracted.kills);
            self.hud_announcements.extend(extracted.announcements);
            if let Some(walk) = self.host.walk(self.player) {
                self.walk = walk;
            }
            let record_tick = !self.is_spectating() && self.is_walking();
            let outcome = if record_tick {
                self.host.last_outcome(self.player)
            } else {
                None
            };
            if let (Some(log), Some(outcome)) = (&mut self.tick_log, outcome) {
                log.push(TickLogEntry {
                    outcome,
                    state: self.walk.state,
                    trigger_events: frame.triggers.len(),
                });
            }
        }

        if teleported {
            let view_angles = self.walk.view_angles;
            self.host.edit_walk(self.player, |walk| {
                walk.adopt_view_angles(view_angles);
                true
            });
        }
        self.advance_chase_target();
        self.accumulator.commit_remainder();
        self.refresh_hud();
        Ok((frame, respawned, teleported))
    }

    pub(crate) fn advance_frame(
        &mut self,
        elapsed: Duration,
        command: WalkCommand,
        weapons: &mut WeaponInput,
    ) -> Result<(BombFrameEvents, bool), GameError> {
        let mut take_weapon_input = || weapons.take();
        match self.advance_core(elapsed, command, &mut take_weapon_input) {
            Ok((frame, respawned, _)) => Ok((frame, respawned)),
            Err(SessionError::Game(error)) => Err(error),
            Err(SessionError::Step(error)) => Err(GameError::Script(error.to_string())),
        }
    }
}
