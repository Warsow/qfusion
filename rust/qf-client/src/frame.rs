//! One-redraw network pumping, presentation projection, audio, HUD, and rendering.

use std::collections::BTreeSet;
use std::time::{Duration, Instant};

use qf_math::{Vec3, ViewAngles};
use qf_render::camera::CameraView;
use qf_render::scene::SceneFrame;
use qf_sim::combat::{LASERGUN_TRACE_EXTENT, WeaponId, WeaponState};
use winit::event_loop::ActiveEventLoop;
use winit::keyboard::KeyCode;

use crate::app::App;
use crate::audio::{FrameAudio, GameSound};
use crate::hud::HudFrameContext;
use crate::hud::runtime::HudKeyState;
use crate::session::{
    AttributedMovementEvent, CombatFeedback, RecorderEvent, SessionActiveView, SessionInput,
    SessionSnapshot, SessionStepOutput, SessionWorkerView, SpectatorMode,
};

trait FrameAudioSink {
    fn handle_attributed_movement(
        &mut self,
        events: &[AttributedMovementEvent],
        local_player: usize,
    );
    fn handle_combat_feedback(&mut self, feedback: &[CombatFeedback], local_player: usize);
}

impl FrameAudioSink for GameSound {
    fn handle_attributed_movement(
        &mut self,
        events: &[AttributedMovementEvent],
        local_player: usize,
    ) {
        GameSound::handle_attributed_movement(self, events, local_player);
    }

    fn handle_combat_feedback(&mut self, feedback: &[CombatFeedback], local_player: usize) {
        GameSound::handle_combat_feedback(self, feedback, local_player);
    }
}

fn dispatch_frame_audio_feedback(
    sink: &mut impl FrameAudioSink,
    output: &SessionStepOutput,
    local_player: usize,
) {
    sink.handle_attributed_movement(&output.events.attributed_movement, local_player);
    sink.handle_combat_feedback(&output.combat_feedback, local_player);
}

impl App {
    /// Process one redraw and keep requesting frames while the window remains alive.
    pub(crate) fn redraw(&mut self, event_loop: &ActiveEventLoop) {
        profiling::scope!("client::redraw");
        if !self.commands.is_empty() {
            self.process_commands(event_loop);
        }
        let instant = Instant::now();
        let mut elapsed = self
            .last_frame
            .replace(instant)
            .map_or(Duration::ZERO, |last| instant.duration_since(last));
        let mut now = self.protocol_time_at(instant);

        if self.fatal_error.is_none()
            && self.session.active().is_none()
            && let Err(error) = self.session.pump(now)
        {
            self.fatal_error = Some(error.to_string());
            self.shutdown_session();
        }
        if self.fatal_error.is_none() && self.session.active().is_some() {
            match self.attach_active_generation() {
                Ok(true) => {
                    self.input.clear_gameplay_inputs();
                    let attached_at = Instant::now();
                    self.last_frame = Some(attached_at);
                    elapsed = Duration::ZERO;
                    now = self.protocol_time_at(attached_at);
                }
                Ok(false) => {}
                Err(error) => {
                    self.fatal_error = Some(format!("failed to attach active map: {error}"));
                    self.shutdown_session();
                }
            }
        }

        if self.fatal_error.is_none() && self.session.active().is_some() {
            self.redraw_active(elapsed, now);
        } else {
            self.redraw_status();
        }

        profiling::finish_frame!();
        self.traced_frames = self.traced_frames.saturating_add(1);
        if self
            .trace_frames
            .is_some_and(|limit| self.traced_frames >= limit)
        {
            self.shutdown_session();
            event_loop.exit();
            return;
        }
        if let Some(window) = &self.window {
            window.request_redraw();
        }
    }

    fn redraw_status(&mut self) {
        let Some([width, height]) = self.renderer.as_ref().map(|renderer| renderer.size()) else {
            return;
        };
        let scale = self
            .window
            .as_ref()
            .map_or(1.0, |window| window.scale_factor() as f32);
        let canvas = self.status_canvas(&crate::hud::Screen {
            width,
            height,
            scale,
        });
        let outcome = self
            .renderer
            .as_mut()
            .map(|renderer| renderer.render_status(&canvas, scale));
        if let Some(outcome) = outcome {
            self.observe_surface_outcome(outcome);
        }
    }

    fn redraw_active(&mut self, elapsed: Duration, now: qf_protocol::MonoTime) {
        let protocol_secs = self.protocol_elapsed_at(Instant::now()).as_secs_f32();
        let Some(active) = self.session.active() else {
            return;
        };
        // Refresh the previous count before stepping; the paired publication replaces it below.
        self.collect_recorded_ticks();
        let before = active.snapshot();
        let before_generation = active.spawn_count();
        let action_edges = self.input.peek_action_edges();
        let walk = self.input.step_frame_input(
            elapsed,
            before.zoom_time,
            before.is_walking,
            !self.ui.is_active(),
        );
        let mut held_walk = walk;
        held_walk.up = if before.is_walking {
            self.input.key_axis(KeyCode::Space, KeyCode::KeyC)
        } else {
            (self.input.key_axis(KeyCode::Space, KeyCode::KeyC)
                + self.input.key_axis(KeyCode::KeyR, KeyCode::KeyF))
            .clamp(-1.0, 1.0)
        };
        held_walk.special = self.input.right_mouse_down;
        let session_input = SessionInput {
            walk,
            held_walk,
            action_edges,
            fire_held: Some(self.input.weapon_input.is_firing()),
            preview_weapon: self.input.weapon_input.peek(),
        };
        let (step, published) =
            match self
                .session
                .step_with_input(now, elapsed, session_input, &mut || {
                    self.input.weapon_input.take()
                }) {
                Ok(transaction) => transaction,
                Err(error) => {
                    self.fatal_error = Some(error.to_string());
                    self.shutdown_session();
                    return;
                }
            };
        if let Some(event) = step.recorder_event {
            self.recording_status_from_view(event, &published);
        }
        if published.recording {
            self.recording_status_from_view(
                RecorderEvent::TickCount(published.recording_ticks),
                &published,
            );
        }
        let Some(active) = published.active.as_ref() else {
            return;
        };
        if active.spawn_count() != before_generation {
            self.input.clear_gameplay_inputs();
            self.last_frame = Some(Instant::now());
            return;
        }
        let snapshot: SessionSnapshot = active.snapshot();
        let map = active.loaded_map();
        let network_players = active.network_players();
        let input_discontinuity = before.local_team != snapshot.local_team
            || before.alive != snapshot.alive
            || before.is_spectating != snapshot.is_spectating;
        if step.input_reset || input_discontinuity {
            self.input.clear_gameplay_inputs();
        } else {
            self.input
                .commit_action_edges(step.committed_action_edges.0, step.committed_action_edges.1);
        }

        self.fx.add_explosions(&step.explosions);
        if let Some(audio) = &mut self.audio {
            audio.play_explosions(&step.explosions);
        }
        if matches!(snapshot.spectator_mode, Some(SpectatorMode::Chase { .. })) {
            self.input.view_angles = snapshot.sim_view_angles;
        } else {
            self.input
                .sync_view_after_step(snapshot.sim_view_angles, step.view_rewritten);
        }

        if let Some(audio) = &mut self.audio {
            dispatch_frame_audio_feedback(audio, &step, snapshot.local_slot);
            profiling::scope!("client::audio_update");
            audio.update(FrameAudio {
                eye: snapshot.eye,
                yaw: self.input.view_angles[1],
                local_player: snapshot.local_slot,
                inventory: snapshot.inventory.as_ref(),
                fire_held: snapshot.can_shoot && self.input.weapon_input.is_firing(),
                movement: &step.events.movement,
                triggers: &step.events.triggers,
                weapons: &step.events.weapons,
                projectiles: &snapshot.projectiles,
                pickups: &step.events.pickup_sounds,
                movers: &snapshot.movers,
                dt: elapsed.as_secs_f32(),
            });
            audio.handle_sim_sounds(&step.events.sounds);
        }
        self.fx.update(
            elapsed.as_secs_f32(),
            &step.events.weapons,
            &snapshot.projectiles,
        );
        Self::update_laser_beams(
            &mut self.fx,
            &mut self.remote_beam_slots,
            &self.input,
            active,
            &snapshot,
            &network_players,
        );

        let dynamic_props =
            crate::world_props::project_world_props(&snapshot, &network_players, |origin| {
                map.sample_prop_light(origin)
            });
        let screen = self.screen();
        if let Some(hud) = &mut self.hud {
            hud.sync_frame(
                map,
                &snapshot,
                Some(&step),
                HudFrameContext {
                    now_secs: protocol_secs,
                    dt: elapsed.as_secs_f32(),
                    view_angles: self.input.view_angles,
                    aspect: screen.width / screen.height,
                    fov_x: self.input.fov,
                    keys: HudKeyState {
                        forward: self.input.pressed_keys.contains(&KeyCode::KeyW),
                        backward: self.input.pressed_keys.contains(&KeyCode::KeyS),
                        left: self.input.pressed_keys.contains(&KeyCode::KeyA),
                        right: self.input.pressed_keys.contains(&KeyCode::KeyD),
                        fire: self.input.weapon_input.is_firing(),
                        jump: self.input.pressed_keys.contains(&KeyCode::Space),
                        crouch: self.input.pressed_keys.contains(&KeyCode::KeyC),
                        special: self.input.right_mouse_down,
                    },
                    scoreboard: self.input.scoreboard_held(),
                    ui_active: self.ui.is_active(),
                    cursor: self.input.cursor,
                },
            );
        }
        let empty_canvas = qf_render::canvas::Canvas::default();
        let canvas = if let Some(hud) = &mut self.hud {
            hud.build_canvas(
                &screen,
                snapshot.is_spectating,
                snapshot.bomb_hud.as_ref(),
                self.ui.is_active(),
                |screen, canvas| self.ui.draw(screen, canvas),
            )
        } else {
            &empty_canvas
        };
        let dynamic_lights = self.fx.dynamic_lights();
        let outcome = self.renderer.as_mut().map(|renderer| {
            renderer.set_entities_visible(active.visibility());
            renderer.set_dynamic_props(active.assets(), &dynamic_props);
            renderer.render_world(
                &SceneFrame {
                    camera: CameraView {
                        eye: snapshot.eye,
                        view_angles: self.input.view_angles,
                        aspect: screen.width / screen.height,
                        fov_x: self.input.fov,
                        zoom_time: snapshot.zoom_time,
                    },
                    time: protocol_secs,
                    movers: &snapshot.movers,
                    projectiles: &snapshot.projectiles,
                    fx: &self.fx,
                    local_player: Some(snapshot.local_slot),
                    dynamic_lights: &dynamic_lights,
                    view_weapon: None,
                    player_models: &[],
                },
                canvas,
                screen.scale,
            )
        });
        if let Some(outcome) = outcome {
            self.observe_surface_outcome(outcome);
        }
    }

    fn recording_status_from_view(&mut self, event: RecorderEvent, published: &SessionWorkerView) {
        let path = published
            .recording_path
            .as_ref()
            .map(|path| path.display().to_string());
        match event {
            RecorderEvent::Started => {
                if let Some(hud) = &mut self.hud {
                    hud.record.set_recording(0);
                    hud.record.show_message("REC STARTED");
                }
                tracing::info!(path = path.as_deref().unwrap_or(""), "recording started");
            }
            RecorderEvent::NeedWalkMode => {
                if let Some(hud) = &mut self.hud {
                    hud.record.show_message("REC NEED WALK");
                }
                tracing::warn!("recording needs an active walking player");
            }
            RecorderEvent::TickCount(ticks) => {
                if let Some(hud) = &mut self.hud {
                    hud.record.set_recording(ticks);
                }
            }
            RecorderEvent::Saved => {
                if let Some(hud) = &mut self.hud {
                    hud.record.show_message("REC SAVED");
                }
            }
            RecorderEvent::SaveFailed => {
                if let Some(hud) = &mut self.hud {
                    hud.record.show_message("REC FAILED");
                }
            }
        }
    }

    fn update_laser_beams(
        fx: &mut qf_render::fx::Fx,
        remote_beam_slots: &mut BTreeSet<usize>,
        input: &crate::input::InputState,
        active: &SessionActiveView,
        snapshot: &SessionSnapshot,
        network_players: &[crate::session::NetPlayerView],
    ) {
        let eye = Vec3::from_array(snapshot.eye);
        let local_firing = snapshot.can_shoot
            && input.weapon_input.is_firing()
            && snapshot.inventory.as_ref().is_some_and(|inventory| {
                inventory.selected() == Some(WeaponId::Lasergun)
                    && inventory.target() == Some(WeaponId::Lasergun)
                    && inventory.state() == WeaponState::Firing
            });
        if local_firing || fx.has_laser_beam(snapshot.local_slot) {
            let end = eye
                + ViewAngles::from_array(input.view_angles).forward()
                    * WeaponId::Lasergun.def().ray_range;
            let extent = Vec3::splat(LASERGUN_TRACE_EXTENT);
            let trace = active.trace_solid(eye, -extent, extent, end);
            fx.track_laser_beam(
                snapshot.local_slot,
                eye,
                trace.end_position,
                input.view_angles,
                local_firing,
            );
        }

        let mut visible_slots = BTreeSet::new();
        let mut retained_beams = BTreeSet::new();
        for player in snapshot.players.iter().filter(|player| {
            !player.is_local && player.alive && snapshot.chase_target != Some(player.slot)
        }) {
            let Some(network) = network_players
                .iter()
                .find(|network| usize::from(network.slot) == player.slot)
            else {
                continue;
            };
            visible_slots.insert(player.slot);
            let keep_alive = network.firing_laser;
            if keep_alive || fx.has_laser_beam(player.slot) {
                let from = player.origin + Vec3::Z * 24.0;
                let angles = [player.pitch, player.yaw, 0.0];
                let end = from
                    + ViewAngles::from_array(angles).forward() * WeaponId::Lasergun.def().ray_range;
                let extent = Vec3::splat(LASERGUN_TRACE_EXTENT);
                let trace = active.trace_solid(from, -extent, extent, end);
                fx.track_laser_beam(player.slot, from, trace.end_position, angles, keep_alive);
            }
            if fx.has_laser_beam(player.slot) {
                retained_beams.insert(player.slot);
            }
        }

        for slot in remote_beam_slots.difference(&visible_slots) {
            if fx.has_laser_beam(*slot) {
                // Erase the previous endpoints immediately; a fading beam must not
                // retain a hidden player's last authoritative pose after redaction.
                fx.track_laser_beam(*slot, Vec3::ZERO, Vec3::ZERO, [0.0; 3], false);
            }
        }
        *remote_beam_slots = retained_beams;
    }
}
#[cfg(test)]
mod tests {
    use super::*;

    #[derive(Default)]
    struct CountingAudioSink {
        movement_calls: usize,
        combat_calls: usize,
        local_players: Vec<usize>,
    }

    impl FrameAudioSink for CountingAudioSink {
        fn handle_attributed_movement(
            &mut self,
            _events: &[AttributedMovementEvent],
            local_player: usize,
        ) {
            self.movement_calls += 1;
            self.local_players.push(local_player);
        }

        fn handle_combat_feedback(&mut self, _feedback: &[CombatFeedback], local_player: usize) {
            self.combat_calls += 1;
            self.local_players.push(local_player);
        }
    }

    #[test]
    fn frame_feedback_dispatch_calls_each_injected_sink_once_with_local_slot() {
        let mut sink = CountingAudioSink::default();
        dispatch_frame_audio_feedback(&mut sink, &SessionStepOutput::default(), 7);

        assert_eq!(sink.movement_calls, 1);
        assert_eq!(sink.combat_calls, 1);
        assert_eq!(sink.local_players, vec![7, 7]);
    }
}
