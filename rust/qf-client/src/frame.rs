use std::time::Instant;

use qf_math::{Vec3, ViewAngles};
use qf_render::camera::CameraView;
use qf_render::model::DynamicProp;
use qf_render::scene::SceneFrame;
use qf_sim::combat::{LASERGUN_TRACE_EXTENT, WeaponId, WeaponState};
use winit::event_loop::ActiveEventLoop;
use winit::keyboard::KeyCode;

use crate::app::App;
use crate::audio::FrameAudio;
use crate::hud::HudFrameContext;
use crate::hud::runtime::HudKeyState;
use crate::session::ClientSession;

impl App {
    pub(crate) fn redraw(&mut self, event_loop: &ActiveEventLoop) {
        profiling::scope!("client::redraw");
        if !self.commands.is_empty() {
            self.process_commands(event_loop);
        }
        let now = Instant::now();
        let elapsed = self
            .last_frame
            .replace(now)
            .map_or(std::time::Duration::ZERO, |last| now.duration_since(last));
        let zoom_time = self.session.zoom_time();
        let walk = self.input.step_frame_input(
            elapsed,
            zoom_time,
            self.session.is_walking(),
            !self.ui.is_active(),
        );
        let step = {
            profiling::scope!("client::sim_catchup");
            match self.session.step(&self.map, elapsed, walk, &mut || {
                self.input.weapon_input.take()
            }) {
                Ok(step) => step,
                Err(error) => {
                    tracing::error!(%error, "player simulation failed");
                    event_loop.exit();
                    return;
                }
            }
        };
        self.fx.add_explosions(&step.explosions);
        if let Some(audio) = &mut self.audio {
            profiling::scope!("client::audio_explosions");
            audio.play_explosions(&step.explosions);
        }
        self.collect_recorded_ticks();
        let (eye, sim_angles) = self.session.view();
        self.input
            .sync_view_after_step(sim_angles, step.view_rewritten);
        for event in &step.events.triggers {
            tracing::debug!(?event, "trigger event");
        }
        let snapshot = self.session.snapshot();
        if let Some(audio) = &mut self.audio {
            profiling::scope!("client::audio_update");
            audio.update(FrameAudio {
                eye,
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
        let laser_firing = snapshot.can_shoot
            && self.input.weapon_input.is_firing()
            && snapshot.inventory.as_ref().is_some_and(|inventory| {
                inventory.selected() == Some(WeaponId::Lasergun)
                    && inventory.target() == Some(WeaponId::Lasergun)
                    && inventory.state() == WeaponState::Firing
            });
        if laser_firing || self.fx.has_laser_beam(snapshot.local_slot) {
            let start = Vec3::from_array(eye);
            let end = start
                + ViewAngles::from_array(self.input.view_angles).forward()
                    * WeaponId::Lasergun.def().ray_range;
            let extent = Vec3::splat(LASERGUN_TRACE_EXTENT);
            let trace = self.session.trace_solid(start, -extent, extent, end);
            self.fx.track_laser_beam(
                snapshot.local_slot,
                start,
                trace.end_position,
                self.input.view_angles,
                laser_firing,
            );
        }
        let mut dynamic_props = Vec::new();
        for dynamic in &snapshot.dynamic_models {
            let light = self.map.sample_prop_light(dynamic.origin);
            for model in &dynamic.models {
                dynamic_props.push(DynamicProp {
                    stable_id: dynamic.id,
                    model: model.model.clone(),
                    skin: None,
                    attach_to_tag: model.attach_to_tag.clone(),
                    origin: dynamic.origin,
                    yaw_degrees: dynamic.yaw_degrees,
                    animated: model.animated,
                    visible: true,
                    light,
                });
            }
        }
        for enemy in &snapshot.enemies {
            dynamic_props.push(DynamicProp::enemy(
                enemy.id,
                enemy.model.model.clone(),
                enemy.skin.clone(),
                enemy.origin,
                enemy.yaw_degrees,
                enemy.visible,
                self.map.sample_prop_light(enemy.origin),
            ));
        }
        for player in &snapshot.players {
            if !player.is_local && player.alive && snapshot.chase_target != Some(player.slot) {
                dynamic_props.push(DynamicProp::enemy(
                    0x4000_0000 | player.slot as u32,
                    qf_content::assets::paths::models::DEFAULT_PLAYER_MODEL.to_owned(),
                    Some(qf_content::assets::paths::models::DEFAULT_PLAYER_SKIN.to_owned()),
                    player.origin,
                    player.yaw,
                    true,
                    self.map.sample_prop_light(player.origin),
                ));
            }
        }
        let screen = self.screen();
        self.hud.sync_frame(
            &self.map,
            &snapshot,
            Some(&step),
            HudFrameContext {
                now_secs: self.start_instant.elapsed().as_secs_f32(),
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
        if let Some(renderer) = &mut self.renderer {
            let dynamic_lights = self.fx.dynamic_lights();
            renderer.set_entities_visible(&step.events.visibility);
            renderer.set_dynamic_props(&self.assets, &dynamic_props);
            let canvas = {
                profiling::scope!("client::hud_build");
                self.hud.build_canvas(
                    &screen,
                    snapshot.is_spectating,
                    snapshot.bomb_hud.as_ref(),
                    self.ui.is_active(),
                    |screen, canvas| self.ui.draw(screen, canvas),
                )
            };
            renderer.render(
                &SceneFrame {
                    camera: CameraView {
                        eye,
                        view_angles: self.input.view_angles,
                        aspect: screen.width / screen.height,
                        fov_x: self.input.fov,
                        zoom_time: snapshot.zoom_time,
                    },
                    time: self.start_instant.elapsed().as_secs_f32(),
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
            );
        }
        if let Some(window) = &self.window {
            window.request_redraw();
        }
        profiling::finish_frame!();
        self.traced_frames += 1;
        if self
            .trace_frames
            .is_some_and(|limit| self.traced_frames >= limit)
        {
            event_loop.exit();
        }
    }
}
