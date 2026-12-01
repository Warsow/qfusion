#![allow(clippy::collapsible_if)]
//! HUD presentation modules and the unified HUD controller.

pub mod bomb;
pub mod counters;
pub mod crosshair;
pub mod layout;
pub mod runtime;
pub mod weapon;
pub mod world_overlays;

pub use counters::*;
pub use layout::HudLayout;
pub use qf_render::canvas::*;

use qf_content::assets::AssetManager;
use qf_content::hud::HudProgram;
use qf_math::Vec3;
use qf_render::camera::view_projection;
use qf_sim::combat::{Team, WeaponId};

use crate::config::paths::hud_layout_path;
use crate::content::LoadedMap;
use crate::session::{BombHud, SessionSnapshot, SessionStepOutput};

use crosshair::Crosshair;
use runtime::{BombState, HudEnv, HudKeyState, HudMiniMapIcon, HudPlayer, ItemTimer};
use weapon::{WeaponHud, WeaponSnapshot};

fn sync_help_text(env: &mut HudEnv, step_output: Option<&SessionStepOutput>, now_secs: f32) {
    env.help_text.clear();
    if let Some(step) = step_output {
        for text in &step.announcements {
            env.help_text = text.clone();
            env.tracker.record_award(text.clone(), now_secs);
        }
    }
}

pub fn load_hud_program(assets: &AssetManager, name: &str) -> Option<HudProgram> {
    match assets.load_hud(name) {
        Ok(program) => {
            tracing::info!(hud = %program.name, statements = program.statements.len(), "loaded Warsow HUD");
            for image in &program.precached_images {
                let _ = assets.image(image);
            }
            Some(program)
        }
        Err(error) => {
            tracing::warn!(hud = name, %error, "Warsow HUD unavailable");
            None
        }
    }
}

#[derive(Clone, Debug)]
pub struct HudFrameContext {
    pub now_secs: f32,
    pub dt: f32,
    pub view_angles: [f32; 3],
    pub aspect: f32,
    pub fov_x: f32,
    pub keys: HudKeyState,
    pub scoreboard: bool,
    pub ui_active: bool,
    pub cursor: [f32; 2],
}

pub struct HudController {
    pub layout: HudLayout,
    pub available_huds: Vec<String>,
    pub regular_hud: Option<HudProgram>,
    pub spec_hud: Option<HudProgram>,
    pub env: HudEnv,
    pub ups: UpsCounter,
    pub fps: FpsCounter,
    pub record: RecordIndicator,
    pub weapon_hud: WeaponHud,
    pub crosshair: Crosshair,
    fallback_spectator_label: Option<String>,
    fallback_free_fly: bool,
    last_selected_weapon: Option<WeaponId>,
    minimap_sites: Vec<HudMiniMapIcon>,
    pub canvas: Canvas,
}

#[allow(clippy::too_many_arguments)]
fn sync_spectator_presentation(
    env: &mut HudEnv,
    is_spectating: bool,
    chase_target: Option<usize>,
    local_team: Team,
    chase_team: Option<Team>,
    alive: bool,
    health: i32,
    armor: i32,
) -> Option<Team> {
    use qf_content::hud::constants::*;
    env.pmove_type = if is_spectating {
        if chase_target.is_some() {
            PMOVE_TYPE_CHASECAM
        } else {
            PMOVE_TYPE_SPECTATOR
        }
    } else {
        PMOVE_TYPE_NORMAL
    };
    env.chasing = chase_target.map_or(NOTSET, |slot| slot as i32 + 1);
    env.team_based = 1;
    env.individual = 0;
    env.real_team = match local_team {
        Team::Alpha => TEAM_ALPHA,
        Team::Beta => TEAM_BETA,
        Team::Spectator => TEAM_SPECTATOR,
    };
    let view_team = if is_spectating {
        chase_team
    } else {
        Some(local_team)
    };
    match view_team {
        Some(Team::Alpha) => {
            env.team = TEAM_ALPHA;
            env.team_enemy = TEAM_BETA;
        }
        Some(Team::Beta) => {
            env.team = TEAM_BETA;
            env.team_enemy = TEAM_ALPHA;
        }
        None | Some(Team::Spectator) => {
            env.team = TEAM_SPECTATOR;
            env.team_enemy = TEAM_SPECTATOR;
        }
    }
    if is_spectating {
        env.real_team = TEAM_SPECTATOR;
        if chase_target.is_some() {
            env.set_vitals(alive, health, armor);
        } else {
            env.set_vitals(false, 0, 0);
        }
    } else {
        env.set_vitals(alive, health, armor);
    }
    view_team
}

impl HudController {
    pub fn new(assets: &AssetManager, map: &LoadedMap, hud_override: Option<&str>) -> Self {
        let mut layout = match hud_layout_path() {
            Some(path) => {
                let (layout, error) = HudLayout::load(&path);
                if let Some(error) = error {
                    tracing::warn!(path = %path.display(), %error, "HUD layout ignored");
                }
                layout
            }
            None => HudLayout::default(),
        };
        if let Some(name) = hud_override {
            layout.hud = name.trim().to_owned();
            if layout.hud.is_empty() {
                layout.hud = "adem".to_owned();
            }
        }
        let available_huds = assets.list_huds();
        let regular_hud = load_hud_program(assets, &layout.hud)
            .or_else(|| load_hud_program(assets, "adem"))
            .or_else(|| load_hud_program(assets, "default"));
        let spec_hud = load_hud_program(assets, &layout.spec_hud);
        let minimap_sites = map
            .minimap_sites()
            .into_iter()
            .map(|site| HudMiniMapIcon {
                origin: site.origin,
                shader: site.shader,
                size: site.size,
                color: site.color,
            })
            .collect::<Vec<_>>();
        let mut env = HudEnv::new(1.0, 1.0);
        env.toggles = layout.to_hud_toggles();
        env.map_name = map.identity.name.clone();
        env.minimap_icons = minimap_sites.clone();
        env.has_minimap_texture = map.has_minimap_texture(assets);
        if let Some((mins, maxs)) = map.world_bounds() {
            env.world_mins = mins;
            env.world_maxs = maxs;
        }
        let mut ups = UpsCounter::new();
        ups.set_layout(layout.get(layout::UPS));
        let mut fps = FpsCounter::new();
        fps.set_layout(layout.get(layout::FPS));
        let mut record = RecordIndicator::new();
        record.set_layout(layout.get(layout::RECORD));
        let mut weapon_hud = WeaponHud::new();
        weapon_hud.set_layout(&layout);
        let mut crosshair = Crosshair::new();
        crosshair.set_layout(&layout);
        Self {
            layout,
            available_huds,
            regular_hud,
            spec_hud,
            env,
            ups,
            fps,
            record,
            weapon_hud,
            crosshair,
            fallback_spectator_label: None,
            fallback_free_fly: false,
            last_selected_weapon: None,
            minimap_sites,
            canvas: Canvas::default(),
        }
    }

    pub fn apply_layout(&mut self, layout: &HudLayout) {
        self.ups.set_layout(layout.get(layout::UPS));
        self.fps.set_layout(layout.get(layout::FPS));
        self.record.set_layout(layout.get(layout::RECORD));
        self.weapon_hud.set_layout(layout);
        self.crosshair.set_layout(layout);
        self.env.toggles = layout.to_hud_toggles();
        self.layout = layout.clone();
    }

    pub fn save_layout(&self) {
        if let Some(path) = hud_layout_path() {
            if let Err(error) = self.layout.save(&path) {
                tracing::error!(path = %path.display(), %error, "HUD settings not saved");
            }
        }
    }

    pub fn reload_huds(&mut self, assets: &AssetManager) {
        self.available_huds = assets.list_huds();
        self.regular_hud = load_hud_program(assets, &self.layout.hud)
            .or_else(|| load_hud_program(assets, "adem"))
            .or_else(|| load_hud_program(assets, "default"));
        self.spec_hud = load_hud_program(assets, &self.layout.spec_hud);
        self.env.toggles = self.layout.to_hud_toggles();
    }

    pub fn cycle_preset(&mut self, assets: &AssetManager) {
        let mut names = self.available_huds.clone();
        names.sort_by_key(|name| {
            ["adem", "classic", "default", "default_touch", "spec"]
                .iter()
                .position(|preferred| preferred.eq_ignore_ascii_case(name))
                .unwrap_or(usize::MAX)
        });
        if names.is_empty() {
            return;
        }
        let index = names
            .iter()
            .position(|name| name.eq_ignore_ascii_case(&self.layout.hud));
        self.layout.hud = names[(index.map_or(0, |i| i + 1)) % names.len()].clone();
        self.reload_huds(assets);
    }

    pub fn cycle_speed_mode(&mut self) {
        self.layout.show_speed = (self.layout.show_speed + 1) % 4;
        self.env.toggles = self.layout.to_hud_toggles();
    }
    pub fn toggle_fps(&mut self) {
        self.layout.show_fps = !self.layout.show_fps;
        self.env.toggles = self.layout.to_hud_toggles();
    }
    pub fn toggle_minimap(&mut self) {
        self.layout.show_minimap = if self.layout.show_minimap == 0 { 1 } else { 0 };
        self.env.toggles = self.layout.to_hud_toggles();
    }
    pub fn toggle_keys(&mut self) {
        self.layout.show_pressed_keys = !self.layout.show_pressed_keys;
        self.env.toggles = self.layout.to_hud_toggles();
    }
    pub fn toggle_strafe(&mut self) {
        self.layout.show_strafe = !self.layout.show_strafe;
        self.env.toggles = self.layout.to_hud_toggles();
    }
    pub fn toggle_timers(&mut self) {
        self.layout.show_item_timers = !self.layout.show_item_timers;
        self.env.toggles = self.layout.to_hud_toggles();
    }

    pub fn cycle_crosshair_style(&mut self) {
        self.layout.crosshair.style = self.layout.crosshair.style.next();
        self.apply_layout(&self.layout.clone());
    }
    pub fn cycle_crosshair_color(&mut self) {
        let palette = [
            [0.3, 1.0, 0.3, 1.0],
            [1.0; 4],
            [0.2, 1.0, 1.0, 1.0],
            [1.0, 1.0, 0.2, 1.0],
            [1.0, 0.2, 0.2, 1.0],
            [1.0, 0.2, 1.0, 1.0],
        ];
        let current = self
            .layout
            .get(layout::CROSSHAIR)
            .color
            .unwrap_or(crosshair::DEFAULT_COLOR);
        let index = palette
            .iter()
            .position(|color| *color == current)
            .map_or(0, |i| i + 1);
        let mut element = self.layout.get(layout::CROSSHAIR);
        element.color = Some(palette[index % palette.len()]);
        self.layout.set(layout::CROSSHAIR, element);
        self.apply_layout(&self.layout.clone());
    }

    pub fn sync_frame(
        &mut self,
        map: &LoadedMap,
        snapshot: &SessionSnapshot,
        step_output: Option<&SessionStepOutput>,
        frame: HudFrameContext,
    ) {
        sync_help_text(&mut self.env, step_output, frame.now_secs);
        self.env.toggles = self.layout.to_hud_toggles();
        self.ups.update(&HudState {
            velocity: snapshot.velocity,
            frame_seconds: frame.dt,
        });
        self.fps.update(&HudState {
            velocity: Vec3::ZERO,
            frame_seconds: frame.dt,
        });
        self.record.update(&HudState {
            velocity: Vec3::ZERO,
            frame_seconds: frame.dt,
        });
        self.env.update_frame(frame.now_secs, frame.dt);
        self.env.tracker.keys = frame.keys;
        self.env
            .tracker
            .update_strafe(snapshot.velocity, frame.view_angles, frame.dt);
        self.env.fps = self.fps.shown() as f32;
        self.env.velocity = snapshot.velocity;
        self.env.eye = Vec3::from_array(snapshot.eye);
        self.env.view_angles = frame.view_angles;
        self.env.scoreboard = frame.scoreboard;
        self.env.hide_crosshair = frame.ui_active;
        self.env.mouse = frame.cursor;
        let view_team = sync_spectator_presentation(
            &mut self.env,
            snapshot.is_spectating,
            snapshot.chase_target,
            snapshot.local_team,
            snapshot.chase_team,
            snapshot.alive,
            snapshot.health,
            snapshot.armor,
        );
        self.fallback_free_fly = snapshot.is_spectating && snapshot.chase_target.is_none();
        self.fallback_spectator_label = if snapshot.is_spectating {
            if let (Some(_slot), Some(name)) =
                (snapshot.chase_target, snapshot.chase_target_name.as_deref())
            {
                Some(format!(
                    "CHASING {} (LMB: NEXT, RMB: FREE FLY, ESC: MENU)",
                    name
                ))
            } else {
                Some("SPECTATING - FREE FLY (LMB: CHASE, ESC: MENU)".to_owned())
            }
        } else {
            None
        };
        self.env.players = snapshot
            .players
            .iter()
            .map(|p| HudPlayer {
                id: p.slot as i32 + 1,
                name: p.name.clone(),
                team: match p.team {
                    Team::Alpha => qf_content::hud::constants::TEAM_ALPHA,
                    Team::Beta => qf_content::hud::constants::TEAM_BETA,
                    Team::Spectator => qf_content::hud::constants::TEAM_SPECTATOR,
                },
                origin: p.origin,
                alive: p.alive,
                is_self: p.is_local,
            })
            .collect();
        let eye = Vec3::from_array(snapshot.eye);
        self.env.teammate_markers = snapshot
            .players
            .iter()
            .filter(|p| !p.is_local && p.alive)
            .filter(|p| snapshot.chase_target != Some(p.slot))
            .filter(|p| view_team.is_some_and(Team::is_playing) && p.team == view_team.unwrap())
            .map(|p| world_overlays::TeammateMarker {
                origin: p.origin,
                is_carrier: false,
                occluded: map.trace_solid(eye, p.origin + Vec3::new(0.0, 0.0, 56.0)),
            })
            .collect();
        self.env.teammate_mvp =
            view_projection(snapshot.eye, frame.view_angles, frame.aspect, frame.fov_x);
        self.env.minimap_items = map
            .minimap_items(&snapshot.entity_assets)
            .into_iter()
            .map(|item| runtime::HudMiniMapItem {
                origin: item.origin,
                item_tag: item.item_tag,
            })
            .collect();
        self.env.minimap_icons = self.minimap_sites.clone();
        if let Some(bomb) = &snapshot.bomb_hud {
            let team = view_team;
            self.env.apply_bomb_state(&BombState {
                match_state: bomb.match_state.clone(),
                team,
                score_alpha: bomb.score[0] as i32,
                score_beta: bomb.score[1] as i32,
                clock_ms: bomb.clock_ms,
                alpha_alive: snapshot.team_alive_counts.0,
                beta_alive: snapshot.team_alive_counts.1,
                is_attacker: bomb.attacker,
                alive: bomb.alive,
                carrying: bomb.carrying,
                bomb: bomb.bomb.clone(),
                progress: bomb.progress,
            });
            if snapshot.is_spectating {
                if snapshot.chase_target.is_some() {
                    self.env
                        .set_vitals(snapshot.alive, snapshot.health, snapshot.armor);
                } else {
                    self.env.set_vitals(false, 0, 0);
                }
                self.env.real_team = qf_content::hud::constants::TEAM_SPECTATOR;
            } else {
                self.env
                    .set_vitals(snapshot.alive, snapshot.health, snapshot.armor);
            }
            if let Some(origin) = bomb.bomb_origin {
                self.env.minimap_icons.push(HudMiniMapIcon {
                    origin,
                    shader: if bomb.bomb == "carried" {
                        "gfx/hud/icons/vsay/gotoquad"
                    } else {
                        "gfx/hud/icons/drop/bomb"
                    }
                    .to_owned(),
                    size: 18.0,
                    color: [1.0; 4],
                });
            }
        }
        if let Some(inventory) = &snapshot.inventory {
            let weapon_snapshot = WeaponSnapshot::from_inventory(inventory);
            if weapon_snapshot.selected != self.last_selected_weapon
                && weapon_snapshot.selected.is_some()
            {
                self.env.tracker.trigger_weapon_cross();
                self.last_selected_weapon = weapon_snapshot.selected;
            }
            self.weapon_hud.snapshot = Some(weapon_snapshot.clone());
            self.env.set_weapon_snapshot(weapon_snapshot);
        } else {
            self.weapon_hud.snapshot = None;
        }
        self.env.crosshair = runtime::HudCrosshair {
            shape: self.layout.crosshair,
            color: self
                .layout
                .get(layout::CROSSHAIR)
                .color
                .unwrap_or(crosshair::DEFAULT_COLOR),
        };
        if let Some(step) = step_output {
            for event in &step.events.pickup_events {
                match event {
                    qf_sim::combat::pickups::PickupEvent::PickedUp { pickup, item, .. } => {
                        if let Some(hud_item) =
                            qf_content::items::item_by_classname(item.def().classname)
                        {
                            self.env.tracker.record_pickup(hud_item.tag, frame.now_secs);
                            self.env.tracker.item_timers.push(ItemTimer {
                                item_tag: hud_item.tag,
                                remaining_secs: item.def().respawn_ms as f32 / 1000.0,
                                location_id: *pickup as i32,
                                team: 0,
                            });
                        }
                    }
                    qf_sim::combat::pickups::PickupEvent::Respawned { pickup, .. } => {
                        self.env
                            .tracker
                            .item_timers
                            .retain(|timer| timer.location_id != *pickup as i32);
                    }
                }
            }
            for kill in &step.kills {
                let attacker = kill
                    .attacker
                    .and_then(|id| snapshot.players.iter().find(|p| p.slot == id))
                    .map(|p| p.name.clone());
                let attacker_team = kill
                    .attacker
                    .and_then(|id| snapshot.players.iter().find(|p| p.slot == id))
                    .map_or(0, |p| match p.team {
                        Team::Alpha => qf_content::hud::constants::TEAM_ALPHA,
                        Team::Beta => qf_content::hud::constants::TEAM_BETA,
                        Team::Spectator => qf_content::hud::constants::TEAM_SPECTATOR,
                    });
                let victim = snapshot
                    .players
                    .iter()
                    .find(|p| p.slot == kill.victim)
                    .map(|p| p.name.clone())
                    .unwrap_or_else(|| format!("PLAYER {}", kill.victim + 1));
                let victim_team = snapshot
                    .players
                    .iter()
                    .find(|p| p.slot == kill.victim)
                    .map_or(0, |p| match p.team {
                        Team::Alpha => qf_content::hud::constants::TEAM_ALPHA,
                        Team::Beta => qf_content::hud::constants::TEAM_BETA,
                        Team::Spectator => qf_content::hud::constants::TEAM_SPECTATOR,
                    });
                self.env.tracker.record_kill(
                    attacker,
                    attacker_team,
                    victim,
                    victim_team,
                    runtime::weapon_id_to_tag(kill.weapon),
                    frame.now_secs,
                );
            }
        }
    }

    pub fn build_canvas<'a>(
        &'a mut self,
        screen: &Screen,
        spectating: bool,
        bomb_hud: Option<&BombHud>,
        ui_active: bool,
        draw_overlays: impl FnOnce(&Screen, &mut Canvas),
    ) -> &'a Canvas {
        self.canvas.clear();
        self.env.vid_width = screen.width;
        self.env.vid_height = screen.height;
        let program = if spectating {
            self.spec_hud.as_ref().or(self.regular_hud.as_ref())
        } else {
            self.regular_hud.as_ref()
        };
        if let Some(program) = program {
            runtime::HudExecutor::execute_program(program, &self.env, &mut self.canvas);
            self.record.draw(screen, &mut self.canvas);
        } else {
            self.ups.draw(screen, &mut self.canvas);
            self.fps.draw(screen, &mut self.canvas);
            self.record.draw(screen, &mut self.canvas);
            if !self.fallback_free_fly {
                self.weapon_hud.draw(screen, &mut self.canvas);
                if !ui_active {
                    self.crosshair.draw(screen, &mut self.canvas);
                }
            }
            if let Some(hud) = bomb_hud {
                bomb::draw_bomb_hud(hud, screen, &mut self.canvas);
            }
            if let Some(label) = &self.fallback_spectator_label {
                let pixel = 2.0 * screen.scale;
                let size = text_size(label.chars().count(), pixel);
                let x = (screen.width - size[0]) * 0.5;
                self.canvas.shadowed_text(
                    label,
                    [x, 180.0 * screen.scale],
                    pixel,
                    [1.0, 0.9, 0.3, 1.0],
                );
            }
        }
        draw_overlays(screen, &mut self.canvas);
        &self.canvas
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn beta_spectator_keeps_spectator_real_team_in_bomb_state() {
        let mut env = HudEnv::default();
        let view_team = sync_spectator_presentation(
            &mut env,
            true,
            Some(1),
            Team::Beta,
            Some(Team::Beta),
            true,
            100,
            50,
        );
        assert_eq!(view_team, Some(Team::Beta));
        assert_eq!(env.real_team, qf_content::hud::constants::TEAM_SPECTATOR);
        assert_eq!(env.team, qf_content::hud::constants::TEAM_BETA);
    }

    #[test]
    fn spectator_pmove_and_real_team_presentation() {
        let mut env = HudEnv::default();
        let view_team =
            sync_spectator_presentation(&mut env, true, None, Team::Beta, None, false, 0, 0);
        assert_eq!(view_team, None);
        assert_eq!(
            env.pmove_type,
            qf_content::hud::constants::PMOVE_TYPE_SPECTATOR
        );
        assert_eq!(env.real_team, qf_content::hud::constants::TEAM_SPECTATOR);
        assert_eq!(env.team, qf_content::hud::constants::TEAM_SPECTATOR);

        let view_team = sync_spectator_presentation(
            &mut env,
            true,
            Some(2),
            Team::Beta,
            Some(Team::Alpha),
            true,
            80,
            30,
        );
        assert_eq!(view_team, Some(Team::Alpha));
        assert_eq!(
            env.pmove_type,
            qf_content::hud::constants::PMOVE_TYPE_CHASECAM
        );
        assert_eq!(env.real_team, qf_content::hud::constants::TEAM_SPECTATOR);
        assert_eq!(env.team, qf_content::hud::constants::TEAM_ALPHA);
        assert_eq!(env.team_enemy, qf_content::hud::constants::TEAM_BETA);
        assert_eq!(env.chasing, 3);
    }

    #[test]
    fn help_text_clears_on_frames_without_announcements() {
        let mut env = HudEnv::default();
        let mut step = SessionStepOutput::default();
        step.announcements.push("ROUND START".into());

        sync_help_text(&mut env, Some(&step), 1.0);
        assert_eq!(env.help_text, "ROUND START");

        sync_help_text(&mut env, None, 2.0);
        assert!(env.help_text.is_empty());
    }
}
