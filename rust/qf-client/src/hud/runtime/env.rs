#![allow(clippy::manual_clamp, clippy::if_same_then_else)]
use std::collections::HashMap;

use qf_content::hud::constants::*;
use qf_content::hud::{HudStat, HudStatProvider};
use qf_content::items;
use qf_math::{Mat4, Vec3, ViewAngles};
use qf_sim::combat::items::ItemId as SimItemId;
use qf_sim::combat::{Team, WeaponId};

use crate::hud::crosshair::CrosshairShape;
use crate::hud::weapon::WeaponSnapshot;
use crate::hud::world_overlays::{MiniMapItem, MiniMapPlayer, TeammateMarker};

pub const IMG_NONE: i32 = 0;
pub const IMG_BOMB_CARRYING: i32 = 1;
pub const IMG_BOMB_DROP: i32 = 2;
pub const IMG_BOMB_CARRIER_TEAM: i32 = 3;
pub const IMG_READY: i32 = 4;
pub const IMG_SITE_A: i32 = 5;
pub const IMG_SITE_D: i32 = 8;
pub const IMG_FLAG_ALPHA: i32 = 9;
pub const IMG_FLAG_BETA: i32 = 10;

#[derive(Clone, Debug, PartialEq)]
pub struct HudToggles {
    pub show_fps: bool,
    pub show_speed: i32,
    pub show_pickup: bool,
    pub show_item_timers: bool,
    pub show_strafe: bool,
    pub show_pressed_keys: bool,
    pub show_obituaries: bool,
    pub show_awards: bool,
    pub show_timer: i32,
    pub show_pointed_player: i32,
    pub show_team_locations: bool,
    pub show_zoom_effect: bool,
    pub show_minimap: i32,
    pub show_teammates: i32,
    pub team_colors: [[f32; 4]; 2],
}

impl Default for HudToggles {
    fn default() -> Self {
        Self {
            show_fps: false,
            show_speed: 1,
            show_pickup: true,
            show_item_timers: true,
            show_strafe: false,
            show_pressed_keys: false,
            show_obituaries: true,
            show_awards: true,
            show_timer: 1,
            show_pointed_player: 1,
            show_team_locations: true,
            show_zoom_effect: true,
            show_minimap: 1,
            show_teammates: 2,
            team_colors: [[1.0, 0.2, 0.3, 1.0], [0.2, 0.85, 0.35, 1.0]],
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct VirtualImages {
    paths: HashMap<i32, String>,
    next_index: i32,
}

impl VirtualImages {
    pub fn new() -> Self {
        let mut images = Self::default();
        for (index, path) in [
            (IMG_BOMB_CARRYING, "gfx/bomb/carriericon"),
            (IMG_BOMB_DROP, "gfx/hud/icons/drop/bomb"),
            (IMG_BOMB_CARRIER_TEAM, "gfx/hud/icons/vsay/onoffense"),
            (IMG_READY, "gfx/hud/icons/vsay/yes"),
            (IMG_SITE_A, "gfx/hud/capture_a"),
            (IMG_SITE_A + 1, "gfx/hud/capture_b"),
            (IMG_SITE_A + 2, "gfx/hud/capture_c"),
            (IMG_SITE_D, "gfx/hud/capture_d"),
            (IMG_FLAG_ALPHA, "gfx/hud/icons/flags/iconflag_alpha"),
            (IMG_FLAG_BETA, "gfx/hud/icons/flags/iconflag_beta"),
        ] {
            images.paths.insert(index, path.into());
        }
        images.next_index = IMG_FLAG_BETA + 1;
        images
    }

    pub fn get(&self, index: i32) -> Option<&str> {
        self.paths.get(&index).map(String::as_str)
    }

    pub fn register_image(&mut self, path: impl Into<String>) -> i32 {
        let index = self.next_index;
        self.next_index += 1;
        self.paths.insert(index, path.into());
        index
    }

    pub fn insert(&mut self, index: i32, path: impl Into<String>) {
        self.paths.insert(index, path.into());
        self.next_index = self.next_index.max(index + 1);
    }
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct VirtualConfigStrings {
    entries: HashMap<i32, String>,
}

impl VirtualConfigStrings {
    pub fn new() -> Self {
        Self {
            entries: HashMap::from([
                (TEAM_SPECTATOR_NAME, "SPECTATORS".into()),
                (TEAM_PLAYERS_NAME, "PLAYERS".into()),
                (TEAM_ALPHA_NAME, "ALPHA".into()),
                (TEAM_BETA_NAME, "BETA".into()),
                (100, String::new()),
                (101, String::new()),
                (102, String::new()),
                (103, String::new()),
            ]),
        }
    }

    pub fn get(&self, index: i32) -> &str {
        self.entries.get(&index).map(String::as_str).unwrap_or("")
    }

    pub fn set(&mut self, index: i32, value: impl Into<String>) {
        self.entries.insert(index, value.into());
    }

    pub fn register_location(&mut self, location_id: i32, name: impl Into<String>) {
        self.set(location_id, name);
    }
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct HudKeyState {
    pub forward: bool,
    pub backward: bool,
    pub left: bool,
    pub right: bool,
    pub fire: bool,
    pub jump: bool,
    pub crouch: bool,
    pub special: bool,
}

#[derive(Clone, Debug, PartialEq)]
pub struct ItemTimer {
    pub item_tag: i32,
    pub remaining_secs: f32,
    pub location_id: i32,
    pub team: i32,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Obituary {
    pub attacker: Option<String>,
    pub attacker_team: i32,
    pub victim: String,
    pub victim_team: i32,
    pub weapon_tag: i32,
    pub recorded_at: f32,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Award {
    pub text: String,
    pub recorded_at: f32,
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct HudTracker {
    pub pickup_item: i32,
    pub pickup_at: f32,
    pub pickup_clock: String,
    pub obituaries: Vec<Obituary>,
    pub awards: Vec<Award>,
    pub damage_top: f32,
    pub damage_right: f32,
    pub damage_bottom: f32,
    pub damage_left: f32,
    pub weapon_cross_ms: f32,
    pub item_timers: Vec<ItemTimer>,
    pub acceleration: f32,
    pub strafe_angle: f32,
    pub diff_angle: f32,
    pub previous_speed: f32,
    pub keys: HudKeyState,
}

impl HudTracker {
    pub fn record_pickup(&mut self, item_tag: i32, now_secs: f32) {
        self.pickup_item = item_tag;
        self.pickup_at = now_secs;
        let total = now_secs.max(0.0) as i64;
        self.pickup_clock = format!("{:02}:{:02}", total / 60, total % 60);
    }

    pub fn record_kill(
        &mut self,
        attacker: Option<String>,
        attacker_team: i32,
        victim: String,
        victim_team: i32,
        weapon_tag: i32,
        now_secs: f32,
    ) {
        self.obituaries.push(Obituary {
            attacker,
            attacker_team,
            victim,
            victim_team,
            weapon_tag,
            recorded_at: now_secs,
        });
        if self.obituaries.len() > 8 {
            let excess = self.obituaries.len() - 8;
            self.obituaries.drain(..excess);
        }
    }

    pub fn record_award(&mut self, text: String, now_secs: f32) {
        self.awards.push(Award {
            text,
            recorded_at: now_secs,
        });
    }

    pub fn record_damage(
        &mut self,
        eye: Vec3,
        view_angles: [f32; 3],
        from_origin: Option<Vec3>,
        damage: f32,
    ) {
        let Some(origin) = from_origin else { return };
        let delta = origin - eye;
        if delta.length_xy() <= f32::EPSILON {
            self.damage_top = 1000.0f32.min(damage.max(0.0));
            return;
        }
        let yaw = qf_math::ViewAngles::from_array(view_angles).yaw;
        let attack_angle = delta.y.atan2(delta.x).to_degrees();
        let angle = (attack_angle - yaw + 180.0).rem_euclid(360.0) - 180.0;
        let amount = damage.max(0.0).min(1000.0);
        if angle.abs() <= 45.0 {
            self.damage_top = amount;
        } else if angle > 45.0 && angle < 135.0 {
            self.damage_left = amount;
        } else if angle < -45.0 && angle > -135.0 {
            self.damage_right = amount;
        } else {
            self.damage_bottom = amount;
        }
    }

    pub fn trigger_weapon_cross(&mut self) {
        self.weapon_cross_ms = 600.0;
    }

    pub fn update_strafe(&mut self, velocity: Vec3, view_angles: [f32; 3], dt: f32) {
        let speed = velocity.length_xy();
        let speed_angle = if speed > f32::EPSILON {
            velocity.y.atan2(velocity.x).to_degrees().rem_euclid(360.0)
        } else {
            view_angles[1].rem_euclid(360.0)
        };
        let yaw = view_angles[1].rem_euclid(360.0);
        let strafe = (speed_angle - yaw + 180.0).rem_euclid(360.0) - 180.0;
        let desired = (-yaw + 90.0 + 180.0).rem_euclid(360.0) - 180.0;
        self.strafe_angle = (strafe * 100.0).clamp(-18_000.0, 18_000.0);
        self.diff_angle = ((strafe - desired) * 100.0).clamp(-18_000.0, 18_000.0);
        self.acceleration = if dt > 0.0 {
            (speed - self.previous_speed) / dt
        } else {
            0.0
        };
        self.previous_speed = speed;
    }

    pub fn update(&mut self, now_secs: f32, dt: f32) {
        if now_secs - self.pickup_at >= 3.0 {
            self.pickup_item = 0;
        }
        self.obituaries
            .retain(|entry| now_secs - entry.recorded_at < 5.0);
        self.awards
            .retain(|award| now_secs - award.recorded_at < 3.0);
        self.damage_top = (self.damage_top - dt * 1000.0).max(0.0);
        self.damage_right = (self.damage_right - dt * 1000.0).max(0.0);
        self.damage_bottom = (self.damage_bottom - dt * 1000.0).max(0.0);
        self.damage_left = (self.damage_left - dt * 1000.0).max(0.0);
        self.weapon_cross_ms = (self.weapon_cross_ms - dt * 1000.0).max(0.0);
        for timer in &mut self.item_timers {
            timer.remaining_secs = (timer.remaining_secs - dt).max(0.0);
        }
        self.item_timers.retain(|timer| timer.remaining_secs > 0.0);
        self.item_timers
            .sort_by(|a, b| a.remaining_secs.total_cmp(&b.remaining_secs));
        self.item_timers.truncate(8);
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct HudPlayer {
    pub id: i32,
    pub name: String,
    pub team: i32,
    pub origin: Vec3,
    pub alive: bool,
    pub is_self: bool,
}

#[derive(Clone, Debug, PartialEq)]
pub struct HudMiniMapItem {
    pub origin: Vec3,
    pub item_tag: i32,
}

#[derive(Clone, Debug, PartialEq)]
pub struct HudMiniMapIcon {
    pub origin: Vec3,
    pub shader: String,
    pub size: f32,
    pub color: [f32; 4],
}

#[derive(Clone, Debug, PartialEq)]
pub struct HudCrosshair {
    pub shape: CrosshairShape,
    pub color: [f32; 4],
}

impl Default for HudCrosshair {
    fn default() -> Self {
        Self {
            shape: CrosshairShape::default(),
            color: crate::hud::crosshair::DEFAULT_COLOR,
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct BombState {
    pub match_state: String,
    pub team: Option<Team>,
    pub score_alpha: i32,
    pub score_beta: i32,
    pub clock_ms: i64,
    pub alpha_alive: i32,
    pub beta_alive: i32,
    pub is_attacker: bool,
    pub alive: bool,
    pub carrying: bool,
    pub bomb: String,
    pub progress: f32,
}

#[derive(Clone, Debug)]
pub struct HudEnv {
    pub toggles: HudToggles,
    pub images: VirtualImages,
    pub config_strings: VirtualConfigStrings,
    pub tracker: HudTracker,
    pub vid_width: f32,
    pub vid_height: f32,
    pub fps: f32,
    pub time_secs: f32,
    pub dt: f32,
    pub clock_ms: i64,
    pub match_state: i32,
    pub match_duration: i32,
    pub team: i32,
    pub team_enemy: i32,
    pub real_team: i32,
    pub team_based: i32,
    pub individual: i32,
    pub score: i32,
    pub team_alpha_score: i32,
    pub team_beta_score: i32,
    pub health: i32,
    pub armor: i32,
    pub armor_item: i32,
    pub alive: bool,
    pub chasing: i32,
    pub pmove_type: i32,
    pub stunned: bool,
    pub zoom: bool,
    pub instagib: bool,
    pub instant_respawn: bool,
    pub race: bool,
    pub paused: bool,
    pub demo_playing: bool,
    pub scoreboard: bool,
    pub hide_crosshair: bool,
    pub chat_mode: bool,
    pub quick_menu: bool,
    pub tutorial: bool,
    pub soft_keyboard: bool,
    pub download_in_progress: bool,
    pub download_percent: f32,
    pub overtime: i32,
    pub respawn_time: f32,
    pub time_self: f32,
    pub time_alpha: f32,
    pub time_beta: f32,
    pub time_best: f32,
    pub time_record: f32,
    pub powerup_quad_time: f32,
    pub powerup_regen_time: f32,
    pub powerup_warshell_time: f32,
    pub weapon_snapshot: Option<WeaponSnapshot>,
    pub weapon_item: i32,
    pub ammo_item: i32,
    pub ammo: i32,
    pub weak_ammo: i32,
    pub pending_weapon: i32,
    pub instagun_charging: bool,
    pub instagun_charge: i32,
    pub weapon_count: i32,
    pub velocity: Vec3,
    pub eye: Vec3,
    pub view_angles: [f32; 3],
    pub move_angle: f32,
    pub mouse: [f32; 2],
    pub image_self: i32,
    pub image_other: i32,
    pub image_alpha: i32,
    pub image_beta: i32,
    pub image_drop_item: i32,
    pub image_class_action1: i32,
    pub image_class_action2: i32,
    pub progress_self: i32,
    pub progress_other: i32,
    pub progress_alpha: i32,
    pub progress_beta: i32,
    pub pointed_player: i32,
    pub pointed_team_player: i32,
    pub players: Vec<HudPlayer>,
    pub map_name: String,
    pub world_mins: Vec3,
    pub world_maxs: Vec3,
    pub has_minimap_texture: bool,
    pub minimap_items: Vec<HudMiniMapItem>,
    pub minimap_icons: Vec<HudMiniMapIcon>,
    pub teammate_markers: Vec<TeammateMarker>,
    pub teammate_mvp: Mat4,
    pub crosshair: HudCrosshair,
    pub help_text: String,
    pub pointing_text: String,
    pub team_info_text: String,
    pub chat_text: String,
    pub net_icon: String,
    pub stats: HashMap<HudStat, f32>,
}

impl Default for HudEnv {
    fn default() -> Self {
        Self {
            toggles: HudToggles::default(),
            images: VirtualImages::new(),
            config_strings: VirtualConfigStrings::new(),
            tracker: HudTracker::default(),
            vid_width: 800.0,
            vid_height: 600.0,
            fps: 0.0,
            time_secs: 0.0,
            dt: 0.0,
            clock_ms: 0,
            match_state: MATCH_STATE_NONE,
            match_duration: 0,
            team: TEAM_SPECTATOR,
            team_enemy: TEAM_SPECTATOR,
            real_team: TEAM_SPECTATOR,
            team_based: 0,
            individual: 1,
            score: 0,
            team_alpha_score: 0,
            team_beta_score: 0,
            health: NOTSET,
            armor: 0,
            armor_item: 0,
            alive: false,
            chasing: NOTSET,
            pmove_type: PMOVE_TYPE_NORMAL,
            stunned: false,
            zoom: false,
            instagib: false,
            instant_respawn: false,
            race: false,
            paused: false,
            demo_playing: false,
            scoreboard: false,
            hide_crosshair: false,
            chat_mode: false,
            quick_menu: false,
            tutorial: false,
            soft_keyboard: false,
            download_in_progress: false,
            download_percent: 0.0,
            overtime: 0,
            respawn_time: 0.0,
            time_self: NOTSET as f32,
            time_alpha: NOTSET as f32,
            time_beta: NOTSET as f32,
            time_best: NOTSET as f32,
            time_record: NOTSET as f32,
            powerup_quad_time: 0.0,
            powerup_regen_time: 0.0,
            powerup_warshell_time: 0.0,
            weapon_snapshot: None,
            weapon_item: 0,
            ammo_item: 0,
            ammo: 0,
            weak_ammo: 0,
            pending_weapon: 0,
            instagun_charging: false,
            instagun_charge: 0,
            weapon_count: 0,
            velocity: Vec3::ZERO,
            eye: Vec3::ZERO,
            view_angles: [0.0; 3],
            move_angle: 0.0,
            mouse: [0.0; 2],
            image_self: 0,
            image_other: 0,
            image_alpha: 0,
            image_beta: 0,
            image_drop_item: 0,
            image_class_action1: 0,
            image_class_action2: 0,
            progress_self: 0,
            progress_other: 0,
            progress_alpha: 0,
            progress_beta: 0,
            pointed_player: 0,
            pointed_team_player: 0,
            players: Vec::new(),
            map_name: String::new(),
            world_mins: Vec3::ZERO,
            world_maxs: Vec3::splat(1.0),
            has_minimap_texture: false,
            minimap_items: Vec::new(),
            minimap_icons: Vec::new(),
            teammate_markers: Vec::new(),
            teammate_mvp: Mat4::IDENTITY,
            crosshair: HudCrosshair::default(),
            help_text: String::new(),
            pointing_text: String::new(),
            team_info_text: String::new(),
            chat_text: String::new(),
            net_icon: String::new(),
            stats: HashMap::new(),
        }
    }
}

impl HudEnv {
    pub fn new(width: f32, height: f32) -> Self {
        Self {
            vid_width: width.max(1.0),
            vid_height: height.max(1.0),
            ..Self::default()
        }
    }

    pub fn apply_bomb_state(&mut self, state: &BombState) {
        self.match_state = match state.match_state.as_str() {
            "warmup" => MATCH_STATE_WARMUP,
            "countdown" => MATCH_STATE_COUNTDOWN,
            "playing" => MATCH_STATE_PLAYTIME,
            "postmatch" => MATCH_STATE_POSTMATCH,
            _ => MATCH_STATE_PLAYTIME,
        };
        self.team = match state.team {
            Some(Team::Alpha) => TEAM_ALPHA,
            Some(Team::Beta) => TEAM_BETA,
            Some(Team::Spectator) | None => TEAM_SPECTATOR,
        };
        self.team_enemy = match state.team {
            Some(Team::Alpha) => TEAM_BETA,
            Some(Team::Beta) => TEAM_ALPHA,
            Some(Team::Spectator) | None => TEAM_SPECTATOR,
        };
        self.real_team = self.team;
        self.team_alpha_score = state.score_alpha;
        self.team_beta_score = state.score_beta;
        self.team_based = 1;
        self.individual = 0;
        self.clock_ms = state.clock_ms;
        self.alive = state.alive;
        self.config_strings.set(100, state.alpha_alive.to_string());
        self.config_strings.set(101, state.beta_alive.to_string());
        self.image_self = 0;
        self.image_drop_item = 0;
        self.progress_self = 0;
        self.progress_alpha = 0;
        self.progress_beta = 0;
        let progress = (state.progress * 100.0).round().clamp(0.0, 100.0) as i32;
        let active = state.alive
            && ((matches!(state.bomb.as_str(), "planting" | "planted") && state.is_attacker)
                || (state.bomb == "armed" && !state.is_attacker));
        if active {
            self.progress_self = progress;
        }
        if matches!(state.bomb.as_str(), "planting" | "planted" | "armed") {
            if state.is_attacker {
                self.progress_alpha = if state.team == Some(Team::Alpha) {
                    progress
                } else {
                    0
                };
                self.progress_beta = if state.team == Some(Team::Beta) {
                    progress
                } else {
                    0
                };
            } else if state.bomb == "armed" {
                self.progress_alpha = if state.team == Some(Team::Alpha) {
                    progress
                } else {
                    0
                };
                self.progress_beta = if state.team == Some(Team::Beta) {
                    progress
                } else {
                    0
                };
            }
        }
        if state.bomb == "carried" && state.carrying {
            self.image_self = IMG_BOMB_CARRYING;
            self.image_drop_item = IMG_BOMB_DROP;
        }
    }

    pub fn set_vitals(&mut self, alive: bool, health: i32, armor: i32) {
        self.alive = alive;
        if alive {
            self.health = health;
            self.armor = armor;
            self.armor_item = items::armor_tag_for_count(armor as f32);
        } else {
            self.health = NOTSET;
            self.armor = 0;
            self.armor_item = 0;
            self.weapon_item = 0;
        }
    }

    pub fn update_frame(&mut self, now_secs: f32, dt: f32) {
        self.time_secs = now_secs;
        self.dt = dt.max(0.0);
        self.tracker
            .update_strafe(self.velocity, self.view_angles, self.dt);
        self.tracker.update(now_secs, self.dt);
    }

    pub fn set_weapon_snapshot(&mut self, snapshot: WeaponSnapshot) {
        self.weapon_item = snapshot
            .selected
            .map(weapon_id_to_tag)
            .unwrap_or(items::WEAP_NONE);
        self.pending_weapon = self.weapon_item;
        self.ammo = snapshot.selected_ammo().unwrap_or(0) as i32;
        self.ammo_item = self.weapon_item + items::AMMO_GUNBLADE - items::WEAP_GUNBLADE;
        self.weapon_count = snapshot.slots.len() as i32;
        self.weapon_snapshot = Some(snapshot);
    }

    pub fn player(&self, one_based_id: i32) -> Option<&HudPlayer> {
        if one_based_id <= 0 {
            return None;
        }
        self.players
            .iter()
            .find(|player| player.id == one_based_id)
            .or_else(|| self.players.get((one_based_id - 1) as usize))
    }

    pub fn set_stat(&mut self, stat: HudStat, value: f32) {
        self.stats.insert(stat, value);
    }

    pub fn minimap_players(&self) -> Vec<MiniMapPlayer<'_>> {
        self.players
            .iter()
            .map(|player| MiniMapPlayer {
                origin: player.origin,
                team: player.team,
                is_self: player.is_self,
                name: &player.name,
            })
            .collect()
    }

    pub fn minimap_items(&self) -> Vec<MiniMapItem<'_>> {
        self.minimap_items
            .iter()
            .filter_map(|entry| {
                let item = items::item_by_tag(entry.item_tag)?;
                Some(MiniMapItem {
                    origin: entry.origin,
                    icon: item.icon?,
                    short_name: item.short_name,
                })
            })
            .collect()
    }

    pub fn low_ammo(&self) -> bool {
        self.ammo < weapon_low_ammo_threshold(self.weapon_item)
    }
}

impl HudStatProvider for HudEnv {
    fn stat(&self, stat: HudStat) -> f32 {
        if let Some(value) = self.stats.get(&stat) {
            return *value;
        }
        let bool_number = |value: bool| value as i32 as f32;
        match stat {
            HudStat::Acceleration => self.tracker.acceleration,
            HudStat::Ammo => self.ammo as f32,
            HudStat::Armor => self.armor as f32,
            HudStat::ArmorItem => self.armor_item as f32,
            HudStat::Chasing => self.chasing as f32,
            HudStat::ChatMode => bool_number(self.chat_mode),
            HudStat::DamageIndicatorBottom => self.tracker.damage_bottom,
            HudStat::DamageIndicatorLeft => self.tracker.damage_left,
            HudStat::DamageIndicatorRight => self.tracker.damage_right,
            HudStat::DamageIndicatorTop => self.tracker.damage_top,
            HudStat::DiffAngle => self.tracker.diff_angle,
            HudStat::DownloadInProgress => bool_number(self.download_in_progress),
            HudStat::DownloadPercent => self.download_percent,
            HudStat::Fps => self.fps,
            HudStat::Health => self.health as f32,
            HudStat::ImageAlpha => self.image_alpha as f32,
            HudStat::ImageBeta => self.image_beta as f32,
            HudStat::ImageClassAction1 => self.image_class_action1 as f32,
            HudStat::ImageClassAction2 => self.image_class_action2 as f32,
            HudStat::ImageDropItem => self.image_drop_item as f32,
            HudStat::ImageOther => self.image_other as f32,
            HudStat::ImageSelf => self.image_self as f32,
            HudStat::Individual => self.individual as f32,
            HudStat::Instagib => bool_number(self.instagib),
            HudStat::InstantRespawn => bool_number(self.instant_respawn),
            HudStat::ItemTimer0 => item_timer_value(&self.tracker, 0, |t| t.item_tag as f32),
            HudStat::ItemTimer0Count => item_timer_value(&self.tracker, 0, |t| t.remaining_secs),
            HudStat::ItemTimer0Location => {
                item_timer_value(&self.tracker, 0, |t| t.location_id as f32)
            }
            HudStat::ItemTimer0Team => item_timer_value(&self.tracker, 0, |t| t.team as f32),
            HudStat::ItemTimer1 => item_timer_value(&self.tracker, 1, |t| t.item_tag as f32),
            HudStat::ItemTimer1Count => item_timer_value(&self.tracker, 1, |t| t.remaining_secs),
            HudStat::ItemTimer1Location => {
                item_timer_value(&self.tracker, 1, |t| t.location_id as f32)
            }
            HudStat::ItemTimer1Team => item_timer_value(&self.tracker, 1, |t| t.team as f32),
            HudStat::ItemTimer2 => item_timer_value(&self.tracker, 2, |t| t.item_tag as f32),
            HudStat::ItemTimer2Count => item_timer_value(&self.tracker, 2, |t| t.remaining_secs),
            HudStat::ItemTimer2Location => {
                item_timer_value(&self.tracker, 2, |t| t.location_id as f32)
            }
            HudStat::ItemTimer2Team => item_timer_value(&self.tracker, 2, |t| t.team as f32),
            HudStat::ItemTimer3 => item_timer_value(&self.tracker, 3, |t| t.item_tag as f32),
            HudStat::ItemTimer3Count => item_timer_value(&self.tracker, 3, |t| t.remaining_secs),
            HudStat::ItemTimer3Location => {
                item_timer_value(&self.tracker, 3, |t| t.location_id as f32)
            }
            HudStat::ItemTimer3Team => item_timer_value(&self.tracker, 3, |t| t.team as f32),
            HudStat::ItemTimer4 => item_timer_value(&self.tracker, 4, |t| t.item_tag as f32),
            HudStat::ItemTimer4Count => item_timer_value(&self.tracker, 4, |t| t.remaining_secs),
            HudStat::ItemTimer4Location => {
                item_timer_value(&self.tracker, 4, |t| t.location_id as f32)
            }
            HudStat::ItemTimer4Team => item_timer_value(&self.tracker, 4, |t| t.team as f32),
            HudStat::ItemTimer5 => item_timer_value(&self.tracker, 5, |t| t.item_tag as f32),
            HudStat::ItemTimer5Count => item_timer_value(&self.tracker, 5, |t| t.remaining_secs),
            HudStat::ItemTimer5Location => {
                item_timer_value(&self.tracker, 5, |t| t.location_id as f32)
            }
            HudStat::ItemTimer5Team => item_timer_value(&self.tracker, 5, |t| t.team as f32),
            HudStat::ItemTimer6 => item_timer_value(&self.tracker, 6, |t| t.item_tag as f32),
            HudStat::ItemTimer6Count => item_timer_value(&self.tracker, 6, |t| t.remaining_secs),
            HudStat::ItemTimer6Location => {
                item_timer_value(&self.tracker, 6, |t| t.location_id as f32)
            }
            HudStat::ItemTimer6Team => item_timer_value(&self.tracker, 6, |t| t.team as f32),
            HudStat::ItemTimer7 => item_timer_value(&self.tracker, 7, |t| t.item_tag as f32),
            HudStat::ItemTimer7Count => item_timer_value(&self.tracker, 7, |t| t.remaining_secs),
            HudStat::ItemTimer7Location => {
                item_timer_value(&self.tracker, 7, |t| t.location_id as f32)
            }
            HudStat::ItemTimer7Team => item_timer_value(&self.tracker, 7, |t| t.team as f32),
            HudStat::LowAmmo => weapon_low_ammo_threshold(self.weapon_item) as f32,
            HudStat::MatchState => self.match_state as f32,
            HudStat::MessageAlpha => 100.0,
            HudStat::MessageBeta => 101.0,
            HudStat::MessageOther => 103.0,
            HudStat::MessageSelf => 102.0,
            HudStat::PickupItem => {
                if self.toggles.show_pickup {
                    self.tracker.pickup_item as f32
                } else {
                    0.0
                }
            }
            HudStat::PmoveType => self.pmove_type as f32,
            HudStat::PendingWeapon => self.pending_weapon as f32,
            HudStat::AmmoItem => self.ammo_item as f32,
            HudStat::WeakAmmo => self.weak_ammo as f32,
            HudStat::RespawnTime => self.respawn_time,
            HudStat::PointedPlayer => self.pointed_player as f32,
            HudStat::PointedTeamPlayer => self.pointed_team_player as f32,
            HudStat::SpeedVertical => self.velocity.z,
            HudStat::MatchDuration => self.match_duration as f32,
            HudStat::Overtime => self.overtime as f32,
            HudStat::Paused => bool_number(self.paused),
            HudStat::DemoPlaying => bool_number(self.demo_playing),
            HudStat::MoveAngle => self.move_angle,
            HudStat::MouseX => self.mouse[0],
            HudStat::MouseY => self.mouse[1],
            HudStat::ShowObituaries => bool_number(self.toggles.show_obituaries),
            HudStat::ShowPointedPlayer => self.toggles.show_pointed_player as f32,
            HudStat::ShowPressedKeys => bool_number(self.toggles.show_pressed_keys),
            HudStat::ShowTeamLocations => bool_number(self.toggles.show_team_locations),
            HudStat::ShowTimer => self.toggles.show_timer as f32,
            HudStat::ShowAwards => bool_number(self.toggles.show_awards),
            HudStat::ShowRSpeeds => 0.0,
            HudStat::PowerupQuadTime => self.powerup_quad_time,
            HudStat::PowerupRegenTime => self.powerup_regen_time,
            HudStat::PowerupWarshellTime => self.powerup_warshell_time,
            HudStat::ProgressAlpha => self.progress_alpha as f32,
            HudStat::ProgressBeta => self.progress_beta as f32,
            HudStat::ProgressOther => self.progress_other as f32,
            HudStat::ProgressSelf => self.progress_self as f32,
            HudStat::QuickMenu => bool_number(self.quick_menu),
            HudStat::Race => bool_number(self.race),
            HudStat::RealTeam => self.real_team as f32,
            HudStat::Score => self.score as f32,
            HudStat::Scoreboard => bool_number(self.scoreboard),
            HudStat::ShowFps => bool_number(self.toggles.show_fps),
            HudStat::ShowItemTimers => bool_number(self.toggles.show_item_timers),
            HudStat::ShowPickup => bool_number(self.toggles.show_pickup),
            HudStat::ShowSpeed => self.toggles.show_speed as f32,
            HudStat::ShowStrafe => bool_number(self.toggles.show_strafe),
            HudStat::ShowTouchMoveDir => 0.0,
            HudStat::ShowZoomEffect => bool_number(self.toggles.show_zoom_effect),
            HudStat::SoftKeyboard => bool_number(self.soft_keyboard),
            HudStat::Speed => self.velocity.length_xy(),
            HudStat::StrafeAngle => self.tracker.strafe_angle,
            HudStat::Stunned => bool_number(self.stunned),
            HudStat::Team => self.team as f32,
            HudStat::TeamAlphaScore => self.team_alpha_score as f32,
            HudStat::TeamBetaScore => self.team_beta_score as f32,
            HudStat::TeamEnemy => self.team_enemy as f32,
            HudStat::TeamBased => self.team_based as f32,
            HudStat::TimeAlpha => self.time_alpha,
            HudStat::TimeBest => self.time_best,
            HudStat::TimeBeta => self.time_beta,
            HudStat::TimeRecord => self.time_record,
            HudStat::TimeSelf => self.time_self,
            HudStat::TouchAttack => bool_number(self.tracker.keys.fire),
            HudStat::TouchFlip => 0.0,
            HudStat::TouchMoveDir => 0.0,
            HudStat::TouchScale => 1.0,
            HudStat::TouchSpecial => bool_number(self.tracker.keys.special),
            HudStat::TouchUpMove => 0.0,
            HudStat::Tutorial => bool_number(self.tutorial),
            HudStat::VidHeight => self.vid_height,
            HudStat::VidWidth => self.vid_width,
            HudStat::WeaponCount => self.weapon_count as f32,
            HudStat::WeaponItem => self.weapon_item as f32,
            HudStat::Zoom => bool_number(self.zoom),
        }
    }
}

pub fn weapon_low_ammo_threshold(weapon_tag: i32) -> i32 {
    match weapon_tag {
        items::WEAP_GUNBLADE | items::WEAP_NONE | items::WEAP_INSTAGUN => 0,
        items::WEAP_MACHINEGUN | items::WEAP_LASERGUN => 50,
        items::WEAP_PLASMAGUN => 30,
        items::WEAP_RIOTGUN
        | items::WEAP_GRENADELAUNCHER
        | items::WEAP_ROCKETLAUNCHER
        | items::WEAP_ELECTROBOLT
        | items::WEAP_SHOCKWAVE => 5,
        _ => 0,
    }
}
fn item_timer_value(
    tracker: &HudTracker,
    index: usize,
    select: impl FnOnce(&ItemTimer) -> f32,
) -> f32 {
    tracker.item_timers.get(index).map(select).unwrap_or(0.0)
}

pub fn weapon_id_to_tag(weapon: WeaponId) -> i32 {
    weapon.index() as i32 + WEAP_GUNBLADE
}

pub fn tag_to_weapon_id(tag: i32) -> Option<WeaponId> {
    let index = usize::try_from(tag - WEAP_GUNBLADE).ok()?;
    WeaponId::ALL.get(index).copied()
}

pub fn item_id_to_tag(item: SimItemId) -> i32 {
    items::item_by_classname(item.def().classname)
        .map(|def| def.tag)
        .unwrap_or(0)
}

pub fn view_forward(angles: [f32; 3]) -> Vec3 {
    ViewAngles::from_array(angles).forward()
}
