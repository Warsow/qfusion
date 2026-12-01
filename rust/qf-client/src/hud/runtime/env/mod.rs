use std::collections::HashMap;

use qf_content::hud::HudStat;
use qf_content::hud::constants::*;
use qf_content::items;
use qf_math::{Mat4, Vec3};
use qf_sim::combat::Team;

use crate::hud::crosshair::CrosshairShape;
use crate::hud::weapon::WeaponSnapshot;
use crate::hud::world_overlays::{MiniMapItem, MiniMapPlayer, TeammateMarker};

pub mod stats;
pub mod tracker;

pub use stats::{
    IMG_BOMB_CARRIER_TEAM, IMG_BOMB_CARRYING, IMG_BOMB_DROP, IMG_FLAG_ALPHA, IMG_FLAG_BETA,
    IMG_NONE, IMG_READY, IMG_SITE_A, IMG_SITE_D, VirtualConfigStrings, VirtualImages,
    item_id_to_tag, tag_to_weapon_id, view_forward, weapon_id_to_tag, weapon_low_ammo_threshold,
};
pub use tracker::{Award, HudTracker, ItemTimer, Obituary};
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

    #[allow(clippy::if_same_then_else)]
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
