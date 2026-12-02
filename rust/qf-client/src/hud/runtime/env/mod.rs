//! HUD frame environment and transient presentation state.
//!
//! [`crate::hud::runtime::env::HudEnv`] is the script-facing snapshot passed to
//! [`HudExecutor`] and
//! [`qf_content::hud::HudStatProvider`]. It combines display dimensions, match and player state,
//! weapon/ammunition state, virtual images and config strings, transient tracker
//! data, and override values for [`qf_content::hud::HudStat`] expressions. The environment is
//! mutable: callers use its setters and frame-update methods to synchronize it,
//! while scripts and render helpers read it without mutating it.
//!
//! Pixel-valued fields use canvas pixels. Times in this module are generally
//! seconds, except fields whose names explicitly say milliseconds (`*_ms` and
//! `clock_ms`). Team and match identifiers use the integer constants re-exported
//! from `qf_content::hud::constants`.

use std::collections::HashMap;

use qf_content::hud::HudStat;
use qf_content::hud::constants::*;
use qf_content::items;
use qf_math::{Mat4, Vec3};
use qf_sim::combat::Team;

use crate::hud::crosshair::CrosshairShape;
use crate::hud::weapon::WeaponSnapshot;
use crate::hud::world_overlays::{MiniMapItem, MiniMapPlayer, TeammateMarker};

/// Virtual images, config strings, and HUD stat conversion.
pub mod stats;
/// Transient pickup, obituary, award, damage, and movement tracking.
pub mod tracker;

pub use stats::{
    IMG_BOMB_CARRIER_TEAM, IMG_BOMB_CARRYING, IMG_BOMB_DROP, IMG_FLAG_ALPHA, IMG_FLAG_BETA,
    IMG_NONE, IMG_READY, IMG_SITE_A, IMG_SITE_D, VirtualConfigStrings, VirtualImages,
    item_id_to_tag, tag_to_weapon_id, view_forward, weapon_id_to_tag, weapon_low_ammo_threshold,
};
pub use tracker::{Award, HudTracker, ItemTimer, Obituary};
/// Presentation switches and team-color palette used while rendering the HUD.
#[derive(Clone, Debug, PartialEq)]
pub struct HudToggles {
    /// Whether FPS presentation is enabled.
    pub show_fps: bool,
    /// Speed-display mode supplied by the host; `0` disables it and nonzero
    /// values select the implementation's supported presentation mode.
    pub show_speed: i32,
    /// Whether transient pickup presentation is enabled.
    pub show_pickup: bool,
    /// Whether item timers are rendered.
    pub show_item_timers: bool,
    /// Whether strafe presentation is enabled.
    pub show_strafe: bool,
    /// Whether current key states are drawn.
    pub show_pressed_keys: bool,
    /// Whether tracked obituaries are rendered.
    pub show_obituaries: bool,
    /// Whether tracked awards are rendered.
    pub show_awards: bool,
    /// Match timer display mode; `0` disables the timer and nonzero enables it.
    pub show_timer: i32,
    /// Pointed-player presentation mode; `0` disables it, while nonzero enables
    /// `DrawPointing` behavior.
    pub show_pointed_player: i32,
    /// Whether team-location rendering is enabled.
    pub show_team_locations: bool,
    /// Whether zoom-effect presentation is enabled.
    pub show_zoom_effect: bool,
    /// Minimap display mode; `0` disables it.
    pub show_minimap: i32,
    /// Teammate display mode; `0` disables teammate rendering.
    pub show_teammates: i32,
    /// RGBA colors for alpha and beta teams, respectively.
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

/// Snapshot of movement and action keys used by pressed-key HUD commands.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct HudKeyState {
    /// Forward key currently pressed.
    pub forward: bool,
    /// Backward key currently pressed.
    pub backward: bool,
    /// Left key currently pressed.
    pub left: bool,
    /// Right key currently pressed.
    pub right: bool,
    /// Fire or primary attack key currently pressed.
    pub fire: bool,
    /// Jump key currently pressed.
    pub jump: bool,
    /// Crouch key currently pressed.
    pub crouch: bool,
    /// Special action key currently pressed.
    pub special: bool,
}

/// Snapshot of a player used by player-name and minimap rendering.
#[derive(Clone, Debug, PartialEq)]
pub struct HudPlayer {
    /// Player identifier. [`crate::hud::runtime::env::HudEnv::player`] first searches this ID directly,
    /// then may use it as a one-based vector index.
    pub id: i32,
    /// Player name as supplied by the host; may contain engine color tokens.
    pub name: String,
    /// Integer team identifier, typically one of the team constants.
    pub team: i32,
    /// World-space origin of the player.
    pub origin: Vec3,
    /// Whether the player is alive.
    pub alive: bool,
    /// Whether this entry represents the local player.
    pub is_self: bool,
}

/// World item entry exposed to the minimap renderer.
#[derive(Clone, Debug, PartialEq)]
pub struct HudMiniMapItem {
    /// World-space origin of the item.
    pub origin: Vec3,
    /// Item tag used to resolve an item definition and icon.
    pub item_tag: i32,
}

/// Custom icon entry drawn on the minimap.
#[derive(Clone, Debug, PartialEq)]
pub struct HudMiniMapIcon {
    /// World-space origin of the icon.
    pub origin: Vec3,
    /// Shader name passed to the minimap renderer.
    pub shader: String,
    /// Icon size passed to the minimap renderer.
    pub size: f32,
    /// RGBA icon color.
    pub color: [f32; 4],
}

/// Current crosshair shape and RGBA color.
#[derive(Clone, Debug, PartialEq)]
pub struct HudCrosshair {
    /// Sanitized crosshair shape, style, and dimensions.
    pub shape: CrosshairShape,
    /// RGBA crosshair color.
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

/// Game-state snapshot used to synchronize bomb-mode HUD values.
///
/// Unknown `match_state` strings are treated as playtime by
/// [`crate::hud::runtime::env::HudEnv::apply_bomb_state`]. Progress is a fraction from `0.0` to `1.0`
/// before that method converts it to clamped integer percentages.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct BombState {
    /// Match-state name such as `warmup`, `countdown`, `playing`, or `postmatch`.
    pub match_state: String,
    /// Local player's team, or `None` for a spectator state.
    pub team: Option<Team>,
    /// Alpha team's score.
    pub score_alpha: i32,
    /// Beta team's score.
    pub score_beta: i32,
    /// Match or round clock in milliseconds.
    pub clock_ms: i64,
    /// Number of alive Alpha players.
    pub alpha_alive: i32,
    /// Number of alive Beta players.
    pub beta_alive: i32,
    /// Whether the local player is on the attacking side.
    pub is_attacker: bool,
    /// Whether the local player is alive.
    pub alive: bool,
    /// Whether the local player is carrying the bomb.
    pub carrying: bool,
    /// Bomb state name such as `carried`, `planting`, `planted`, or `armed`.
    pub bomb: String,
    /// Bomb action progress as a fraction from `0.0` to `1.0`.
    pub progress: f32,
}

/// Mutable snapshot of all data used to evaluate HUD expressions and render HUD
/// commands.
///
/// The fields mirror the host/game values used by the script environment. Scripts
/// read them through [`HudStatProvider`](qf_content::hud::HudStatProvider), but ordinary rendering code may also
/// inspect or update public fields directly. Call
/// [`crate::hud::runtime::env::HudEnv::new`] to set display
/// dimensions while preserving defaults,
/// [`crate::hud::runtime::env::HudEnv::update_frame`] for per-frame
/// time and tracker updates, and the dedicated setters for vital, weapon, bomb,
/// and custom-stat state.
#[derive(Clone, Debug)]
pub struct HudEnv {
    /// Host-controlled HUD presentation toggles.
    pub toggles: HudToggles,
    /// Virtual image registry used by `DrawPicByIndex` and bomb image stats.
    pub images: VirtualImages,
    /// Config-string registry used for location, message, and team-name strings.
    pub config_strings: VirtualConfigStrings,
    /// Transient kill, award, pickup, damage, item, and key-tracking state.
    pub tracker: HudTracker,
    /// Rendering viewport width in canvas pixels. Values passed to
    /// [`crate::hud::runtime::env::HudEnv::new`] are clamped to at least `1.0`.
    pub vid_width: f32,
    /// Rendering viewport height in canvas pixels. Values passed to
    /// [`crate::hud::runtime::env::HudEnv::new`] are clamped to at least `1.0`.
    pub vid_height: f32,
    /// Frames per second as supplied by the host.
    pub fps: f32,
    /// Absolute presentation time in seconds.
    pub time_secs: f32,
    /// Time since the previous frame in seconds.
    pub dt: f32,
    /// Match or round clock in milliseconds.
    pub clock_ms: i64,
    /// Match-state integer constant.
    pub match_state: i32,
    /// Match duration in host-provided integer units.
    pub match_duration: i32,
    /// Local player's integer team identifier.
    pub team: i32,
    /// Opposing team's integer team identifier.
    pub team_enemy: i32,
    /// Real local team before spectator or chase transformations.
    pub real_team: i32,
    /// Nonzero when team-based presentation applies.
    pub team_based: i32,
    /// Nonzero when individual presentation applies.
    pub individual: i32,
    /// Local player's integer score.
    pub score: i32,
    /// Alpha team's integer score.
    pub team_alpha_score: i32,
    /// Beta team's integer score.
    pub team_beta_score: i32,
    /// Health points, or [`qf_content::hud::constants::NOTSET`] when dead.
    pub health: i32,
    /// Armor points.
    pub armor: i32,
    /// Armor item tag derived from the armor count by
    /// [`crate::hud::runtime::env::HudEnv::set_vitals`].
    pub armor_item: i32,
    /// Whether the local player is currently alive.
    pub alive: bool,
    /// Chase-target player ID, or [`qf_content::hud::constants::NOTSET`] when not
    /// chasing a particular player.
    pub chasing: i32,
    /// Player-movement mode integer.
    pub pmove_type: i32,
    /// Whether the local player is stunned.
    pub stunned: bool,
    /// Whether zoom presentation is active.
    pub zoom: bool,
    /// Whether instagib mode is active.
    pub instagib: bool,
    /// Whether instant respawn mode is active.
    pub instant_respawn: bool,
    /// Whether race mode is active.
    pub race: bool,
    /// Whether the match is paused.
    pub paused: bool,
    /// Whether a demo is currently playing.
    pub demo_playing: bool,
    /// Whether the scoreboard is visible.
    pub scoreboard: bool,
    /// Whether the crosshair should be suppressed.
    pub hide_crosshair: bool,
    /// Whether chat input is active.
    pub chat_mode: bool,
    /// Whether the quick menu is active.
    pub quick_menu: bool,
    /// Whether tutorial presentation is active.
    pub tutorial: bool,
    /// Whether the soft keyboard is active.
    pub soft_keyboard: bool,
    /// Whether an asset download is in progress.
    pub download_in_progress: bool,
    /// Download completion percentage.
    pub download_percent: f32,
    /// Overtime integer supplied by the host.
    pub overtime: i32,
    /// Time remaining until respawn in seconds.
    pub respawn_time: f32,
    /// Local player's race time in seconds.
    pub time_self: f32,
    /// Alpha player's or team's race time in seconds.
    pub time_alpha: f32,
    /// Beta player's or team's race time in seconds.
    pub time_beta: f32,
    /// Best race time in seconds.
    pub time_best: f32,
    /// Recorded race time in seconds.
    pub time_record: f32,
    /// Remaining quad powerup time in seconds.
    pub powerup_quad_time: f32,
    /// Remaining regeneration powerup time in seconds.
    pub powerup_regen_time: f32,
    /// Remaining warshell powerup time in seconds.
    pub powerup_warshell_time: f32,
    /// Optional selected-weapon snapshot used to derive weapon and ammunition fields.
    pub weapon_snapshot: Option<WeaponSnapshot>,
    /// Tag of the currently selected weapon.
    pub weapon_item: i32,
    /// Tag of the selected weapon's ammunition item.
    pub ammo_item: i32,
    /// Strong-ammunition count for the selected weapon.
    pub ammo: i32,
    /// Weak-ammunition count used by weak-ammunition weapon lists.
    pub weak_ammo: i32,
    /// Pending weapon tag used while a weapon switch is in progress.
    pub pending_weapon: i32,
    /// Whether the instagun is currently charging.
    pub instagun_charging: bool,
    /// Instagun charge stage.
    /// [`crate::hud::runtime::env::HudEnv`] widget helpers clamp this to `0..=2`.
    pub instagun_charge: i32,
    /// Number of weapon slots present in the latest snapshot.
    pub weapon_count: i32,
    /// Local player's world-space velocity.
    pub velocity: Vec3,
    /// Local player's world-space eye position.
    pub eye: Vec3,
    /// Local view Euler angles in degrees as `[pitch, yaw, roll]`.
    pub view_angles: [f32; 3],
    /// Movement direction angle in degrees.
    pub move_angle: f32,
    /// Mouse coordinates in their host-supplied units.
    pub mouse: [f32; 2],
    /// Virtual image index associated with the local or self presentation.
    pub image_self: i32,
    /// Virtual image index associated with the opposing or other presentation.
    pub image_other: i32,
    /// Virtual image index associated with Alpha.
    pub image_alpha: i32,
    /// Virtual image index associated with Beta.
    pub image_beta: i32,
    /// Virtual image index associated with dropped items.
    pub image_drop_item: i32,
    /// Virtual image index for class action one.
    pub image_class_action1: i32,
    /// Virtual image index for class action two.
    pub image_class_action2: i32,
    /// Bomb or objective progress for the local player, from `0` to `100`.
    pub progress_self: i32,
    /// Bomb or objective progress for the opposing side, from `0` to `100`.
    pub progress_other: i32,
    /// Bomb or objective progress for Alpha, from `0` to `100`.
    pub progress_alpha: i32,
    /// Bomb or objective progress for Beta, from `0` to `100`.
    pub progress_beta: i32,
    /// ID of the pointed-at player, or `0` when none.
    pub pointed_player: i32,
    /// ID of the pointed-at teammate, or `0` when none.
    pub pointed_team_player: i32,
    /// Snapshot of all known players.
    pub players: Vec<HudPlayer>,
    /// Map name used to resolve minimap presentation.
    pub map_name: String,
    /// Minimum world-space coordinate of the minimap bounds.
    pub world_mins: Vec3,
    /// Maximum world-space coordinate of the minimap bounds.
    pub world_maxs: Vec3,
    /// Whether a minimap texture is available.
    pub has_minimap_texture: bool,
    /// Item positions and item tags drawn on the minimap.
    pub minimap_items: Vec<HudMiniMapItem>,
    /// Custom minimap icons.
    pub minimap_icons: Vec<HudMiniMapIcon>,
    /// Teammate/world-marker list used for team-location rendering.
    pub teammate_markers: Vec<TeammateMarker>,
    /// World/view matrix used to place teammate markers.
    pub teammate_mvp: Mat4,
    /// Crosshair shape and RGBA color.
    pub crosshair: HudCrosshair,
    /// Help-text contents with optional engine color tokens.
    pub help_text: String,
    /// Text for the currently pointed-at player.
    pub pointing_text: String,
    /// Team-information text.
    pub team_info_text: String,
    /// Chat text drawn while chat presentation is active.
    pub chat_text: String,
    /// Network-icon shader name.
    pub net_icon: String,
    /// Per-stat override values checked before the environment's built-in stat
    /// implementation.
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
    /// Creates an environment with the given viewport dimensions and default
    /// frame, team, tracker, and presentation values.
    ///
    /// `width` and `height` are clamped to at least `1.0` before being stored.
    /// The remaining fields use
    /// [`crate::hud::runtime::env::HudEnv::default`] values.
    ///
    /// # Examples
    ///
    /// ```
    /// use qf_client::hud::runtime::HudEnv;
    ///
    /// let env = HudEnv::new(1920.0, 1080.0);
    /// assert_eq!(env.vid_width, 1920.0);
    /// assert_eq!(env.vid_height, 1080.0);
    ///
    /// let minimum = HudEnv::new(-100.0, 0.0);
    /// assert_eq!(minimum.vid_width, 1.0);
    /// assert_eq!(minimum.vid_height, 1.0);
    /// ```
    pub fn new(width: f32, height: f32) -> Self {
        Self {
            vid_width: width.max(1.0),
            vid_height: height.max(1.0),
            ..Self::default()
        }
    }

    /// Synchronizes team, match, bomb-progress, message-count, and carried-bomb
    /// presentation fields from a bomb-mode snapshot.
    ///
    /// `"warmup"`, `"countdown"`, `"playing"`, and `"postmatch"` map to their
    /// corresponding match-state constants; every other string becomes
    /// playtime. Alpha/Beta/Spectator team values update both local and enemy
    /// team fields. Alpha and Beta alive counts are stored in config-string
    /// indexes `100` and `101`. Bomb progress is multiplied by `100`, rounded,
    /// and clamped to `0..=100`.
    ///
    /// Active planting/planted/armed progress and carried-bomb virtual-image
    /// fields follow the implementation's attacker/team rules. This method resets
    /// the local and team progress/image fields for the supplied state before
    /// deriving the active values.
    ///
    /// # Examples
    ///
    /// ```
    /// use qf_client::hud::runtime::{BombState, HudEnv};
    /// use qf_sim::combat::Team;
    ///
    /// let mut env = HudEnv::default();
    /// env.apply_bomb_state(&BombState {
    ///     match_state: "playing".into(),
    ///     team: Some(Team::Alpha),
    ///     score_alpha: 4,
    ///     score_beta: 3,
    ///     clock_ms: 95_000,
    ///     alpha_alive: 4,
    ///     beta_alive: 3,
    ///     is_attacker: true,
    ///     alive: true,
    ///     carrying: true,
    ///     bomb: "carried".into(),
    ///     progress: 0.0,
    /// });
    ///
    /// assert_eq!(env.clock_ms, 95_000);
    /// assert_eq!(env.config_strings.get(100), "4");
    /// assert_eq!(env.image_self, 1);
    /// assert_eq!(env.image_drop_item, 2);
    /// ```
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

    /// Updates alive, health, armor, armor-item, and dead-weapon state.
    ///
    /// An alive player stores `health` and `armor` and derives `armor_item` from
    /// the armor count. A dead player sets health to `NOTSET`, armor and
    /// armor-item to zero, and clears `weapon_item`.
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

    /// Advances frame timing and transient tracker state.
    ///
    /// `now_secs` becomes the absolute presentation time. Negative `dt` values
    /// are clamped to zero before tracker updates. This method first updates
    /// strafe/movement derived values using the current velocity and view angles,
    /// then expires and decays timed tracker entries.
    pub fn update_frame(&mut self, now_secs: f32, dt: f32) {
        self.time_secs = now_secs;
        self.dt = dt.max(0.0);
        self.tracker
            .update_strafe(self.velocity, self.view_angles, self.dt);
        self.tracker.update(now_secs, self.dt);
    }

    /// Installs a weapon snapshot and derives selected weapon and ammo fields.
    ///
    /// The selected weapon tag becomes `weapon_item` and `pending_weapon`.
    /// If there is no selected weapon, `weapon_item` is `WEAP_NONE`.
    /// `ammo` comes from `selected_ammo()`, defaulting to zero. `ammo_item`
    /// is derived by offsetting the weapon tag into the ammunition-item range,
    /// and `weapon_count` is the snapshot slot-vector length. The complete
    /// snapshot is retained in `weapon_snapshot`.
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

    /// Finds a player by direct ID or by a one-based vector index fallback.
    ///
    /// Nonpositive IDs return `None`. For positive IDs, the environment searches
    /// `players` for an entry whose `id` equals the ID. If no direct match exists,
    /// it uses `one_based_id - 1` as a zero-based vector index.
    pub fn player(&self, one_based_id: i32) -> Option<&HudPlayer> {
        if one_based_id <= 0 {
            return None;
        }
        self.players
            .iter()
            .find(|player| player.id == one_based_id)
            .or_else(|| self.players.get((one_based_id - 1) as usize))
    }

    /// Sets or replaces an override value for a HUD expression stat.
    ///
    /// [`HudStatProvider::stat`](qf_content::hud::HudStatProvider::stat) checks this map before returning built-in
    /// environment values. Removing an override is not provided by this method;
    /// callers can mutate
    /// [`crate::hud::runtime::env::HudEnv::stats`] directly or insert a replacement.
    pub fn set_stat(&mut self, stat: HudStat, value: f32) {
        self.stats.insert(stat, value);
    }

    /// Converts the player snapshot into minimap player views.
    ///
    /// Every entry in `players` is included. Returned origin, team, self flag,
    /// and name borrow the environment's values.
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

    /// Resolves registered minimap items into shared minimap-item views.
    ///
    /// Entries with unknown item tags or item definitions without an icon are
    /// omitted. Each returned view contains the environment origin and the item's
    /// icon and short name.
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

    /// Reports whether the selected weapon is below its low-ammo threshold.
    ///
    /// This compares `ammo` with
    /// [`crate::hud::runtime::env::weapon_low_ammo_threshold`] for
    /// `weapon_item`. Gunblade, no-weapon, and Instagun return threshold zero;
    /// machine gun and laser gun use 50, plasma gun uses 30, and several
    /// projectile/energy weapons use 5.
    pub fn low_ammo(&self) -> bool {
        self.ammo < weapon_low_ammo_threshold(self.weapon_item)
    }
}
