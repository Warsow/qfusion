//! Virtual image/config registries and HUD-stat conversion helpers.
//!
//! [`crate::hud::runtime::env::stats::VirtualImages`] maps integer indices to
//! shader paths for `DrawPicByIndex`, while
//! [`crate::hud::runtime::env::stats::VirtualConfigStrings`] stores team names,
//! alive-count strings, location names, and other script-facing text.
//! [`HudStatProvider`](qf_content::hud::HudStatProvider) maps
//! [`HudStat`] values to the environment snapshot,
//! including stat overrides stored by
//! [`crate::hud::runtime::env::HudEnv`].
use std::collections::HashMap;

use qf_content::hud::constants::*;
use qf_content::hud::{HudStat, HudStatProvider};
use qf_content::items;
use qf_math::{Vec3, ViewAngles};
use qf_sim::combat::WeaponId;
use qf_sim::combat::items::ItemId as SimItemId;

use super::HudEnv;
use super::tracker::{HudTracker, ItemTimer};

/// Virtual image index for no image.
pub const IMG_NONE: i32 = 0;
/// Virtual image index for the bomb-carrying player icon.
pub const IMG_BOMB_CARRYING: i32 = 1;
/// Virtual image index for the dropped-bomb icon.
pub const IMG_BOMB_DROP: i32 = 2;
/// Virtual image index for the bomb-carrier team icon.
pub const IMG_BOMB_CARRIER_TEAM: i32 = 3;
/// Virtual image index for the ready/vote icon.
pub const IMG_READY: i32 = 4;
/// Virtual image index for the first capture area, site A.
pub const IMG_SITE_A: i32 = 5;
/// Virtual image index for the site D capture area.
///
/// Site B and C use `IMG_SITE_A + 1` and `IMG_SITE_A + 2` in the default
/// registry.
pub const IMG_SITE_D: i32 = 8;
/// Virtual image index for the Alpha flag icon.
pub const IMG_FLAG_ALPHA: i32 = 9;
/// Virtual image index for the Beta flag icon.
pub const IMG_FLAG_BETA: i32 = 10;
/// Mutable integer-indexed registry of HUD image shader paths.
///
/// [`crate::hud::runtime::env::stats::VirtualImages::new`] populates bomb,
/// capture, flag, and ready paths. Additional indices may be reserved with
/// [`crate::hud::runtime::env::stats::VirtualImages::register_image`], or
/// assigned explicitly with
/// [`crate::hud::runtime::env::stats::VirtualImages::insert`].
#[derive(Clone, Debug, Default, PartialEq)]
pub struct VirtualImages {
    paths: HashMap<i32, String>,
    next_index: i32,
}

impl VirtualImages {
    /// Creates the default registry and initializes the next dynamic index.
    ///
    /// Known virtual indices from `IMG_BOMB_CARRYING` through `IMG_FLAG_BETA`
    /// are preloaded. The next index produced by
    /// [`crate::hud::runtime::env::stats::VirtualImages::register_image`] is
    /// `IMG_FLAG_BETA + 1` (`11`).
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

    /// Looks up a shader path for `index`.
    ///
    /// Returns `None` for indices with no registered entry.
    pub fn get(&self, index: i32) -> Option<&str> {
        self.paths.get(&index).map(String::as_str)
    }

    /// Appends a shader path at the next available dynamic index.
    ///
    /// The initial value after
    /// [`crate::hud::runtime::env::stats::VirtualImages::new`] is `11`; each call
    /// inserts the path and increments the returned index's successor. Explicit
    /// inserts with
    /// [`crate::hud::runtime::env::stats::VirtualImages::insert`] may raise the
    /// next available index.
    ///
    /// # Examples
    ///
    /// ```
    /// use qf_client::hud::runtime::env::stats::VirtualImages;
    ///
    /// let mut images = VirtualImages::new();
    /// let index = images.register_image("gfx/custom/status");
    /// assert_eq!(images.get(index), Some("gfx/custom/status"));
    /// ```
    pub fn register_image(&mut self, path: impl Into<String>) -> i32 {
        let index = self.next_index;
        self.next_index += 1;
        self.paths.insert(index, path.into());
        index
    }

    /// Assigns `path` to an explicit virtual image `index`.
    ///
    /// This replaces an existing entry. The next index used by
    /// [`crate::hud::runtime::env::stats::VirtualImages::register_image`] is
    /// raised to `index + 1` only when
    /// needed, so lower or already-used indices do not move it backwards.
    pub fn insert(&mut self, index: i32, path: impl Into<String>) {
        self.paths.insert(index, path.into());
        self.next_index = self.next_index.max(index + 1);
    }
}

/// Mutable integer-indexed registry of HUD config-string text.
///
/// [`crate::hud::runtime::env::stats::VirtualConfigStrings::new`] initializes
/// spectator/player/Alpha/Beta names and config-string slots `100..=103`.
/// Missing indices return an empty string from
/// [`crate::hud::runtime::env::stats::VirtualConfigStrings::get`].
#[derive(Clone, Debug, Default, PartialEq)]
pub struct VirtualConfigStrings {
    entries: HashMap<i32, String>,
}

impl VirtualConfigStrings {
    /// Creates the default team names and empty message/location slots.
    ///
    /// Config-string indexes `20..=23` contain spectator, players, Alpha, and
    /// Beta names. Indexes `100..=103` start empty.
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

    /// Looks up text for `index`.
    ///
    /// Unregistered indexes produce `""` rather than an `Option`; callers do not
    /// need to handle a missing entry separately.
    pub fn get(&self, index: i32) -> &str {
        self.entries.get(&index).map(String::as_str).unwrap_or("")
    }

    /// Sets the text at `index`, replacing any existing value.
    pub fn set(&mut self, index: i32, value: impl Into<String>) {
        self.entries.insert(index, value.into());
    }

    /// Registers a location name under `location_id`.
    ///
    /// This is a direct alias for
    /// [`crate::hud::runtime::env::stats::VirtualConfigStrings::set`].
    pub fn register_location(&mut self, location_id: i32, name: impl Into<String>) {
        self.set(location_id, name);
    }
}

impl HudStatProvider for HudEnv {
    /// Resolves a HUD expression stat for this environment.
    ///
    /// Values inserted with
    /// [`crate::hud::runtime::env::HudEnv::set_stat`] take precedence over every
    /// built-in field. Otherwise booleans become `1.0` or `0.0`, item-timer slots
    /// missing from the tracker produce `0.0`, and the remaining values come
    /// from match, weapon, movement, presentation, or virtual-image fields.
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

/// Returns the weapon-specific low-ammunition threshold for `weapon_tag`.
///
/// Gunblade, no weapon, and Instagun have threshold `0`; machine gun and laser
/// gun have `50`; plasma gun has `30`; riot gun, grenade launcher, rocket
/// launcher, electrobolt, and shockwave have `5`; unknown tags have `0`.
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

/// Converts a [`qf_sim::combat::WeaponId`] to the Warsow-style weapon item tag.
///
/// The conversion is `weapon.index() + WEAP_GUNBLADE`, where the Gunblade tag
/// is the first weapon tag.
pub fn weapon_id_to_tag(weapon: WeaponId) -> i32 {
    weapon.index() as i32 + WEAP_GUNBLADE
}

/// Converts a Warsow-style weapon item tag back to a `WeaponId`.
///
/// Tags below `WEAP_GUNBLADE` and offsets outside
/// [`qf_sim::combat::WeaponId::ALL`] return `None`.
pub fn tag_to_weapon_id(tag: i32) -> Option<WeaponId> {
    let index = usize::try_from(tag - WEAP_GUNBLADE).ok()?;
    WeaponId::ALL.get(index).copied()
}

/// Converts a simulation item identifier to the matching Warsow item tag.
///
/// The item classname is resolved against the item database. Unknown classes
/// and simulation items with no matching item definition return `0`.
pub fn item_id_to_tag(item: SimItemId) -> i32 {
    items::item_by_classname(item.def().classname)
        .map(|def| def.tag)
        .unwrap_or(0)
}

/// Computes a unit forward vector for the supplied view Euler angles.
///
/// `angles` are passed to [`qf_math::ViewAngles::from_array`] and use
/// `[pitch, yaw, roll]` in degrees. The returned vector follows the math-layer
/// forward convention.
pub fn view_forward(angles: [f32; 3]) -> Vec3 {
    ViewAngles::from_array(angles).forward()
}
