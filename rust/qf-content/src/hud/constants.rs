//! Numeric constants and runtime-stat names used by HUD scripts.
//!
//! Script constants are resolved after case normalization.
//! [`crate::hud::constants::resolve_constant`]
//! accepts the HUD names represented by the constants below, an item name with
//! an `ITEM_` prefix, and the `TEAM_PLAYER` alias for `TEAM_PLAYERS`.
//! [`crate::hud::constants::HudStat::from_name`] separately maps an uppercase or lowercase runtime
//! reference name without the leading `%` to a stat variant.

use crate::items;

/// Sentinel value used for a HUD value that has not been assigned.
pub const NOTSET: i32 = -9999;
/// Spectator-team numeric team identifier.
pub const TEAM_SPECTATOR: i32 = 0;
/// General player-team numeric team identifier.
pub const TEAM_PLAYERS: i32 = 1;
/// Alpha-team numeric team identifier.
pub const TEAM_ALPHA: i32 = 2;
/// Beta-team numeric team identifier.
pub const TEAM_BETA: i32 = 3;
/// Left horizontal alignment selector.
pub const LEFT: i32 = 1;
/// Center horizontal alignment selector.
pub const CENTER: i32 = 2;
/// Right horizontal alignment selector.
pub const RIGHT: i32 = 3;
/// Top vertical alignment selector.
pub const TOP: i32 = 1;
/// Middle vertical alignment selector.
pub const MIDDLE: i32 = 2;
/// Bottom vertical alignment selector.
pub const BOTTOM: i32 = 3;
/// Legacy reference width used by HUD scaling calculations.
pub const WIDTH: i32 = 800;
/// Legacy reference height used by HUD scaling calculations.
pub const HEIGHT: i32 = 600;
/// Default scale mode: scale horizontal and vertical values by their respective viewport factors.
pub const DEFAULTSCALE: i32 = 0;
/// Scale mode that disables scaling.
pub const NOSCALE: i32 = 1;
/// Scale mode based on the viewport width.
pub const SCALEBYWIDTH: i32 = 2;
/// Scale mode based on the viewport height.
pub const SCALEBYHEIGHT: i32 = 3;
/// Match-state value for no active match state.
pub const MATCH_STATE_NONE: i32 = 0;
/// Match-state value for warmup.
pub const MATCH_STATE_WARMUP: i32 = 1;
/// Match-state value for countdown.
pub const MATCH_STATE_COUNTDOWN: i32 = 2;
/// Match-state value for active play.
pub const MATCH_STATE_PLAYTIME: i32 = 3;
/// Match-state value for post-match display.
pub const MATCH_STATE_POSTMATCH: i32 = 4;
/// Match-state value for waiting to exit.
pub const MATCH_STATE_WAITEXIT: i32 = 5;
/// Custom-weapon-lookup value indicating that no gun should be shown.
pub const NOGUN: i32 = 0;
/// Custom-weapon-lookup value indicating that a gun should be shown.
pub const GUN: i32 = 1;
/// Gunblade weapon tag.
pub const WEAP_GUNBLADE: i32 = 1;
/// Machinegun weapon tag.
pub const WEAP_MACHINEGUN: i32 = 2;
/// Riotgun weapon tag.
pub const WEAP_RIOTGUN: i32 = 3;
/// Grenade launcher weapon tag.
pub const WEAP_GRENADELAUNCHER: i32 = 4;
/// Rocket launcher weapon tag.
pub const WEAP_ROCKETLAUNCHER: i32 = 5;
/// Plasma gun weapon tag.
pub const WEAP_PLASMAGUN: i32 = 6;
/// Lasergun weapon tag.
pub const WEAP_LASERGUN: i32 = 7;
/// Electrobolt weapon tag.
pub const WEAP_ELECTROBOLT: i32 = 8;
/// Shockwave weapon tag.
pub const WEAP_SHOCKWAVE: i32 = 9;
/// Instagun weapon tag.
pub const WEAP_INSTAGUN: i32 = 10;
/// Player-movement state for a normal player.
pub const PMOVE_TYPE_NORMAL: i32 = 0;
/// Player-movement state for spectator mode.
pub const PMOVE_TYPE_SPECTATOR: i32 = 1;
/// Player-movement state for gib movement.
pub const PMOVE_TYPE_GIB: i32 = 2;
/// Player-movement state for freeze mode.
pub const PMOVE_TYPE_FREEZE: i32 = 3;
/// Player-movement state for chase-camera mode.
pub const PMOVE_TYPE_CHASECAM: i32 = 4;
/// Config-string index for the spectator-team display name.
pub const TEAM_SPECTATOR_NAME: i32 = 20;
/// Config-string index for the general player-team display name.
pub const TEAM_PLAYERS_NAME: i32 = 21;
/// Config-string index for the alpha-team display name.
pub const TEAM_ALPHA_NAME: i32 = 22;
/// Config-string index for the beta-team display name.
pub const TEAM_BETA_NAME: i32 = 23;

/// A named numeric value supplied to HUD expressions as `%NAME`.
///
/// The variants are the normalized Rust representation of the HUD reference
/// names recognized by [`crate::hud::constants::HudStat::from_name`].  Providers decide how each value
/// is obtained, and no provider implementation is assumed by this crate.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum HudStat {
    /// `%ACCELERATION`: acceleration/tracking value.
    Acceleration,
    /// `%AMMO`: current ammunition count.
    Ammo,
    /// `%ARMOR`: current armor value.
    Armor,
    /// `%ARMOR_ITEM`: current armor item tag.
    ArmorItem,
    /// `%CHASING`: whether or whose entity is being chased.
    Chasing,
    /// `%CHAT_MODE`: chat-mode flag.
    ChatMode,
    /// `%DAMAGE_INDICATOR_BOTTOM`: bottom damage-indicator intensity.
    DamageIndicatorBottom,
    /// `%DAMAGE_INDICATOR_LEFT`: left damage-indicator intensity.
    DamageIndicatorLeft,
    /// `%DAMAGE_INDICATOR_RIGHT`: right damage-indicator intensity.
    DamageIndicatorRight,
    /// `%DAMAGE_INDICATOR_TOP`: top damage-indicator intensity.
    DamageIndicatorTop,
    /// `%DIFF_ANGLE`: angle difference used by the HUD tracker.
    DiffAngle,
    /// `%DOWNLOAD_IN_PROGRESS`: non-zero while a download is in progress.
    DownloadInProgress,
    /// `%DOWNLOAD_PERCENT`: download completion percentage.
    DownloadPercent,
    /// `%FPS`: current frames-per-second value.
    Fps,
    /// `%HEALTH`: current health value.
    Health,
    /// `%IMAGE_ALPHA`: virtual-image index for alpha capture/status graphics.
    ImageAlpha,
    /// `%IMAGE_BETA`: virtual-image index for beta capture/status graphics.
    ImageBeta,
    /// `%IMAGE_CLASSACTION1`: first class-action virtual-image index.
    ImageClassAction1,
    /// `%IMAGE_CLASSACTION2`: second class-action virtual-image index.
    ImageClassAction2,
    /// `%IMAGE_DROP_ITEM`: drop-item virtual-image index.
    ImageDropItem,
    /// `%IMAGE_OTHER`: virtual-image index for another player/team image.
    ImageOther,
    /// `%IMAGE_SELF`: virtual-image index for the local player's image.
    ImageSelf,
    /// `%INDIVIDUAL`: individual-player/team mode value.
    Individual,
    /// `%INSTAGIB`: non-zero when instagib mode is active.
    Instagib,
    /// `%INSTANTRESPAWN`: non-zero when instant respawn is active.
    InstantRespawn,
    /// `%ITEM_TIMER0`: item tag for item timer slot 0.
    ItemTimer0,
    /// `%ITEM_TIMER0_COUNT`: remaining seconds for item timer slot 0.
    ItemTimer0Count,
    /// `%ITEM_TIMER0_LOCATION`: location ID for item timer slot 0.
    ItemTimer0Location,
    /// `%ITEM_TIMER0_TEAM`: team ID associated with item timer slot 0.
    ItemTimer0Team,
    /// `%ITEM_TIMER1`: item tag for item timer slot 1.
    ItemTimer1,
    /// `%ITEM_TIMER1_COUNT`: remaining seconds for item timer slot 1.
    ItemTimer1Count,
    /// `%ITEM_TIMER1_LOCATION`: location ID for item timer slot 1.
    ItemTimer1Location,
    /// `%ITEM_TIMER1_TEAM`: team ID associated with item timer slot 1.
    ItemTimer1Team,
    /// `%ITEM_TIMER2`: item tag for item timer slot 2.
    ItemTimer2,
    /// `%ITEM_TIMER2_COUNT`: remaining seconds for item timer slot 2.
    ItemTimer2Count,
    /// `%ITEM_TIMER2_LOCATION`: location ID for item timer slot 2.
    ItemTimer2Location,
    /// `%ITEM_TIMER2_TEAM`: team ID associated with item timer slot 2.
    ItemTimer2Team,
    /// `%ITEM_TIMER3`: item tag for item timer slot 3.
    ItemTimer3,
    /// `%ITEM_TIMER3_COUNT`: remaining seconds for item timer slot 3.
    ItemTimer3Count,
    /// `%ITEM_TIMER3_LOCATION`: location ID for item timer slot 3.
    ItemTimer3Location,
    /// `%ITEM_TIMER3_TEAM`: team ID associated with item timer slot 3.
    ItemTimer3Team,
    /// `%ITEM_TIMER4`: item tag for item timer slot 4.
    ItemTimer4,
    /// `%ITEM_TIMER4_COUNT`: remaining seconds for item timer slot 4.
    ItemTimer4Count,
    /// `%ITEM_TIMER4_LOCATION`: location ID for item timer slot 4.
    ItemTimer4Location,
    /// `%ITEM_TIMER4_TEAM`: team ID associated with item timer slot 4.
    ItemTimer4Team,
    /// `%ITEM_TIMER5`: item tag for item timer slot 5.
    ItemTimer5,
    /// `%ITEM_TIMER5_COUNT`: remaining seconds for item timer slot 5.
    ItemTimer5Count,
    /// `%ITEM_TIMER5_LOCATION`: location ID for item timer slot 5.
    ItemTimer5Location,
    /// `%ITEM_TIMER5_TEAM`: team ID associated with item timer slot 5.
    ItemTimer5Team,
    /// `%ITEM_TIMER6`: item tag for item timer slot 6.
    ItemTimer6,
    /// `%ITEM_TIMER6_COUNT`: remaining seconds for item timer slot 6.
    ItemTimer6Count,
    /// `%ITEM_TIMER6_LOCATION`: location ID for item timer slot 6.
    ItemTimer6Location,
    /// `%ITEM_TIMER6_TEAM`: team ID associated with item timer slot 6.
    ItemTimer6Team,
    /// `%ITEM_TIMER7`: item tag for item timer slot 7.
    ItemTimer7,
    /// `%ITEM_TIMER7_COUNT`: remaining seconds for item timer slot 7.
    ItemTimer7Count,
    /// `%ITEM_TIMER7_LOCATION`: location ID for item timer slot 7.
    ItemTimer7Location,
    /// `%ITEM_TIMER7_TEAM`: team ID associated with item timer slot 7.
    ItemTimer7Team,
    /// `%LOW_AMMO`: weapon-specific low-ammunition threshold.
    LowAmmo,
    /// `%MATCH_STATE`: current match-state numeric value.
    MatchState,
    /// `%MESSAGE_ALPHA`: config-string index for alpha-team messages.
    MessageAlpha,
    /// `%MESSAGE_BETA`: config-string index for beta-team messages.
    MessageBeta,
    /// `%MESSAGE_OTHER`: config-string index for the other-player message channel.
    MessageOther,
    /// `%MESSAGE_SELF`: config-string index for the local-player message channel.
    MessageSelf,
    /// `%PICKUP_ITEM`: currently tracked pickup item tag.
    PickupItem,
    /// `%PMOVE_TYPE`: player-movement state numeric value.
    PmoveType,
    /// `%PENDING_WEAPON`: pending weapon item/tag value.
    PendingWeapon,
    /// `%AMMO_ITEM`: currently tracked ammo item tag.
    AmmoItem,
    /// `%WEAK_AMMO`: weak-ammunition count.
    WeakAmmo,
    /// `%RESPAWN_TIME`: remaining respawn time.
    RespawnTime,
    /// `%POINTED_PLAYER`: pointed player's numeric ID.
    PointedPlayer,
    /// `%POINTED_TEAMPLAYER`: pointed teammate's numeric ID.
    PointedTeamPlayer,
    /// `%SPEED_VERTICAL`: vertical velocity component.
    SpeedVertical,
    /// `%MATCH_DURATION`: match duration in the provider's native units.
    MatchDuration,
    /// `%OVERTIME`: overtime value or flag.
    Overtime,
    /// `%PAUSED`: non-zero while the match or simulation is paused.
    Paused,
    /// `%DEMOPLAYING`: non-zero while a demo is playing.
    DemoPlaying,
    /// `%MOVEANGLE`: current movement angle.
    MoveAngle,
    /// `%MOUSE_X`: mouse X position/value.
    MouseX,
    /// `%MOUSE_Y`: mouse Y position/value.
    MouseY,
    /// `%SHOW_OBITUARIES`: non-zero when obituary display is enabled.
    ShowObituaries,
    /// `%SHOW_POINTED_PLAYER`: pointed-player display setting.
    ShowPointedPlayer,
    /// `%SHOW_PRESSED_KEYS`: non-zero when pressed-key display is enabled.
    ShowPressedKeys,
    /// `%SHOW_TEAM_LOCATIONS`: non-zero when team-location display is enabled.
    ShowTeamLocations,
    /// `%SHOW_TIMER`: timer-display setting.
    ShowTimer,
    /// `%SHOW_AWARDS`: non-zero when award display is enabled.
    ShowAwards,
    /// `%SHOW_R_SPEEDS`: reload/rotation-speed display setting.
    ShowRSpeeds,
    /// `%POWERUP_QUAD_TIME`: remaining quad-powerup time.
    PowerupQuadTime,
    /// `%POWERUP_REGEN_TIME`: remaining regeneration-powerup time.
    PowerupRegenTime,
    /// `%POWERUP_WARSHELL_TIME`: remaining warshell-powerup time.
    PowerupWarshellTime,
    /// `%PROGRESS_ALPHA`: alpha-team capture/progress value.
    ProgressAlpha,
    /// `%PROGRESS_BETA`: beta-team capture/progress value.
    ProgressBeta,
    /// `%PROGRESS_OTHER`: other-side capture/progress value.
    ProgressOther,
    /// `%PROGRESS_SELF`: local-player capture/progress value.
    ProgressSelf,
    /// `%QUICKMENU`: quick-menu state.
    QuickMenu,
    /// `%RACE`: non-zero while race mode is active.
    Race,
    /// `%REALTEAM`: real team ID, independent of selected observer state.
    RealTeam,
    /// `%SCORE`: local-player or current score.
    Score,
    /// `%SCOREBOARD`: non-zero while scoreboard display is active.
    Scoreboard,
    /// `%SHOW_FPS`: non-zero when FPS display is enabled.
    ShowFps,
    /// `%SHOW_ITEM_TIMERS`: non-zero when item-timer display is enabled.
    ShowItemTimers,
    /// `%SHOW_PICKUP`: non-zero when pickup display is enabled.
    ShowPickup,
    /// `%SHOW_SPEED`: speed-display setting.
    ShowSpeed,
    /// `%SHOW_STRAFE`: non-zero when strafe display is enabled.
    ShowStrafe,
    /// `%SHOW_TOUCH_MOVEDIR`: touch movement-direction display setting.
    ShowTouchMoveDir,
    /// `%SHOW_ZOOM_EFFECT`: non-zero when zoom effect display is enabled.
    ShowZoomEffect,
    /// `%SOFTKEYBOARD`: soft-keyboard state.
    SoftKeyboard,
    /// `%SPEED`: horizontal movement speed.
    Speed,
    /// `%STRAFEANGLE`: tracked strafing angle.
    StrafeAngle,
    /// `%STUNNED`: non-zero while the local player is stunned.
    Stunned,
    /// `%TEAM`: local-player team ID.
    Team,
    /// `%TEAM_ALPHA_SCORE`: alpha-team score.
    TeamAlphaScore,
    /// `%TEAM_BETA_SCORE`: beta-team score.
    TeamBetaScore,
    /// `%TEAM_ENEMY`: enemy-team ID.
    TeamEnemy,
    /// `%TEAMBASED`: non-zero in team-based gameplay.
    TeamBased,
    /// `%TIME_ALPHA`: alpha-team time value.
    TimeAlpha,
    /// `%TIME_BEST`: best recorded time.
    TimeBest,
    /// `%TIME_BETA`: beta-team time value.
    TimeBeta,
    /// `%TIME_RECORD`: record-time value.
    TimeRecord,
    /// `%TIME_SELF`: local-player time value.
    TimeSelf,
    /// `%TOUCH_ATTACK`: touch attack-control state.
    TouchAttack,
    /// `%TOUCH_FLIP`: touch flip-control state.
    TouchFlip,
    /// `%TOUCH_MOVEDIR`: touch movement-direction state.
    TouchMoveDir,
    /// `%TOUCH_SCALE`: touch-control scaling value.
    TouchScale,
    /// `%TOUCH_SPECIAL`: touch special-action state.
    TouchSpecial,
    /// `%TOUCH_UPMOVE`: touch vertical-movement state.
    TouchUpMove,
    /// `%TUTORIAL`: non-zero when tutorial mode is active.
    Tutorial,
    /// `%VIDHEIGHT`: viewport/virtual video height.
    VidHeight,
    /// `%VIDWIDTH`: viewport/virtual video width.
    VidWidth,
    /// `%WEAPON_COUNT`: number of available or tracked weapons.
    WeaponCount,
    /// `%WEAPON_ITEM`: active weapon item/tag value.
    WeaponItem,
    /// `%ZOOM`: non-zero when zoom is active.
    Zoom,
}

impl HudStat {
    /// Looks up a HUD runtime-stat name and returns its enum variant.
    ///
    /// Matching is ASCII-case-insensitive and uses the canonical name without
    /// the leading `%`.  Unknown names return `None`; for example,
    /// `"HEALTH"`, `"health"`, and `"Health"` all map to
    /// [`crate::hud::HudStat::Health`], while `"NO_SUCH_STAT"` does not.
    pub fn from_name(name: &str) -> Option<Self> {
        Some(match name.to_ascii_uppercase().as_str() {
            "ACCELERATION" => Self::Acceleration,
            "AMMO" => Self::Ammo,
            "ARMOR" => Self::Armor,
            "ARMOR_ITEM" => Self::ArmorItem,
            "CHASING" => Self::Chasing,
            "CHAT_MODE" => Self::ChatMode,
            "DAMAGE_INDICATOR_BOTTOM" => Self::DamageIndicatorBottom,
            "DAMAGE_INDICATOR_LEFT" => Self::DamageIndicatorLeft,
            "DAMAGE_INDICATOR_RIGHT" => Self::DamageIndicatorRight,
            "DAMAGE_INDICATOR_TOP" => Self::DamageIndicatorTop,
            "DIFF_ANGLE" => Self::DiffAngle,
            "DOWNLOAD_IN_PROGRESS" => Self::DownloadInProgress,
            "DOWNLOAD_PERCENT" => Self::DownloadPercent,
            "FPS" => Self::Fps,
            "HEALTH" => Self::Health,
            "IMAGE_ALPHA" => Self::ImageAlpha,
            "IMAGE_BETA" => Self::ImageBeta,
            "IMAGE_CLASSACTION1" => Self::ImageClassAction1,
            "IMAGE_CLASSACTION2" => Self::ImageClassAction2,
            "IMAGE_DROP_ITEM" => Self::ImageDropItem,
            "IMAGE_OTHER" => Self::ImageOther,
            "IMAGE_SELF" => Self::ImageSelf,
            "INDIVIDUAL" => Self::Individual,
            "INSTAGIB" => Self::Instagib,
            "INSTANTRESPAWN" => Self::InstantRespawn,
            "ITEM_TIMER0" => Self::ItemTimer0,
            "ITEM_TIMER0_COUNT" => Self::ItemTimer0Count,
            "ITEM_TIMER0_LOCATION" => Self::ItemTimer0Location,
            "ITEM_TIMER0_TEAM" => Self::ItemTimer0Team,
            "ITEM_TIMER1" => Self::ItemTimer1,
            "ITEM_TIMER1_COUNT" => Self::ItemTimer1Count,
            "ITEM_TIMER1_LOCATION" => Self::ItemTimer1Location,
            "ITEM_TIMER1_TEAM" => Self::ItemTimer1Team,
            "ITEM_TIMER2" => Self::ItemTimer2,
            "ITEM_TIMER2_COUNT" => Self::ItemTimer2Count,
            "ITEM_TIMER2_LOCATION" => Self::ItemTimer2Location,
            "ITEM_TIMER2_TEAM" => Self::ItemTimer2Team,
            "ITEM_TIMER3" => Self::ItemTimer3,
            "ITEM_TIMER3_COUNT" => Self::ItemTimer3Count,
            "ITEM_TIMER3_LOCATION" => Self::ItemTimer3Location,
            "ITEM_TIMER3_TEAM" => Self::ItemTimer3Team,
            "ITEM_TIMER4" => Self::ItemTimer4,
            "ITEM_TIMER4_COUNT" => Self::ItemTimer4Count,
            "ITEM_TIMER4_LOCATION" => Self::ItemTimer4Location,
            "ITEM_TIMER4_TEAM" => Self::ItemTimer4Team,
            "ITEM_TIMER5" => Self::ItemTimer5,
            "ITEM_TIMER5_COUNT" => Self::ItemTimer5Count,
            "ITEM_TIMER5_LOCATION" => Self::ItemTimer5Location,
            "ITEM_TIMER5_TEAM" => Self::ItemTimer5Team,
            "ITEM_TIMER6" => Self::ItemTimer6,
            "ITEM_TIMER6_COUNT" => Self::ItemTimer6Count,
            "ITEM_TIMER6_LOCATION" => Self::ItemTimer6Location,
            "ITEM_TIMER6_TEAM" => Self::ItemTimer6Team,
            "ITEM_TIMER7" => Self::ItemTimer7,
            "ITEM_TIMER7_COUNT" => Self::ItemTimer7Count,
            "ITEM_TIMER7_LOCATION" => Self::ItemTimer7Location,
            "ITEM_TIMER7_TEAM" => Self::ItemTimer7Team,
            "LOW_AMMO" => Self::LowAmmo,
            "MATCH_STATE" => Self::MatchState,
            "MESSAGE_ALPHA" => Self::MessageAlpha,
            "MESSAGE_BETA" => Self::MessageBeta,
            "MESSAGE_OTHER" => Self::MessageOther,
            "MESSAGE_SELF" => Self::MessageSelf,
            "PICKUP_ITEM" => Self::PickupItem,
            "PMOVE_TYPE" => Self::PmoveType,
            "PENDING_WEAPON" => Self::PendingWeapon,
            "AMMO_ITEM" => Self::AmmoItem,
            "WEAK_AMMO" => Self::WeakAmmo,
            "RESPAWN_TIME" => Self::RespawnTime,
            "POINTED_PLAYER" => Self::PointedPlayer,
            "POINTED_TEAMPLAYER" => Self::PointedTeamPlayer,
            "SPEED_VERTICAL" => Self::SpeedVertical,
            "MATCH_DURATION" => Self::MatchDuration,
            "OVERTIME" => Self::Overtime,
            "PAUSED" => Self::Paused,
            "DEMOPLAYING" => Self::DemoPlaying,
            "MOVEANGLE" => Self::MoveAngle,
            "MOUSE_X" => Self::MouseX,
            "MOUSE_Y" => Self::MouseY,
            "SHOW_OBITUARIES" => Self::ShowObituaries,
            "SHOW_POINTED_PLAYER" => Self::ShowPointedPlayer,
            "SHOW_PRESSED_KEYS" => Self::ShowPressedKeys,
            "SHOW_TEAM_LOCATIONS" => Self::ShowTeamLocations,
            "SHOW_TIMER" => Self::ShowTimer,
            "SHOW_AWARDS" => Self::ShowAwards,
            "SHOW_R_SPEEDS" => Self::ShowRSpeeds,
            "POWERUP_QUAD_TIME" => Self::PowerupQuadTime,
            "POWERUP_REGEN_TIME" => Self::PowerupRegenTime,
            "POWERUP_WARSHELL_TIME" => Self::PowerupWarshellTime,
            "PROGRESS_ALPHA" => Self::ProgressAlpha,
            "PROGRESS_BETA" => Self::ProgressBeta,
            "PROGRESS_OTHER" => Self::ProgressOther,
            "PROGRESS_SELF" => Self::ProgressSelf,
            "QUICKMENU" => Self::QuickMenu,
            "RACE" => Self::Race,
            "REALTEAM" => Self::RealTeam,
            "SCORE" => Self::Score,
            "SCOREBOARD" => Self::Scoreboard,
            "SHOW_FPS" => Self::ShowFps,
            "SHOW_ITEM_TIMERS" => Self::ShowItemTimers,
            "SHOW_PICKUP" => Self::ShowPickup,
            "SHOW_SPEED" => Self::ShowSpeed,
            "SHOW_STRAFE" => Self::ShowStrafe,
            "SHOW_TOUCH_MOVEDIR" => Self::ShowTouchMoveDir,
            "SHOW_ZOOM_EFFECT" => Self::ShowZoomEffect,
            "SOFTKEYBOARD" => Self::SoftKeyboard,
            "SPEED" => Self::Speed,
            "STRAFEANGLE" => Self::StrafeAngle,
            "STUNNED" => Self::Stunned,
            "TEAM" => Self::Team,
            "TEAM_ALPHA_SCORE" => Self::TeamAlphaScore,
            "TEAM_BETA_SCORE" => Self::TeamBetaScore,
            "TEAM_ENEMY" => Self::TeamEnemy,
            "TEAMBASED" => Self::TeamBased,
            "TIME_ALPHA" => Self::TimeAlpha,
            "TIME_BEST" => Self::TimeBest,
            "TIME_BETA" => Self::TimeBeta,
            "TIME_RECORD" => Self::TimeRecord,
            "TIME_SELF" => Self::TimeSelf,
            "TOUCH_ATTACK" => Self::TouchAttack,
            "TOUCH_FLIP" => Self::TouchFlip,
            "TOUCH_MOVEDIR" => Self::TouchMoveDir,
            "TOUCH_SCALE" => Self::TouchScale,
            "TOUCH_SPECIAL" => Self::TouchSpecial,
            "TOUCH_UPMOVE" => Self::TouchUpMove,
            "TUTORIAL" => Self::Tutorial,
            "VIDHEIGHT" => Self::VidHeight,
            "VIDWIDTH" => Self::VidWidth,
            "WEAPON_COUNT" => Self::WeaponCount,
            "WEAPON_ITEM" => Self::WeaponItem,
            "ZOOM" => Self::Zoom,
            _ => return None,
        })
    }
}

/// Resolves a named HUD constant to a numeric value.
///
/// Matching is ASCII-case-insensitive.  The `ITEM_` prefix delegates to
/// [`crate::items::item_by_hud_name`], so names such as `ITEM_QUAD_DAMAGE`
/// resolve to their catalog item tags.  Built-in names such as
/// `MATCH_STATE_WARMUP`, `TEAM_ALPHA`, and `WEAP_ROCKETLAUNCHER` resolve to
/// their `i32` values cast to `f32`.  `TEAM_PLAYER` is accepted as an alias
/// for `TEAM_PLAYERS`.  Unknown names return `None`.
///
/// Callers normally pass the text without a leading `%` or `#`; parser atom
/// handling removes `#` before calling this function.
pub fn resolve_constant(name: &str) -> Option<f32> {
    let name = name.to_ascii_uppercase();
    if let Some(item_name) = name.strip_prefix("ITEM_") {
        return items::item_by_hud_name(item_name).map(|item| item.tag as f32);
    }
    Some(match name.as_str() {
        "NOTSET" => NOTSET as f32,
        "TEAM_SPECTATOR" => TEAM_SPECTATOR as f32,
        "TEAM_PLAYERS" | "TEAM_PLAYER" => TEAM_PLAYERS as f32,
        "TEAM_ALPHA" => TEAM_ALPHA as f32,
        "TEAM_BETA" => TEAM_BETA as f32,
        "LEFT" => LEFT as f32,
        "CENTER" => CENTER as f32,
        "RIGHT" => RIGHT as f32,
        "TOP" => TOP as f32,
        "MIDDLE" => MIDDLE as f32,
        "BOTTOM" => BOTTOM as f32,
        "WIDTH" => WIDTH as f32,
        "HEIGHT" => HEIGHT as f32,
        "DEFAULTSCALE" => DEFAULTSCALE as f32,
        "NOSCALE" => NOSCALE as f32,
        "SCALEBYWIDTH" => SCALEBYWIDTH as f32,
        "SCALEBYHEIGHT" => SCALEBYHEIGHT as f32,
        "MATCH_STATE_NONE" => MATCH_STATE_NONE as f32,
        "MATCH_STATE_WARMUP" => MATCH_STATE_WARMUP as f32,
        "MATCH_STATE_COUNTDOWN" => MATCH_STATE_COUNTDOWN as f32,
        "MATCH_STATE_PLAYTIME" => MATCH_STATE_PLAYTIME as f32,
        "MATCH_STATE_POSTMATCH" => MATCH_STATE_POSTMATCH as f32,
        "MATCH_STATE_WAITEXIT" => MATCH_STATE_WAITEXIT as f32,
        "NOGUN" => NOGUN as f32,
        "GUN" => GUN as f32,
        "WEAP_GUNBLADE" => WEAP_GUNBLADE as f32,
        "WEAP_MACHINEGUN" => WEAP_MACHINEGUN as f32,
        "WEAP_RIOTGUN" => WEAP_RIOTGUN as f32,
        "WEAP_GRENADELAUNCHER" => WEAP_GRENADELAUNCHER as f32,
        "WEAP_ROCKETLAUNCHER" => WEAP_ROCKETLAUNCHER as f32,
        "WEAP_PLASMAGUN" => WEAP_PLASMAGUN as f32,
        "WEAP_LASERGUN" => WEAP_LASERGUN as f32,
        "WEAP_ELECTROBOLT" => WEAP_ELECTROBOLT as f32,
        "WEAP_SHOCKWAVE" => WEAP_SHOCKWAVE as f32,
        "WEAP_INSTAGUN" => WEAP_INSTAGUN as f32,
        "PMOVE_TYPE_NORMAL" => PMOVE_TYPE_NORMAL as f32,
        "PMOVE_TYPE_SPECTATOR" => PMOVE_TYPE_SPECTATOR as f32,
        "PMOVE_TYPE_GIB" => PMOVE_TYPE_GIB as f32,
        "PMOVE_TYPE_FREEZE" => PMOVE_TYPE_FREEZE as f32,
        "PMOVE_TYPE_CHASECAM" => PMOVE_TYPE_CHASECAM as f32,
        "TEAM_SPECTATOR_NAME" => TEAM_SPECTATOR_NAME as f32,
        "TEAM_PLAYERS_NAME" => TEAM_PLAYERS_NAME as f32,
        "TEAM_ALPHA_NAME" => TEAM_ALPHA_NAME as f32,
        "TEAM_BETA_NAME" => TEAM_BETA_NAME as f32,
        _ => return None,
    })
}

#[cfg(test)]
mod tests {
    use super::HudStat;

    #[test]
    fn qfusion_cg_numeric_references_are_recognized() {
        for (name, expected) in [
            ("PENDING_WEAPON", HudStat::PendingWeapon),
            ("AMMO_ITEM", HudStat::AmmoItem),
            ("WEAK_AMMO", HudStat::WeakAmmo),
            ("RESPAWN_TIME", HudStat::RespawnTime),
            ("POINTED_PLAYER", HudStat::PointedPlayer),
            ("POINTED_TEAMPLAYER", HudStat::PointedTeamPlayer),
            ("SPEED_VERTICAL", HudStat::SpeedVertical),
            ("MATCH_DURATION", HudStat::MatchDuration),
            ("OVERTIME", HudStat::Overtime),
            ("PAUSED", HudStat::Paused),
            ("DEMOPLAYING", HudStat::DemoPlaying),
            ("MOVEANGLE", HudStat::MoveAngle),
            ("MOUSE_X", HudStat::MouseX),
            ("MOUSE_Y", HudStat::MouseY),
            ("SHOW_OBITUARIES", HudStat::ShowObituaries),
            ("SHOW_POINTED_PLAYER", HudStat::ShowPointedPlayer),
            ("SHOW_PRESSED_KEYS", HudStat::ShowPressedKeys),
            ("SHOW_TEAM_LOCATIONS", HudStat::ShowTeamLocations),
            ("SHOW_TIMER", HudStat::ShowTimer),
            ("SHOW_AWARDS", HudStat::ShowAwards),
            ("SHOW_R_SPEEDS", HudStat::ShowRSpeeds),
        ] {
            assert_eq!(HudStat::from_name(name), Some(expected), "{name}");
        }
    }
}
