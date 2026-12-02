//! Transient HUD event and derived-movement tracking.
//!
//! [`crate::hud::runtime::env::tracker::HudTracker`] records short-lived pickups, kills, awards, damage indicators,
//! weapon-cross timing, item timers, movement/strafe values, and key state.
//! [`HudEnv::update_frame`](crate::hud::runtime::env::HudEnv::update_frame)
//! advances this tracker together with the environment's frame time.
use qf_math::Vec3;

use super::HudKeyState;
/// One active item timer shown by the HUD.
#[derive(Clone, Debug, PartialEq)]
pub struct ItemTimer {
    /// Item tag identifying the timed item.
    pub item_tag: i32,
    /// Remaining time in seconds.
    pub remaining_secs: f32,
    /// Location/config-string identifier associated with the item.
    pub location_id: i32,
    /// Team identifier associated with the timer, or `0` for no team.
    pub team: i32,
}

/// One recorded kill or death event for obituary rendering.
#[derive(Clone, Debug, PartialEq)]
pub struct Obituary {
    /// Attacker name, or `None` for a world/environment kill.
    pub attacker: Option<String>,
    /// Attacker team identifier.
    pub attacker_team: i32,
    /// Victim name.
    pub victim: String,
    /// Victim team identifier.
    pub victim_team: i32,
    /// Weapon item tag associated with the kill.
    pub weapon_tag: i32,
    /// Absolute recording time in seconds.
    pub recorded_at: f32,
}

/// One short-lived award text for HUD presentation.
#[derive(Clone, Debug, PartialEq)]
pub struct Award {
    /// Award text, possibly containing engine color tokens.
    pub text: String,
    /// Absolute recording time in seconds.
    pub recorded_at: f32,
}

/// Mutable transient state used to derive HUD tracker expressions and effects.
///
/// Pickups and awards have short presentation lifetimes, obituaries retain a
/// bounded recent history, damage indicators decay in damage units per second,
/// and item timers are maintained in ascending remaining-time order.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct HudTracker {
    /// Most recently recorded pickup item tag.
    pub pickup_item: i32,
    /// Absolute pickup recording time in seconds.
    pub pickup_at: f32,
    /// Pickup time formatted by
    /// [`crate::hud::runtime::env::tracker::HudTracker::record_pickup`] as `MM:SS`.
    pub pickup_clock: String,
    /// Recent kill/death records, bounded to eight entries.
    pub obituaries: Vec<Obituary>,
    /// Recorded award texts awaiting their presentation lifetime.
    pub awards: Vec<Award>,
    /// Top damage-indicator amount, from `0.0` to `1000.0`.
    pub damage_top: f32,
    /// Right damage-indicator amount, from `0.0` to `1000.0`.
    pub damage_right: f32,
    /// Bottom damage-indicator amount, from `0.0` to `1000.0`.
    pub damage_bottom: f32,
    /// Left damage-indicator amount, from `0.0` to `1000.0`.
    pub damage_left: f32,
    /// Weapon-cross presentation time remaining in milliseconds.
    pub weapon_cross_ms: f32,
    /// Active item timers, sorted by remaining seconds and capped at eight.
    pub item_timers: Vec<ItemTimer>,
    /// Horizontal-speed change per second in the latest strafe update.
    pub acceleration: f32,
    /// Strafe angle scaled by `100.0`, clamped to `-18000.0..=18000.0`.
    pub strafe_angle: f32,
    /// Difference angle scaled by `100.0`, clamped to `-18000.0..=18000.0`.
    pub diff_angle: f32,
    /// Previous horizontal speed used to compute acceleration.
    pub previous_speed: f32,
    /// Latest movement and action-key state.
    pub keys: HudKeyState,
}

impl HudTracker {
    /// Records a pickup item and presentation clock.
    ///
    /// `pickup_at` stores `now_secs`, and `pickup_item` stores `item_tag`.
    /// `pickup_clock` is formatted as `MM:SS`; negative times are clamped to
    /// zero for formatting. The pickup remains observable until
    /// [`crate::hud::runtime::env::tracker::HudTracker::update`] is called at least
    /// three seconds later.
    pub fn record_pickup(&mut self, item_tag: i32, now_secs: f32) {
        self.pickup_item = item_tag;
        self.pickup_at = now_secs;
        let total = now_secs.max(0.0) as i64;
        self.pickup_clock = format!("{:02}:{:02}", total / 60, total % 60);
    }

    /// Appends a kill/death record and bounds the obituary history to eight.
    ///
    /// `recorded_at` is `now_secs`. `None` attacker names represent world or
    /// environment kills. When a ninth entry is added, oldest entries are
    /// drained first.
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

    /// Appends an award text with an absolute recording time.
    ///
    /// Award text is not modified or wrapped. It remains in the tracker until
    /// [`crate::hud::runtime::env::tracker::HudTracker::update`] removes entries
    /// older than three seconds.
    pub fn record_award(&mut self, text: String, now_secs: f32) {
        self.awards.push(Award {
            text,
            recorded_at: now_secs,
        });
    }

    /// Converts a damage source direction into one of four indicator amounts.
    ///
    /// A missing source does nothing. Damage is clamped to `0.0..=1000.0`.
    /// Sources directly at the eye use the top indicator. Otherwise yaw and the
    /// source's horizontal angle determine top, right, bottom, or left sectors;
    /// the boundary conventions follow the implementation's `45`/`135` degree
    /// sectors.
    #[allow(clippy::manual_clamp)]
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

    /// Starts or resets the weapon-cross presentation timer to `600` ms.
    pub fn trigger_weapon_cross(&mut self) {
        self.weapon_cross_ms = 600.0;
    }

    /// Updates strafe angle, difference angle, and acceleration for this frame.
    ///
    /// Horizontal speed is `velocity.length_xy()`. If it is nonzero, speed angle
    /// comes from the velocity XY components; otherwise the yaw is used.
    /// Strafe and desired-angle differences are converted to degrees and scaled
    /// by `100.0`, then clamped to `-18000.0..=18000.0`. Acceleration is
    /// `(speed - previous_speed) / dt` for positive `dt`, and `0.0` otherwise.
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

    /// Advances timed tracker entries and derived presentation lifetimes.
    ///
    /// `now_secs` expires the pickup after three seconds and removes obituaries
    /// after five and awards after three. Damage indicators and weapon-cross
    /// milliseconds decay by `dt * 1000.0` and clamp to zero. Item timers subtract
    /// `dt` in seconds, remove entries at or below zero, sort by remaining time,
    /// and retain at most eight.
    ///
    /// Direct callers should supply a nonnegative `dt`;
    /// [`HudEnv::update_frame`](crate::hud::runtime::env::HudEnv::update_frame)
    /// clamps it before calling this method.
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
