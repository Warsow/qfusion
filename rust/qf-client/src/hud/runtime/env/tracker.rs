use qf_math::Vec3;

use super::HudKeyState;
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
