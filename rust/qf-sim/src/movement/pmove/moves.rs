use super::*;

impl<'a, W: PmoveWorld + ?Sized> Mover<'a, W> {
    pub(super) fn friction(&mut self) {
        let speed = self.velocity.dot(self.velocity);
        if speed < 1.0 {
            self.velocity[0] = 0.0;
            self.velocity[1] = 0.0;
            return;
        }
        let speed = speed.sqrt();
        let mut drop = 0.0;

        if ((self.ground_entity != -1
            && self.ground_surface_flags & SURF_SLICK == 0
            && self.water_level < 2)
            || self.ladder)
            && self.ps.stats.knockback <= 0
        {
            let mut friction = PM_FRICTION;
            let control = if speed < PM_DECELERATE {
                PM_DECELERATE
            } else {
                speed
            };
            if self.flag(PMF_CROUCH_SLIDING) {
                if self.ps.stats.crouch_slide_time < PM_CROUCHSLIDE_FADE {
                    let ratio = self.ps.stats.crouch_slide_time as f32 / PM_CROUCHSLIDE_FADE as f32;
                    friction = (f64::from(friction) * (1.0 - f64::from(ratio).sqrt())) as f32;
                } else {
                    friction = 0.0;
                }
            }
            drop += control * friction * self.frame_time;
        }

        if self.water_level >= 2 && !self.ladder {
            drop += speed * PM_WATERFRICTION * f32::from(self.water_level) * self.frame_time;
        }

        let new_speed = speed - drop;
        if new_speed <= 0.0 {
            self.velocity = Vec3::ZERO;
        } else {
            self.velocity *= new_speed / speed;
        }
    }

    pub(super) fn accelerate(&mut self, wish_dir: Vec3, wish_speed: f32, accel: f32) {
        let real_speed = self.velocity.length_fast();
        let current_speed = self.velocity.dot(wish_dir);
        let add_speed = wish_speed - current_speed;
        if add_speed <= 0.0 {
            return;
        }

        let mut accel_speed = accel * self.frame_time * wish_speed;
        if accel_speed > add_speed {
            accel_speed = add_speed;
        }

        let crouch_slide = self.flag(PMF_CROUCH_SLIDING)
            && self.ground_entity != -1
            && self.ground_surface_flags & SURF_SLICK == 0;
        if crouch_slide {
            accel_speed *= PM_CROUCHSLIDE_CONTROL;
        }

        self.velocity = self.velocity.ma(accel_speed, wish_dir);

        if crouch_slide {
            let new_speed = self.velocity.length_fast();
            if new_speed > wish_speed && new_speed != 0.0 {
                self.velocity *= wish_speed.max(real_speed) / new_speed;
            }
        }
    }

    pub(super) fn air_accelerate(&mut self, wish_dir: Vec3, wish_speed: f32) {
        const AIR_FORWARD_ACCEL: f32 = 1.00001;
        const BUNNY_ACCEL: f32 = 0.1593;
        const BUNNY_TOP_SPEED: f32 = 925.0;
        const TURN_ACCEL: f32 = 4.0;
        const BACK_TO_SIDE_RATIO: f32 = 0.8;

        if wish_speed == 0.0 {
            return;
        }
        let mut wish_speed = wish_speed;

        let mut cur_vel = self.velocity;
        cur_vel[2] = 0.0;
        let cur_speed = cur_vel.length();

        if wish_speed > cur_speed * 1.01 {
            let accel_speed =
                cur_speed + AIR_FORWARD_ACCEL * self.max_player_speed * self.frame_time;
            if accel_speed < wish_speed {
                wish_speed = accel_speed;
            }
        } else {
            let mut f = (BUNNY_TOP_SPEED - cur_speed) / (BUNNY_TOP_SPEED - self.max_player_speed);
            if f < 0.0 {
                f = 0.0;
            }
            wish_speed = cur_speed.max(self.max_player_speed)
                + BUNNY_ACCEL * f * self.max_player_speed * self.frame_time;
        }
        let wish_vel = wish_dir * wish_speed;
        let mut accel_dir = wish_vel - cur_vel;
        let add_speed = accel_dir.normalize();

        let mut accel_speed = TURN_ACCEL * self.max_player_speed * self.frame_time;
        if accel_speed > add_speed {
            accel_speed = add_speed;
        }

        if BACK_TO_SIDE_RATIO < 1.0 {
            let mut cur_dir = cur_vel;
            cur_dir.normalize();
            let d = accel_dir.dot(cur_dir);
            if d < 0.0 {
                accel_dir = accel_dir.ma(-(1.0 - BACK_TO_SIDE_RATIO) * d, cur_dir);
            }
        }

        self.velocity = self.velocity.ma(accel_speed, accel_dir);
    }

    pub(super) fn air_control(&mut self, wish_dir: Vec3, wish_speed: f32) {
        if self.side_push != 0.0 || wish_speed == 0.0 {
            return;
        }
        let z_speed = self.velocity[2];
        self.velocity[2] = 0.0;
        let speed = self.velocity.normalize();

        let d = self.velocity.dot(wish_dir);
        let k = 32.0 * PM_AIRCONTROL * d * d * self.frame_time;

        if d > 0.0 {
            // Direction cannot change while slowing down.
            for i in 0..2 {
                self.velocity[i] = self.velocity[i] * speed + wish_dir[i] * k;
            }
            self.velocity.normalize();
        }

        for i in 0..2 {
            self.velocity[i] *= speed;
        }
        self.velocity[2] = z_speed;
    }

    pub(super) fn add_currents(&self, wish_vel: &mut Vec3) {
        if self.ladder && self.velocity[2].abs() <= DEFAULT_LADDERSPEED {
            if self.ps.view_angles[0] <= -15.0 && self.forward_push > 0.0 {
                wish_vel[2] = DEFAULT_LADDERSPEED;
            } else if self.ps.view_angles[0] >= 15.0 && self.forward_push > 0.0 {
                wish_vel[2] = -DEFAULT_LADDERSPEED;
            } else if self.up_push > 0.0 {
                wish_vel[2] = DEFAULT_LADDERSPEED;
            } else if self.up_push < 0.0 {
                wish_vel[2] = -DEFAULT_LADDERSPEED;
            } else {
                wish_vel[2] = 0.0;
            }
            wish_vel[0] = wish_vel[0].clamp(-25.0, 25.0);
            wish_vel[1] = wish_vel[1].clamp(-25.0, 25.0);
        }
    }

    pub(super) fn water_move(&mut self) {
        let mut wish_vel =
            Vec3::from_fn(|i| self.forward[i] * self.forward_push + self.right[i] * self.side_push);
        if self.forward_push == 0.0 && self.side_push == 0.0 && self.up_push == 0.0 {
            wish_vel[2] -= 60.0;
        } else {
            wish_vel[2] += self.up_push;
        }

        self.add_currents(&mut wish_vel);

        let mut wish_dir = wish_vel;
        let mut wish_speed = wish_dir.normalize();
        if wish_speed > self.max_player_speed {
            wish_speed = self.max_player_speed;
        }
        wish_speed *= 0.5;

        self.accelerate(wish_dir, wish_speed, PM_WATERACCELERATE);
        self.step_slide_move();
    }

    pub(super) fn add_gravity(&mut self) {
        self.velocity[2] -= self.ps.gravity as f32 * self.frame_time;
    }

    pub(super) fn move_walk(&mut self) {
        let fmove = self.forward_push;
        let smove = self.side_push;

        let mut wish_vel = Vec3::new(
            self.forward[0] * fmove + self.right[0] * smove,
            self.forward[1] * fmove + self.right[1] * smove,
            0.0,
        );
        self.add_currents(&mut wish_vel);

        let mut wish_dir = wish_vel;
        let mut wish_speed = wish_dir.normalize();

        let max_speed = if self.ps.stats.crouch_time != 0 {
            self.max_crouched_speed
        } else if self.cmd.buttons & BUTTON_WALK != 0 && self.feature(PMFEAT_WALK) {
            self.max_walk_speed
        } else {
            self.max_player_speed
        };
        if wish_speed > max_speed {
            wish_speed = max_speed;
        }

        if self.ladder {
            self.accelerate(wish_dir, wish_speed, PM_ACCELERATE);
            if wish_vel[2] == 0.0 {
                let gravity = self.ps.gravity as f32 * self.frame_time;
                if self.velocity[2] > 0.0 {
                    self.velocity[2] -= gravity;
                    if self.velocity[2] < 0.0 {
                        self.velocity[2] = 0.0;
                    }
                } else {
                    self.velocity[2] += gravity;
                    if self.velocity[2] > 0.0 {
                        self.velocity[2] = 0.0;
                    }
                }
            }
            self.step_slide_move();
        } else if self.ground_entity != -1 {
            if self.velocity[2] > 0.0 {
                self.velocity[2] = 0.0;
            }
            self.accelerate(wish_dir, wish_speed, PM_ACCELERATE);

            // Negative gravity fields pull the player off the ground.
            if self.ps.gravity > 0 {
                if self.velocity[2] > 0.0 {
                    self.velocity[2] = 0.0;
                }
            } else {
                self.add_gravity();
            }

            if self.velocity[0] == 0.0 && self.velocity[1] == 0.0 {
                return;
            }
            self.step_slide_move();
        } else if self.feature(PMFEAT_AIRCONTROL) && !self.feature(PMFEAT_FWDBUNNY) {
            let wish_speed2 = wish_speed;
            let mut accel = if self.velocity.dot(wish_dir) < 0.0
                && !self.flag(PMF_WALLJUMPING)
                && self.ps.stats.knockback <= 0
            {
                PM_AIRDECELERATE
            } else {
                PM_AIRACCELERATE
            };
            if self.flag(PMF_WALLJUMPING) {
                accel = 0.0;
            }
            if smove != 0.0 && fmove == 0.0 && self.ps.stats.knockback <= 0 {
                if wish_speed > PM_WISHSPEED {
                    wish_speed = PM_WISHSPEED;
                }
                accel = PM_STRAFEBUNNYACCEL;
            }

            self.accelerate(wish_dir, wish_speed, accel);
            if !self.flag(PMF_WALLJUMPING) && self.ps.stats.knockback <= 0 {
                self.air_control(wish_dir, wish_speed2);
            }

            self.add_gravity();
            self.step_slide_move();
        } else {
            let mut inhibit = false;
            let accelerating = self.velocity.dot(wish_dir) > 0.0;
            let decelerating = self.velocity.dot(wish_dir) < -0.0;

            if self.flag(PMF_WALLJUMPING)
                && self.ps.stats.wall_jump_time
                    >= PM_WALLJUMP_TIMEDELAY - PM_AIRCONTROL_BOUNCE_DELAY
            {
                inhibit = true;
            }
            if self.flag(PMF_DASHING)
                && self.ps.stats.dash_time >= PM_DASHJUMP_TIMEDELAY - PM_AIRCONTROL_BOUNCE_DELAY
            {
                inhibit = true;
            }
            if !self.feature(PMFEAT_FWDBUNNY) || self.ps.stats.forward_time > 0 {
                inhibit = true;
            }

            if accelerating && !inhibit && smove == 0.0 && fmove != 0.0 {
                self.air_accelerate(wish_dir, wish_speed);
            } else {
                let mut air_control = true;
                let wish_speed2 = wish_speed;
                let mut accel = if decelerating && !self.flag(PMF_WALLJUMPING) {
                    PM_AIRDECELERATE
                } else {
                    PM_AIRACCELERATE
                };
                if self.flag(PMF_WALLJUMPING) {
                    accel = 0.0;
                    air_control = false;
                }
                if self.flag(PMF_DASHING)
                    && self.ps.stats.dash_time >= PM_DASHJUMP_TIMEDELAY - PM_AIRCONTROL_BOUNCE_DELAY
                {
                    air_control = false;
                }
                if !self.feature(PMFEAT_AIRCONTROL) {
                    air_control = false;
                }

                if air_control && smove != 0.0 && fmove == 0.0 {
                    if wish_speed > PM_WISHSPEED {
                        wish_speed = PM_WISHSPEED;
                    }
                    self.accelerate(wish_dir, wish_speed, PM_STRAFEBUNNYACCEL);
                    self.air_control(wish_dir, wish_speed2);
                } else {
                    self.accelerate(wish_dir, wish_speed, accel);
                }
            }

            self.add_gravity();
            self.step_slide_move();
        }
    }

    pub(super) fn fly_move(&mut self, clip: bool) {
        let mut max_speed = self.max_player_speed * 1.5;
        let special = self.cmd.buttons & BUTTON_SPECIAL != 0;
        if special {
            max_speed *= 2.0;
        }

        let speed = self.velocity.length_fast();
        if speed < 1.0 {
            self.velocity = Vec3::ZERO;
        } else {
            let friction = PM_FRICTION * 1.5;
            let control = if speed < PM_DECELERATE {
                PM_DECELERATE
            } else {
                speed
            };
            let drop = control * friction * self.frame_time;
            let mut new_speed = speed - drop;
            if new_speed < 0.0 {
                new_speed = 0.0;
            }
            self.velocity *= new_speed / speed;
        }

        let (mut fmove, mut smove) = (self.forward_push, self.side_push);
        if special {
            fmove *= 2.0;
            smove *= 2.0;
        }
        self.forward.normalize();
        self.right.normalize();

        let mut wish_vel = Vec3::from_fn(|i| self.forward[i] * fmove + self.right[i] * smove);
        wish_vel[2] += self.up_push;
        let mut wish_dir = wish_vel;
        let mut wish_speed = wish_dir.normalize();
        if wish_speed > max_speed {
            wish_speed = max_speed;
        }

        let add_speed = wish_speed - self.velocity.dot(wish_dir);
        if add_speed > 0.0 {
            let mut accel_speed = PM_ACCELERATE * self.frame_time * wish_speed;
            if accel_speed > add_speed {
                accel_speed = add_speed;
            }
            for i in 0..3 {
                self.velocity[i] += accel_speed * wish_dir[i];
            }
        }

        if clip {
            let end = Vec3::from_fn(|i| self.origin[i] + self.frame_time * self.velocity[i]);
            let trace = self.trace(self.origin, self.ps.mins, self.ps.maxs, end);
            self.origin = trace.end_position;
        } else {
            self.origin = self.origin.ma(self.frame_time, self.velocity);
        }
    }
}
