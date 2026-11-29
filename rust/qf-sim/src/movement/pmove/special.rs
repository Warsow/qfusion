use super::types::{clip_velocity, is_walkable};
use super::*;

impl<'a, W: PmoveWorld + ?Sized> Mover<'a, W> {
    pub(super) fn player_touch_wall(&self, directions: usize, max_z_normal: f32) -> Vec3 {
        let zero = Vec3::ZERO;
        let (pm_mins, pm_maxs) = (self.ps.mins, self.ps.maxs);

        // Cheap early-out that must over-approximate every individual check below.
        let mut mins = Vec3::new(pm_mins[0] - pm_maxs[0], pm_mins[1] - pm_maxs[0], 0.0);
        let mut maxs = Vec3::new(pm_maxs[0] + pm_maxs[0], pm_maxs[1] + pm_maxs[0], 0.0);
        if self.velocity[0] > 0.0 {
            maxs[0] += self.velocity[0] * 0.015;
        } else {
            mins[0] += self.velocity[0] * 0.015;
        }
        if self.velocity[1] > 0.0 {
            maxs[1] += self.velocity[1] * 0.015;
        } else {
            mins[1] += self.velocity[1] * 0.015;
        }
        let trace = self.trace(self.origin, mins, maxs, self.origin);
        if !trace.all_solid && trace.fraction == 1.0 {
            return zero;
        }

        let pi = std::f64::consts::PI;
        let mut r: f32 = if self.side_push > 0.0 {
            (-pi / 2.0) as f32
        } else if self.side_push < 0.0 {
            (pi / 2.0) as f32
        } else if self.forward_push > 0.0 {
            0.0
        } else {
            pi as f32
        };
        let alternate = self.side_push == 0.0 || self.forward_push == 0.0;
        let mut d: f32 = 0.0;
        let yaw = f64::from(self.ps.view_angles[1]);

        for i in 0..directions {
            if i != 0 {
                if alternate {
                    r = (f64::from(r) + pi) as f32;
                }
                if (!alternate && i % 2 == 0) || (alternate && i % 4 == 0) {
                    r -= 2.0 * d;
                } else if !alternate || (alternate && i % 4 == 2) {
                    r += d;
                    d = (f64::from(d) + std::f64::consts::TAU / directions as f64) as f32;
                    r += d;
                }
            }

            let angle = (yaw * pi) / 180.0 + f64::from(r);
            let dx = angle.cos() as f32;
            let dy = angle.sin() as f32;

            let mut m = if dx == 0.0 {
                pm_maxs[1]
            } else if dy == 0.0 {
                pm_maxs[0]
            } else if (dx / pm_maxs[0]).abs() > (dy / pm_maxs[1]).abs() {
                (pm_maxs[0] / dx).abs()
            } else {
                (pm_maxs[1] / dy).abs()
            };
            m += pm_maxs[0];

            let dir = Vec3::new(
                self.origin[0] + dx * m + self.velocity[0] * 0.015,
                self.origin[1] + dy * m + self.velocity[1] * 0.015,
                self.origin[2],
            );
            let trace = self.trace(self.origin, zero, zero, dir);
            if trace.all_solid {
                return zero;
            }
            if trace.fraction == 1.0 {
                continue;
            }
            if trace.surface_flags & (SURF_SKY | SURF_NOWALLJUMP) != 0 {
                continue;
            }
            if trace.entity > 0 && self.world.is_player_entity(trace.entity) {
                continue;
            }
            if trace.fraction > 0.0 && trace.plane_normal[2].abs() < max_z_normal {
                return trace.plane_normal;
            }
        }
        zero
    }

    pub(super) fn check_jump(&mut self) {
        if self.up_push < 10.0 {
            if !self.feature(PMFEAT_CONTINOUSJUMP) {
                self.ps.flags &= !PMF_JUMP_HELD;
            }
            return;
        }
        if !self.feature(PMFEAT_CONTINOUSJUMP) && self.flag(PMF_JUMP_HELD) {
            return;
        }
        if self.ps.pm_type != PmType::Normal {
            return;
        }
        if self.water_level >= 2 {
            self.ground_entity = -1;
            return;
        }
        if self.ground_entity == -1 || !self.feature(PMFEAT_JUMP) {
            return;
        }
        if !self.feature(PMFEAT_CONTINOUSJUMP) {
            self.ps.flags |= PMF_JUMP_HELD;
        }
        self.ground_entity = -1;

        self.clip_to_ground_when_leaving();

        if self.velocity[2] > 100.0 {
            self.emit(PmEvent::DoubleJump, 0);
            self.velocity[2] += self.jump_player_speed;
        } else if self.velocity[2] > 0.0 {
            self.emit(PmEvent::Jump, 0);
            self.velocity[2] += self.jump_player_speed;
        } else {
            self.emit(PmEvent::Jump, 0);
            self.velocity[2] = self.jump_player_speed;
        }

        self.ps.flags &= !PMF_JUMPPAD_TIME;
        self.clear_dash();
        self.clear_wall_jump();
    }

    pub(super) fn check_dash(&mut self) {
        if self.cmd.buttons & BUTTON_SPECIAL == 0 {
            self.ps.flags &= !PMF_SPECIAL_HELD;
        }
        if self.ps.pm_type != PmType::Normal
            || self.ps.stats.dash_time > 0
            || self.ps.stats.knockback > 0
        {
            return;
        }

        if self.cmd.buttons & BUTTON_SPECIAL != 0
            && self.ground_entity != -1
            && self.feature(PMFEAT_DASH)
        {
            if self.flag(PMF_SPECIAL_HELD) {
                return;
            }
            self.ps.flags &= !PMF_JUMPPAD_TIME;
            self.clear_wall_jump();
            self.ps.flags |= PMF_DASHING | PMF_SPECIAL_HELD;
            self.ground_entity = -1;

            self.clip_to_ground_when_leaving();

            let up_speed = if self.velocity[2] <= 0.0 {
                PM_DASHUPSPEED
            } else {
                PM_DASHUPSPEED + self.velocity[2]
            };

            let mut dash_dir = Vec3::ZERO.ma(self.forward_push, self.flat_forward);
            dash_dir = dash_dir.ma(self.side_push, self.right);
            dash_dir[2] = 0.0;
            if dash_dir.length() < 0.01 {
                dash_dir = self.flat_forward;
            }
            dash_dir.normalize();

            let actual_velocity = self.velocity.normalize2d();
            dash_dir = if actual_velocity <= self.dash_player_speed {
                dash_dir * self.dash_player_speed
            } else {
                dash_dir * actual_velocity
            };

            self.velocity = dash_dir;
            self.velocity[2] = up_speed;
            self.ps.stats.dash_time = PM_DASHJUMP_TIMEDELAY;

            if self.side_push.abs() > 10.0 && self.side_push.abs() >= self.forward_push.abs() {
                self.emit(PmEvent::Dash, if self.side_push > 0.0 { 2 } else { 1 });
            } else if self.forward_push < -10.0 {
                self.emit(PmEvent::Dash, 3);
            } else {
                self.emit(PmEvent::Dash, 0);
            }
        } else if self.ground_entity == -1 {
            self.ps.flags &= !PMF_DASHING;
        }
    }

    pub(super) fn check_wall_jump(&mut self) {
        if self.cmd.buttons & BUTTON_SPECIAL == 0 {
            self.ps.flags &= !PMF_SPECIAL_HELD;
        }
        if self.ground_entity != -1 {
            self.ps.flags &= !(PMF_WALLJUMPING | PMF_WALLJUMPCOUNT);
        }
        if self.flag(PMF_WALLJUMPING) && self.velocity[2] < 0.0 {
            self.ps.flags &= !PMF_WALLJUMPING;
        }
        if self.ps.stats.wall_jump_time <= 0 {
            self.ps.flags &= !PMF_WALLJUMPCOUNT;
        }
        if self.ps.pm_type != PmType::Normal {
            return;
        }
        // No wall jump during the first 100 ms of a dash jump.
        if self.flag(PMF_DASHING) && self.ps.stats.dash_time > PM_DASHJUMP_TIMEDELAY - 100 {
            return;
        }

        if self.ground_entity == -1
            && self.cmd.buttons & BUTTON_SPECIAL != 0
            && self.feature(PMFEAT_WALLJUMP)
            && !self.flag(PMF_WALLJUMPCOUNT)
            && self.ps.stats.wall_jump_time <= 0
            && !self.rules.skip_collision
        {
            let point = Vec3::new(self.origin[0], self.origin[1], self.origin[2] - STEP_SIZE);
            let h_speed = Vec3::new(self.velocity[0], self.velocity[1], 0.0).length();
            let trace = self.trace(self.origin, self.ps.mins, self.ps.maxs, point);

            // Not within a step of the ground, unless jumping or moving fast upwards.
            if self.up_push >= 10.0
                || (h_speed > self.ps.stats.dash_speed as f32 && self.velocity[2] > 8.0)
                || trace.fraction == 1.0
                || (!is_walkable(trace.plane_normal) && !trace.start_solid)
            {
                let normal = self.player_touch_wall(20, 0.3);
                if normal.length() == 0.0 {
                    return;
                }

                if !self.flag(PMF_SPECIAL_HELD) && !self.flag(PMF_WALLJUMPING) {
                    let old_up_velocity = self.velocity[2];
                    self.velocity[2] = 0.0;
                    let mut h_speed = self.velocity.normalize2d();

                    if self.ps.stats.stun > 0 {
                        self.velocity = clip_velocity(self.velocity, normal, 1.0);
                        self.velocity = self.velocity.ma(PM_FAILEDWJBOUNCEFACTOR, normal);
                        self.velocity.normalize();
                        self.velocity *= h_speed;
                        self.velocity[2] =
                            if old_up_velocity + PM_FAILEDWJUPSPEED > PM_FAILEDWJUPSPEED {
                                old_up_velocity
                            } else {
                                old_up_velocity + PM_FAILEDWJUPSPEED
                            };
                    } else {
                        self.velocity = clip_velocity(self.velocity, normal, 1.0005);
                        self.velocity = self.velocity.ma(PM_WJBOUNCEFACTOR, normal);
                        let min_speed = (self.max_walk_speed + self.max_player_speed) * 0.5;
                        if h_speed < min_speed {
                            h_speed = min_speed;
                        }
                        self.velocity.normalize();
                        self.velocity *= h_speed;
                        self.velocity[2] = if old_up_velocity > PM_WJUPSPEED {
                            old_up_velocity
                        } else {
                            PM_WJUPSPEED
                        };
                    }

                    self.clear_dash();
                    self.ps.flags &= !PMF_JUMPPAD_TIME;
                    self.ps.flags |= PMF_WALLJUMPING | PMF_SPECIAL_HELD | PMF_WALLJUMPCOUNT;

                    let direction = i32::from(dir_to_byte(normal));
                    if self.ps.stats.stun > 0 {
                        self.ps.stats.wall_jump_time = PM_WALLJUMP_FAILED_TIMEDELAY;
                        self.emit(PmEvent::WallJumpFailed, direction);
                    } else {
                        self.ps.stats.wall_jump_time = PM_WALLJUMP_TIMEDELAY;
                        self.emit(PmEvent::WallJump, direction);
                    }
                }
            }
        } else {
            self.ps.flags &= !PMF_WALLJUMPING;
        }
    }

    pub(super) fn check_crouch_slide(&mut self) {
        if !self.feature(PMFEAT_CROUCHSLIDING) {
            return;
        }
        let h_speed = self.velocity.length_xy();
        if self.up_push < 0.0 && h_speed > self.max_walk_speed {
            if self.ps.stats.crouch_slide_time > 0 || self.ground_entity != -1 {
                return;
            }
            self.ps.flags |= PMF_CROUCH_SLIDING;
            self.ps.stats.crouch_slide_time = PM_CROUCHSLIDE + PM_CROUCHSLIDE_FADE;
        } else if self.flag(PMF_CROUCH_SLIDING) {
            self.ps.stats.crouch_slide_time =
                self.ps.stats.crouch_slide_time.min(PM_CROUCHSLIDE_FADE);
        }
    }

    pub(super) fn check_special_movement(&mut self) {
        self.pm_ladder = false;
        if self.ps.pm_time != 0 {
            return;
        }
        self.ladder = false;

        if !self.rules.skip_collision && !self.rules.skip_ladders {
            let spot = self.origin.ma(1.0, self.flat_forward);
            let trace = self.trace(self.origin, self.ps.mins, self.ps.maxs, spot);
            if trace.fraction < 1.0 && trace.surface_flags & SURF_LADDER != 0 {
                self.ladder = true;
                self.pm_ladder = true;
            }
        }

        if self.water_level != 2 {
            return;
        }
        let mut spot = self.origin.ma(30.0, self.flat_forward);
        spot[2] += 4.0;
        if self.world.point_contents(spot) & CONTENTS_SOLID == 0 {
            return;
        }
        spot[2] += 16.0;
        if self.world.point_contents(spot) != 0 {
            return;
        }

        self.velocity = self.flat_forward * 50.0;
        self.velocity[2] = 350.0;
        self.ps.flags |= PMF_TIME_WATERJUMP;
        self.ps.pm_time = 255;
    }
}
