use super::types::{clip_velocity, is_walkable};
use super::*;

impl<'a, W: PmoveWorld + ?Sized> Mover<'a, W> {
    pub(super) fn good_position(&self, origin: Vec3) -> bool {
        if self.ps.pm_type == PmType::Spectator {
            return true;
        }
        let trace = self.trace(origin, self.ps.mins, self.ps.maxs, origin);
        trace.fraction == 1.0 && !trace.start_solid
    }

    pub(super) fn calc_good_position(&self, given: Vec3) -> (CalcPosition, Vec3) {
        const SIDE_SHIFT_SIGNS: [f32; 3] = [0.0, -1.0, 1.0];
        const Z_SHIFT_SIGNS: [f32; 3] = [0.0, 1.0, -1.0];
        const SHIFT_DISTANCE: f32 = 1.0 / 8.0;
        let one_over_sqrt2 = 1.0 / 2.0f32.sqrt();
        let one_over_sqrt3 = 1.0 / 3.0f32.sqrt();

        for z in 0..3 {
            for y in 0..3 {
                for x in 0..3 {
                    let mut shift =
                        Vec3::new(SIDE_SHIFT_SIGNS[x], SIDE_SHIFT_SIGNS[y], Z_SHIFT_SIGNS[z]);
                    let shifts = usize::from(x > 0) + usize::from(y > 0) + usize::from(z > 0);
                    if shifts > 0 {
                        let mut s = SHIFT_DISTANCE;
                        if shifts == 2 {
                            s *= one_over_sqrt2;
                        } else if shifts == 3 {
                            s *= one_over_sqrt3;
                        }
                        shift *= s;
                    }
                    let shifted = Vec3::new(
                        given[0] + shift[0],
                        given[1] + shift[1],
                        given[2] + shift[2],
                    );
                    if self.good_position(shifted) {
                        return (
                            if shifts > 0 {
                                CalcPosition::Corrected
                            } else {
                                CalcPosition::WasGood
                            },
                            shifted,
                        );
                    }
                }
            }
        }
        (CalcPosition::Unsolved, given)
    }

    pub(super) fn unstick_position(&mut self) {
        if self.rules.skip_collision {
            return;
        }
        match self.calc_good_position(self.origin) {
            (CalcPosition::WasGood, _) => {}
            (CalcPosition::Corrected, good) => self.origin = good,
            (CalcPosition::Unsolved, _) => self.origin = self.previous_origin,
        }
    }

    pub(super) fn categorize_position(&mut self) {
        if self.velocity[2] > 180.0 {
            self.ps.flags &= !PMF_ON_GROUND;
            self.ground_entity = -1;
        } else {
            let trace = if !self.rules.skip_collision {
                let point = Vec3::new(
                    self.origin[0],
                    self.origin[1],
                    (f64::from(self.origin[2]) - 0.25) as f32,
                );
                self.trace(self.origin, self.ps.mins, self.ps.maxs, point)
            } else {
                PmTrace::miss(self.origin)
            };

            self.ground_normal = trace.plane_normal;
            self.ground_surface_flags = trace.surface_flags;

            if trace.fraction == 1.0 || (!is_walkable(trace.plane_normal) && !trace.start_solid) {
                self.ground_entity = -1;
                self.ps.flags &= !PMF_ON_GROUND;
            } else {
                self.ground_entity = trace.entity;

                // Hitting solid ground ends a water jump.
                if self.flag(PMF_TIME_WATERJUMP) {
                    self.ps.flags &= !(PMF_TIME_WATERJUMP | PMF_TIME_LAND | PMF_TIME_TELEPORT);
                    self.ps.pm_time = 0;
                }
                self.ps.flags |= PMF_ON_GROUND;
            }

            if self.touch.len() < MAX_TOUCH && trace.fraction < 1.0 {
                self.touch.push(trace.entity);
            }
        }

        self.water_level = 0;
        self.water_type = 0;

        let sample2 = (self.ps.view_height - self.ps.mins[2]) as i32;
        let sample1 = sample2 / 2;
        let below = self.origin[2] + self.ps.mins[2];
        let mut point = Vec3::new(self.origin[0], self.origin[1], below + 1.0);
        let contents = self.world.point_contents(point);
        if contents & MASK_WATER != 0 {
            self.water_type = contents;
            self.water_level = 1;
            point[2] = below + sample1 as f32;
            if self.world.point_contents(point) & MASK_WATER != 0 {
                self.water_level = 2;
                point[2] = below + sample2 as f32;
                if self.world.point_contents(point) & MASK_WATER != 0 {
                    self.water_level = 3;
                }
            }
        }
    }

    pub(super) fn clear_dash(&mut self) {
        self.ps.flags &= !PMF_DASHING;
        self.ps.stats.dash_time = 0;
    }

    pub(super) fn clear_wall_jump(&mut self) {
        self.ps.flags &= !(PMF_WALLJUMPING | PMF_WALLJUMPCOUNT);
        self.ps.stats.wall_jump_time = 0;
    }

    pub(super) fn clip_to_ground_when_leaving(&mut self) {
        if self.ground_normal[2] > 0.0
            && self.velocity[2] < 0.0
            && self.ground_normal.dot2(self.velocity) > 0.0
        {
            self.velocity = clip_velocity(self.velocity, self.ground_normal, PM_OVERBOUNCE);
        }
    }

    pub(super) fn check_zoom(&mut self) {
        if self.ps.pm_type != PmType::Normal {
            self.ps.stats.zoom_time = 0;
            return;
        }
        let msec = i32::from(self.cmd.msec);
        if self.cmd.buttons & BUTTON_ZOOM != 0 && self.feature(PMFEAT_ZOOM) {
            self.ps.stats.zoom_time = (self.ps.stats.zoom_time + msec).clamp(0, ZOOM_TIME);
        } else if self.ps.stats.zoom_time > 0 {
            self.ps.stats.zoom_time = (self.ps.stats.zoom_time - msec).clamp(0, ZOOM_TIME);
        }
    }

    pub(super) fn crouch_box(crouch_time: i32) -> (Vec3, Vec3, f32) {
        let fraction = crouch_time as f32 / CROUCH_TIME as f32;
        let height = PLAYER_STAND_VIEWHEIGHT as f32
            - fraction * (PLAYER_STAND_VIEWHEIGHT - PLAYER_CROUCH_VIEWHEIGHT) as f32;
        (
            PLAYER_STAND_MINS.lerp(PLAYER_CROUCH_MINS, fraction),
            PLAYER_STAND_MAXS.lerp(PLAYER_CROUCH_MAXS, fraction),
            height,
        )
    }

    pub(super) fn adjust_bbox(&mut self) {
        match self.ps.pm_type {
            PmType::Gib => {
                self.ps.stats.crouch_time = 0;
                self.ps.maxs = PLAYER_GIB_MAXS;
                self.ps.mins = PLAYER_GIB_MINS;
                self.ps.view_height = PLAYER_GIB_VIEWHEIGHT as f32;
                return;
            }
            PmType::Freeze | PmType::Chasecam => {
                self.ps.stats.crouch_time = 0;
                self.ps.view_height = 0.0;
                return;
            }
            PmType::Spectator => {
                self.ps.stats.crouch_time = 0;
                self.ps.view_height = PLAYER_STAND_VIEWHEIGHT as f32;
            }
            PmType::Normal => {}
        }

        let msec = i32::from(self.cmd.msec);
        if self.up_push < 0.0
            && self.feature(PMFEAT_CROUCH)
            && self.ps.stats.wall_jump_time < PM_WALLJUMP_TIMEDELAY - PM_SPECIAL_CROUCH_INHIBIT
            && self.ps.stats.dash_time < PM_DASHJUMP_TIMEDELAY - PM_SPECIAL_CROUCH_INHIBIT
        {
            self.ps.stats.crouch_time = (self.ps.stats.crouch_time + msec).clamp(0, CROUCH_TIME);
            let (mins, maxs, height) = Self::crouch_box(self.ps.stats.crouch_time);
            self.ps.mins = mins;
            self.ps.maxs = maxs;
            self.ps.view_height = height;
            return;
        }

        if self.ps.stats.crouch_time != 0 {
            let (cur_mins, cur_maxs, cur_height) = Self::crouch_box(self.ps.stats.crouch_time);
            if msec == 0 {
                self.ps.mins = cur_mins;
                self.ps.maxs = cur_maxs;
                self.ps.view_height = cur_height;
                return;
            }

            let new_time = (self.ps.stats.crouch_time - msec).clamp(0, CROUCH_TIME);
            let (wish_mins, wish_maxs, wish_height) = Self::crouch_box(new_time);

            let trace = self.trace(self.origin, wish_mins, wish_maxs, self.origin);
            if trace.all_solid || trace.start_solid {
                self.ps.mins = cur_mins;
                self.ps.maxs = cur_maxs;
                self.ps.view_height = cur_height;
                return;
            }

            self.ps.stats.crouch_time = new_time;
            self.ps.mins = wish_mins;
            self.ps.maxs = wish_maxs;
            self.ps.view_height = wish_height;
            return;
        }

        self.ps.mins = PLAYER_STAND_MINS;
        self.ps.maxs = PLAYER_STAND_MAXS;
        self.ps.view_height = PLAYER_STAND_VIEWHEIGHT as f32;
    }

    pub(super) fn apply_mouse_angles_clamp(&mut self) {
        const LIMIT: i32 = 16384;
        for i in 0..3 {
            let mut temp = i32::from(self.cmd.angles[i].wrapping_add(self.ps.delta_angles[i]));
            if i == 0 {
                if temp > LIMIT - 1 {
                    self.ps.delta_angles[i] = (LIMIT - 1 - i32::from(self.cmd.angles[i])) as i16;
                    temp = LIMIT - 1;
                } else if temp < -LIMIT + 1 {
                    self.ps.delta_angles[i] = (-LIMIT + 1 - i32::from(self.cmd.angles[i])) as i16;
                    temp = -LIMIT + 1;
                }
            }
            self.ps.view_angles[i] = short_to_angle(temp as i16);
        }

        let Basis { forward, right, up } =
            Angles::from_array(self.ps.view_angles.to_array()).to_vectors();
        self.forward = forward;
        self.right = right;
        self.up = up;
        self.flat_forward = Vec3::new(forward[0], forward[1], 0.0);
        self.flat_forward.normalize();
    }

    pub(super) fn tick_timers(&mut self) {
        let msec = i32::from(self.cmd.msec);
        let ps = &mut *self.ps;

        if ps.pm_time != 0 {
            let step = (msec >> 3).max(1);
            if step >= ps.pm_time {
                ps.flags &= !(PMF_TIME_WATERJUMP | PMF_TIME_LAND | PMF_TIME_TELEPORT);
                ps.pm_time = 0;
            } else {
                ps.pm_time -= step;
            }
        }

        let count_down = |value: &mut i32| {
            if *value > 0 {
                *value -= msec;
            } else if *value < 0 {
                *value = 0;
            }
        };
        count_down(&mut ps.stats.no_user_control);
        count_down(&mut ps.stats.knockback);
        count_down(&mut ps.stats.dash_time);
        count_down(&mut ps.stats.wall_jump_time);
        count_down(&mut ps.stats.no_auto_attack);
        count_down(&mut ps.stats.stun);
        count_down(&mut ps.stats.forward_time);

        if ps.stats.crouch_slide_time > 0 {
            ps.stats.crouch_slide_time -= msec;
            if ps.stats.crouch_slide_time <= 0 {
                ps.stats.crouch_slide_time = if ps.flags & PMF_CROUCH_SLIDING != 0 {
                    PM_CROUCHSLIDE_TIMEDELAY
                } else {
                    0
                };
                ps.flags &= !PMF_CROUCH_SLIDING;
            }
        }
    }
}
