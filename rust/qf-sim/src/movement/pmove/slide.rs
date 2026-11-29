use super::types::{clip_velocity, is_walkable};
use super::*;

impl<'a, W: PmoveWorld + ?Sized> Mover<'a, W> {
    pub(super) fn slide_move(&mut self) -> u32 {
        let old_velocity = self.velocity;
        let mut last_valid_origin = self.origin;
        let mut remaining_time = self.frame_time;
        let mut blocked = 0;

        if self.ground_entity != -1 && self.ground_normal[2] == 1.0 && self.velocity[2] < 0.0 {
            self.velocity[2] = 0.0;
        }

        if self.rules.skip_collision {
            self.origin = self.origin.ma(remaining_time, self.velocity);
            return blocked;
        }

        let mut planes = [Vec3::ZERO; MAX_CLIP_PLANES];
        let mut num_planes = 0;
        let (mins, maxs) = (self.ps.mins, self.ps.maxs);

        for _ in 0..4 {
            let end = self.origin.ma(remaining_time, self.velocity);
            let trace = self.trace(self.origin, mins, maxs, end);
            if trace.all_solid {
                self.origin = last_valid_origin;
                return SLIDEMOVEFLAG_TRAPPED;
            }
            if trace.fraction > 0.0 {
                self.origin = trace.end_position;
                last_valid_origin = trace.end_position;
            }
            if trace.fraction == 1.0 {
                break;
            }
            self.add_touch_entity(trace.entity);

            blocked |= SLIDEMOVEFLAG_BLOCKED;
            if f64::from(trace.plane_normal[2]) < SLIDEMOVE_PLANEINTERACT_EPSILON {
                blocked |= SLIDEMOVEFLAG_WALL_BLOCKED;
            }
            remaining_time -= trace.fraction * remaining_time;

            let mut repeated = false;
            for plane in &planes[..num_planes] {
                if f64::from(trace.plane_normal.dot(*plane)) > 1.0 - SLIDEMOVE_PLANEINTERACT_EPSILON
                {
                    self.velocity = Vec3::new(
                        trace.plane_normal[0] + self.velocity[0],
                        trace.plane_normal[1] + self.velocity[1],
                        trace.plane_normal[2] + self.velocity[2],
                    );
                    repeated = true;
                    break;
                }
            }
            if repeated {
                continue;
            }
            if num_planes >= MAX_CLIP_PLANES {
                self.velocity = Vec3::ZERO;
                return SLIDEMOVEFLAG_TRAPPED;
            }
            planes[num_planes] = trace.plane_normal;
            num_planes += 1;

            let touches =
                |v: Vec3, plane: Vec3| f64::from(v.dot(plane)) >= SLIDEMOVE_PLANEINTERACT_EPSILON;
            for i in 0..num_planes {
                if touches(self.velocity, planes[i]) {
                    continue;
                }
                self.velocity = clip_velocity(self.velocity, planes[i], PM_OVERBOUNCE);
                for j in 0..num_planes {
                    if j == i || touches(self.velocity, planes[j]) {
                        continue;
                    }
                    self.velocity = clip_velocity(self.velocity, planes[j], PM_OVERBOUNCE);
                    if touches(self.velocity, planes[i]) {
                        continue;
                    }
                    let mut dir = planes[i].cross(planes[j]);
                    dir.normalize();
                    let value = dir.dot(self.velocity);
                    self.velocity = dir * value;
                    for k in 0..num_planes {
                        if j == k || i == k || touches(self.velocity, planes[k]) {
                            continue;
                        }
                        self.velocity = Vec3::ZERO;
                        break;
                    }
                }
            }
        }

        if self.ps.pm_time != 0 {
            self.velocity = old_velocity;
        }
        blocked
    }

    pub(super) fn step_slide_move(&mut self) {
        let start_o = self.origin;
        let start_v = self.velocity;
        let blocked = self.slide_move();
        if self.rules.skip_collision {
            return;
        }

        let down_o = self.origin;
        let down_v = self.velocity;
        let (mins, maxs) = (self.ps.mins, self.ps.maxs);

        let mut up = start_o;
        up[2] += STEP_SIZE;
        if self.trace(up, mins, maxs, up).all_solid {
            return;
        }

        self.origin = up;
        self.velocity = start_v;
        self.slide_move();

        let mut down = self.origin;
        down[2] -= STEP_SIZE;
        let trace = self.trace(self.origin, mins, maxs, down);
        if !trace.all_solid {
            self.origin = trace.end_position;
        }
        let up = self.origin;

        let down_dist = (down_o[0] - start_o[0]) * (down_o[0] - start_o[0])
            + (down_o[1] - start_o[1]) * (down_o[1] - start_o[1]);
        let up_dist = (up[0] - start_o[0]) * (up[0] - start_o[0])
            + (up[1] - start_o[1]) * (up[1] - start_o[1]);

        if down_dist >= up_dist
            || trace.all_solid
            || (trace.fraction != 1.0 && !is_walkable(trace.plane_normal))
        {
            self.origin = down_o;
            self.velocity = down_v;
            return;
        }

        // Only a vertical step (or the exit of a ramp) reports a step height.
        if blocked & SLIDEMOVEFLAG_WALL_BLOCKED != 0
            || f64::from(trace.plane_normal[2]) == 1.0 - SLIDEMOVE_PLANEINTERACT_EPSILON
        {
            self.step = self.origin[2] - self.previous_origin[2];
        }

        let hspeed = (start_v[0] * start_v[0] + start_v[1] * start_v[1]).sqrt();
        if hspeed != 0.0 && is_walkable(trace.plane_normal) {
            if f64::from(trace.plane_normal[2]) >= 1.0 - SLIDEMOVE_PLANEINTERACT_EPSILON {
                self.velocity = start_v;
            } else {
                self.velocity.normalize2d();
                self.velocity[0] *= hspeed;
                self.velocity[1] *= hspeed;
            }
        }

        // Walking along a plane keeps the vertical velocity of the direct slide.
        self.velocity[2] = down_v[2];
    }
}
