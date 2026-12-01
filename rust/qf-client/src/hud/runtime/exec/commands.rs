use qf_content::hud::ast::NumExpr;
use qf_content::hud::constants::MATCH_STATE_PLAYTIME;
use qf_content::items;
use qf_render::canvas::{Canvas, HAnchor, HudAlign, HudModelDraw, VAnchor};
use qf_sim::combat::WeaponId;

use super::super::env::HudEnv;
use super::super::widgets::{self};
use super::cursor::{anchor_h, custom_weapon_icon};

impl super::eval::HudExecutor {
    #[allow(clippy::too_many_arguments)]
    pub(super) fn draw_pic_var(
        &self,
        env: &HudEnv,
        canvas: &mut Canvas,
        val: &NumExpr,
        min: &NumExpr,
        max: &NumExpr,
        first_img: &NumExpr,
        last_img: &NumExpr,
        pattern: &str,
    ) {
        let value = self
            .value(val, env)
            .clamp(self.value(min, env), self.value(max, env));
        let minimum = self.value(min, env);
        let maximum = self.value(max, env);
        let first = self.value(first_img, env);
        let last = self.value(last_img, env);
        let fraction = if maximum > minimum {
            (value - minimum) / (maximum - minimum)
        } else {
            0.0
        };
        let file_number = (first + fraction * (last - first)).round() as i32;
        let name = pattern.replace("##", &file_number.to_string());
        self.aligned_pic(&name, env, canvas, [0.0, 0.0, 1.0, 1.0], 0.0);
    }

    pub(super) fn draw_clock(&self, env: &HudEnv, canvas: &mut Canvas) {
        if env.toggles.show_timer == 0 || env.match_state > MATCH_STATE_PLAYTIME {
            return;
        }
        let total_ms = env.clock_ms.max(0);
        let total_seconds = total_ms / 1000;
        let mut text = if env.race {
            format!(
                "{:02}:{:02}.{}",
                total_seconds / 60,
                total_seconds % 60,
                (total_ms / 100) % 10
            )
        } else {
            format!("{:02}:{:02}", total_seconds / 60, total_seconds % 60)
        };
        if env.respawn_time > 0.0 {
            text.push_str(&format!(
                " R:{:02}",
                env.respawn_time.ceil().max(0.0) as i32
            ));
        }
        self.aligned_text(canvas, text, false, self.state.color);
    }

    pub(super) fn draw_obituaries(
        &self,
        env: &HudEnv,
        canvas: &mut Canvas,
        internal_align: f32,
        icon_size: f32,
    ) {
        if !env.toggles.show_obituaries {
            return;
        }
        let align = HudAlign::new(anchor_h(internal_align as i32), VAnchor::Top);
        let icon = (icon_size * env.vid_h_factor()).max(1.0);
        let line_height = self.state.font.size_px.max(icon) * 1.2;
        let y0 = self.state.cursor_y;
        for (index, entry) in env.tracker.obituaries.iter().rev().enumerate() {
            let y = y0 + index as f32 * line_height;
            let attacker = entry.attacker.as_deref().unwrap_or("WORLD");
            let attacker_w = attacker.chars().count() as f32 * self.state.font.size_px * 0.55;
            let victim_w = entry.victim.chars().count() as f32 * self.state.font.size_px * 0.55;
            let total = attacker_w + icon + victim_w + 8.0;
            let x = align.horizontal_align(self.state.cursor_x, total);
            widgets::draw_text(
                canvas,
                self.state.font.clone(),
                HudAlign::new(HAnchor::Left, VAnchor::Top),
                x,
                y,
                widgets::team_color(env, entry.attacker_team),
                true,
                Some(attacker_w + 1.0),
                attacker,
            );
            if let Some(item) = items::item_by_tag(entry.weapon_tag) {
                if let Some(shader) = item.icon {
                    widgets::draw_pic(
                        canvas,
                        env,
                        shader,
                        x + attacker_w + 4.0,
                        y,
                        icon,
                        icon,
                        [0.0, 0.0, 1.0, 1.0],
                        0.0,
                        [1.0; 4],
                    );
                }
            }
            widgets::draw_text(
                canvas,
                self.state.font.clone(),
                HudAlign::new(HAnchor::Left, VAnchor::Top),
                x + attacker_w + icon + 8.0,
                y,
                widgets::team_color(env, entry.victim_team),
                true,
                Some(victim_w + 1.0),
                &entry.victim,
            );
        }
    }

    pub(super) fn draw_awards(&self, env: &HudEnv, canvas: &mut Canvas) {
        if !env.toggles.show_awards {
            return;
        }
        if let Some(award) = env.tracker.awards.last() {
            self.aligned_text(canvas, &award.text, true, self.state.color);
        }
    }

    pub(super) fn draw_key(&self, env: &HudEnv, canvas: &mut Canvas, key: &str) {
        if !env.toggles.show_pressed_keys {
            return;
        }
        let (pressed, shader) = match key.to_ascii_lowercase().as_str() {
            "forward" => (env.tracker.keys.forward, "gfx/hud/keys/key_forward"),
            "backward" => (env.tracker.keys.backward, "gfx/hud/keys/key_back"),
            "left" => (env.tracker.keys.left, "gfx/hud/keys/key_left"),
            "right" => (env.tracker.keys.right, "gfx/hud/keys/key_right"),
            "fire" => (env.tracker.keys.fire, "gfx/hud/keys/act_fire"),
            "jump" => (env.tracker.keys.jump, "gfx/hud/keys/act_jump"),
            "crouch" => (env.tracker.keys.crouch, "gfx/hud/keys/act_crouch"),
            "special" => (env.tracker.keys.special, "gfx/hud/keys/act_special"),
            _ => return,
        };
        let mut color = self.state.color;
        color[3] = if pressed { 1.0 } else { 0.5 };
        let [x, y] = self.box_origin();
        widgets::draw_pic(
            canvas,
            env,
            shader,
            x,
            y,
            self.state.width,
            self.state.height,
            [0.0, 0.0, 1.0, 1.0],
            0.0,
            color,
        );
    }

    pub(super) fn draw_weapon_icons(
        &self,
        env: &HudEnv,
        canvas: &mut Canvas,
        off_x: f32,
        off_y: f32,
        width: f32,
        height: f32,
    ) {
        let slots = widgets::weapon_list(env);
        let count = slots.len();
        if count == 0 {
            return;
        }
        let step_x = off_x * env.vid_w_factor();
        let step_y = off_y * env.vid_h_factor();
        let width = (if width > 0.0 { width } else { 32.0 }) * env.vid_w_factor();
        let height = (if height > 0.0 { height } else { 32.0 }) * env.vid_h_factor();
        for (index, slot) in slots.iter().enumerate() {
            let centered = index as f32 - count as f32 * 0.5;
            let x = self
                .state
                .align
                .horizontal_align(self.state.cursor_x + step_x * centered, width);
            let y = self
                .state
                .align
                .vertical_align(self.state.cursor_y + step_y * centered, height);
            if slot.selected {
                let shader = self
                    .state
                    .custom_weapon_select
                    .as_deref()
                    .unwrap_or("gfx/hud/select");
                widgets::draw_pic(
                    canvas,
                    env,
                    shader,
                    x,
                    y,
                    width,
                    height,
                    [0.0, 0.0, 1.0, 1.0],
                    0.0,
                    [1.0, 1.0, 1.0, 0.5],
                );
            }
            if let Some(shader) =
                custom_weapon_icon(&self.state, slot).or_else(|| widgets::weapon_icon(env, slot))
            {
                widgets::draw_pic(
                    canvas,
                    env,
                    shader,
                    x,
                    y,
                    width,
                    height,
                    [0.0, 0.0, 1.0, 1.0],
                    0.0,
                    [1.0; 4],
                );
            }
        }
    }

    pub(super) fn draw_weapon_ammo(
        &self,
        env: &HudEnv,
        canvas: &mut Canvas,
        off_x: f32,
        off_y: f32,
        font_size: f32,
        strong: bool,
    ) {
        let slots = widgets::weapon_list(env);
        let count = slots.len();
        if count == 0 {
            return;
        }
        let step_x = off_x * env.vid_w_factor();
        let step_y = off_y * env.vid_h_factor();
        let char_size = (if font_size > 0.0 { font_size } else { 12.0 }) * env.vid_h_factor();
        for (index, slot) in slots.iter().enumerate() {
            if slot.weapon == WeaponId::Gunblade {
                continue;
            }
            let ammo = if strong {
                slot.ammo as i32
            } else if slot.selected {
                env.weak_ammo
            } else {
                0
            };
            if ammo <= 0 {
                continue;
            }
            let centered = index as f32 - count as f32 * 0.5;
            canvas.draw_sbnums(
                ammo,
                self.state.cursor_x + step_x * centered,
                self.state.cursor_y + step_y * centered,
                char_size,
                char_size,
                self.state.align,
                [1.0, 1.0, 1.0, if slot.selected { 1.0 } else { 0.5 }],
            );
        }
    }

    pub(super) fn draw_weapon_cross(
        &self,
        env: &HudEnv,
        canvas: &mut Canvas,
        ammo_offset: f32,
        ammo_size: f32,
    ) {
        if env.tracker.weapon_cross_ms <= 0.0 {
            return;
        }
        let alpha = (env.tracker.weapon_cross_ms / 600.0).clamp(0.0, 1.0);
        let quarter = self.state.width * 0.5;
        let [x, y] = self.box_origin();
        for (name, dx, dy) in [
            (
                "gfx/hud/weaponcross/top",
                0.0,
                -ammo_offset * env.vid_h_factor(),
            ),
            (
                "gfx/hud/weaponcross/right",
                ammo_offset * env.vid_w_factor(),
                0.0,
            ),
            (
                "gfx/hud/weaponcross/bottom",
                0.0,
                ammo_offset * env.vid_h_factor(),
            ),
            (
                "gfx/hud/weaponcross/left",
                -ammo_offset * env.vid_w_factor(),
                0.0,
            ),
        ] {
            widgets::draw_pic(
                canvas,
                env,
                name,
                x + dx + quarter * 0.5,
                y + dy + quarter * 0.5,
                quarter.max(ammo_size),
                self.state.height * 0.5,
                [0.0, 0.0, 1.0, 1.0],
                0.0,
                [1.0, 1.0, 1.0, alpha],
            );
        }
    }

    pub(super) fn draw_model_item(
        &self,
        env: &HudEnv,
        canvas: &mut Canvas,
        tag: i32,
        shader: Option<String>,
    ) {
        if let Some(item) = items::item_by_tag(tag) {
            self.draw_model(
                env,
                canvas,
                item.models.iter().map(ToString::to_string).collect(),
                shader,
            );
        }
    }

    pub(super) fn draw_model(
        &self,
        env: &HudEnv,
        canvas: &mut Canvas,
        models: Vec<String>,
        shader_override: Option<String>,
    ) {
        if models.is_empty() {
            return;
        }
        let [x, y] = self.box_origin();
        canvas.draw_model(HudModelDraw {
            models,
            shader_override,
            x,
            y,
            w: self.state.width,
            h: self.state.height,
            yaw_degrees: (self.state.rotation_speed[1] * env.time_secs).rem_euclid(360.0),
        });
    }
}
