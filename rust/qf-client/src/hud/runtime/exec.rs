#![allow(
    clippy::assign_op_pattern,
    clippy::collapsible_if,
    clippy::too_many_arguments
)]
use qf_content::hud::HudStat;
use qf_content::hud::HudStatProvider;
use qf_content::hud::ast::{FontSizeArg, HudProgram, HudStmt, NumExpr, StrOrExpr};
use qf_content::hud::constants::{HEIGHT, MATCH_STATE_PLAYTIME, WIDTH};
use qf_content::items;
use qf_sim::combat::WeaponId;

use qf_render::canvas::font::strip_color_tokens;
use qf_render::canvas::{Canvas, FontSpec, FontStyle, HAnchor, HudAlign, HudModelDraw, VAnchor};

use super::env::HudEnv;
use super::widgets::{self, WeaponSlot};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ScaleMode {
    Default,
    NoScale,
    Width,
    Height,
}

impl ScaleMode {
    fn from_value(value: i32) -> Self {
        match value {
            1 => Self::NoScale,
            2 => Self::Width,
            3 => Self::Height,
            _ => Self::Default,
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct CursorState {
    pub cursor_x: f32,
    pub cursor_y: f32,
    pub width: f32,
    pub height: f32,
    pub scale_mode: ScaleMode,
    pub align: HudAlign,
    pub color: [f32; 4],
    pub font: FontSpec,
    pub rotation_speed: [f32; 3],
    pub custom_weapon_select: Option<String>,
    pub custom_weapon_pics: [Option<String>; 10],
    pub custom_nogun_pics: [Option<String>; 10],
    pub touch_weapon_drop_offset: [f32; 2],
}

impl Default for CursorState {
    fn default() -> Self {
        Self {
            cursor_x: 0.0,
            cursor_y: 0.0,
            width: 0.0,
            height: 0.0,
            scale_mode: ScaleMode::Default,
            align: HudAlign::default(),
            color: [1.0; 4],
            font: FontSpec {
                family: "Droid Sans".into(),
                style: FontStyle::Normal,
                size_px: 14.0,
            },
            rotation_speed: [0.0; 3],
            custom_weapon_select: None,
            custom_weapon_pics: std::array::from_fn(|_| None),
            custom_nogun_pics: std::array::from_fn(|_| None),
            touch_weapon_drop_offset: [0.0; 2],
        }
    }
}

impl CursorState {
    pub fn scale_x(&self, value: f32, env: &HudEnv) -> f32 {
        match self.scale_mode {
            ScaleMode::NoScale | ScaleMode::Height => match self.scale_mode {
                ScaleMode::NoScale => value,
                _ => value * env.vid_h_factor(),
            },
            ScaleMode::Width | ScaleMode::Default => value * env.vid_w_factor(),
        }
    }

    pub fn scale_y(&self, value: f32, env: &HudEnv) -> f32 {
        match self.scale_mode {
            ScaleMode::NoScale => value,
            ScaleMode::Width => value * env.vid_w_factor(),
            ScaleMode::Height | ScaleMode::Default => value * env.vid_h_factor(),
        }
    }
}

impl HudEnv {
    pub(crate) fn vid_w_factor(&self) -> f32 {
        self.vid_width / WIDTH as f32
    }

    pub(crate) fn vid_h_factor(&self) -> f32 {
        self.vid_height / HEIGHT as f32
    }
}

#[derive(Default)]
pub struct HudExecutor {
    pub state: CursorState,
}

impl HudExecutor {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn execute(&mut self, program: &HudProgram, env: &HudEnv, canvas: &mut Canvas) {
        self.state = CursorState::default();
        self.execute_body(&program.statements, env, canvas);
    }

    pub fn execute_program(program: &HudProgram, env: &HudEnv, canvas: &mut Canvas) {
        HudExecutor::new().execute(program, env, canvas);
    }

    fn execute_body(&mut self, statements: &[HudStmt], env: &HudEnv, canvas: &mut Canvas) {
        for statement in statements {
            self.execute_statement(statement, env, canvas);
        }
    }

    fn value(&self, expression: &NumExpr, env: &HudEnv) -> f32 {
        expression.eval(env)
    }

    fn int_value(&self, expression: &NumExpr, env: &HudEnv) -> i32 {
        self.value(expression, env) as i32
    }

    fn box_origin(&self) -> [f32; 2] {
        self.state.align.place(
            self.state.cursor_x,
            self.state.cursor_y,
            self.state.width,
            self.state.height,
        )
    }

    fn aligned_pic(
        &self,
        shader: &str,
        env: &HudEnv,
        canvas: &mut Canvas,
        uv: [f32; 4],
        rotation: f32,
    ) {
        let [x, y] = self.box_origin();
        widgets::draw_pic(
            canvas,
            env,
            shader,
            x,
            y,
            self.state.width,
            self.state.height,
            uv,
            rotation,
            self.state.color,
        );
    }

    fn aligned_text(
        &self,
        canvas: &mut Canvas,
        text: impl Into<String>,
        parse: bool,
        color: [f32; 4],
    ) {
        widgets::draw_text(
            canvas,
            self.state.font.clone(),
            self.state.align,
            self.state.cursor_x,
            self.state.cursor_y,
            color,
            parse,
            None,
            text,
        );
    }

    fn execute_statement(&mut self, statement: &HudStmt, env: &HudEnv, canvas: &mut Canvas) {
        match statement {
            HudStmt::If {
                cond,
                negated,
                body,
            } => {
                let condition = self.int_value(cond, env) != 0;
                if condition != *negated {
                    self.execute_body(body, env, canvas);
                }
            }
            HudStmt::Precache(_) => {}
            HudStmt::SetScale(value) => {
                self.state.scale_mode = ScaleMode::from_value(self.int_value(value, env));
            }
            HudStmt::SetCursor(x, y) => {
                self.state.cursor_x = self.state.scale_x(self.value(x, env), env).round();
                self.state.cursor_y = self.state.scale_y(self.value(y, env), env).round();
            }
            HudStmt::SetCursorX(x) => {
                self.state.cursor_x = self.state.scale_x(self.value(x, env), env).round();
            }
            HudStmt::SetCursorY(y) => {
                self.state.cursor_y = self.state.scale_y(self.value(y, env), env).round();
            }
            HudStmt::MoveCursor(dx, dy) => {
                self.state.cursor_x =
                    self.state.cursor_x + self.state.scale_x(self.value(dx, env), env);
                self.state.cursor_y =
                    self.state.cursor_y + self.state.scale_y(self.value(dy, env), env);
            }
            HudStmt::SetAlign(horizontal, vertical) => {
                self.state.align = HudAlign::new(
                    anchor_h(self.int_value(horizontal, env)),
                    anchor_v(self.int_value(vertical, env)),
                );
            }
            HudStmt::SetSize(width, height) => {
                self.state.width = self.state.scale_x(self.value(width, env), env).round();
                self.state.height = self.state.scale_y(self.value(height, env), env).round();
            }
            HudStmt::SetWidth(width) => {
                self.state.width = self.state.scale_x(self.value(width, env), env).round();
            }
            HudStmt::SetHeight(height) => {
                self.state.height = self.state.scale_y(self.value(height, env), env).round();
            }
            HudStmt::SetColor(channels) => {
                self.state.color =
                    std::array::from_fn(|index| self.value(&channels[index], env).clamp(0.0, 1.0));
            }
            HudStmt::SetColorAlpha(alpha) => {
                self.state.color[3] = self.value(alpha, env).clamp(0.0, 1.0);
            }
            HudStmt::SetColorToTeamColor(team) => {
                self.state.color = widgets::team_color(env, self.int_value(team, env));
                self.state.color[3] = 1.0;
            }
            HudStmt::SetRotationSpeed(speed) => {
                self.state.rotation_speed =
                    std::array::from_fn(|index| self.value(&speed[index], env));
            }
            HudStmt::SetFontFamily(family) | HudStmt::SetSpecialFontFamily(family) => {
                self.state.font.family = match family {
                    StrOrExpr::String(value) => value.clone(),
                    StrOrExpr::Expr(value) => env
                        .config_strings
                        .get(self.int_value(value, env))
                        .to_owned(),
                };
            }
            HudStmt::SetFontSize(size) => {
                self.state.font.size_px = match size {
                    FontSizeArg::Expr(value) => self.value(value, env).ceil().max(1.0),
                    FontSizeArg::String(name)
                        if name.eq_ignore_ascii_case("con_fontsystemsmall") =>
                    {
                        (14.0 * env.vid_h_factor()).max(8.0)
                    }
                    FontSizeArg::String(name)
                        if name.eq_ignore_ascii_case("con_fontsystemmedium") =>
                    {
                        (16.0 * env.vid_h_factor()).max(10.0)
                    }
                    FontSizeArg::String(name) if name.eq_ignore_ascii_case("con_fontsystembig") => {
                        (24.0 * env.vid_h_factor()).max(12.0)
                    }
                    FontSizeArg::String(number) => {
                        number.parse::<f32>().unwrap_or(14.0).ceil().max(1.0)
                    }
                };
            }
            HudStmt::SetFontStyle(style) => {
                self.state.font.style = match style.to_ascii_lowercase().as_str() {
                    "bold" => FontStyle::Bold,
                    "italic" => FontStyle::Italic,
                    "bolditalic" | "bold_italic" => FontStyle::BoldItalic,
                    _ => FontStyle::Normal,
                };
            }
            HudStmt::SetCustomWeaponIcons {
                weapon,
                has_gun,
                shader,
            } => {
                let Ok(index) = usize::try_from(self.int_value(weapon, env) - 1) else {
                    return;
                };
                if index < 10 {
                    if self.int_value(has_gun, env) != 0 {
                        self.state.custom_weapon_pics[index] = Some(shader.clone());
                    } else {
                        self.state.custom_nogun_pics[index] = Some(shader.clone());
                    }
                }
            }
            HudStmt::ResetCustomWeaponIcons => {
                self.state.custom_weapon_pics = std::array::from_fn(|_| None);
                self.state.custom_nogun_pics = std::array::from_fn(|_| None);
            }
            HudStmt::SetCustomWeaponSelect(shader) => {
                self.state.custom_weapon_select = Some(shader.clone());
            }
            HudStmt::SetTouchWeaponDropOffset(x, y) => {
                self.state.touch_weapon_drop_offset = [self.value(x, env), self.value(y, env)];
            }
            HudStmt::DrawPicByName(name) => {
                self.aligned_pic(name, env, canvas, [0.0, 0.0, 1.0, 1.0], 0.0)
            }
            HudStmt::DrawSubPicByName {
                name,
                s1,
                t1,
                s2,
                t2,
            } => {
                self.aligned_pic(
                    name,
                    env,
                    canvas,
                    [
                        self.value(s1, env),
                        self.value(t1, env),
                        self.value(s2, env),
                        self.value(t2, env),
                    ],
                    0.0,
                );
            }
            HudStmt::DrawRotatedPicByName { name, angle } => {
                self.aligned_pic(
                    name,
                    env,
                    canvas,
                    [0.0, 0.0, 1.0, 1.0],
                    self.value(angle, env),
                );
            }
            HudStmt::DrawPicByIndex(index) => {
                let index = self.int_value(index, env);
                if let Some(path) = env.images.get(index) {
                    self.aligned_pic(path, env, canvas, [0.0, 0.0, 1.0, 1.0], 0.0);
                }
            }
            HudStmt::DrawPicByItemIndex(tag) => {
                if let Some(item) = items::item_by_tag(self.int_value(tag, env)) {
                    if let Some(icon) = item.icon {
                        self.aligned_pic(icon, env, canvas, [0.0, 0.0, 1.0, 1.0], 0.0);
                    }
                }
            }
            HudStmt::DrawPicBar { val, max, name } => {
                canvas.draw_pic_bar(
                    name,
                    self.state.cursor_x,
                    self.state.cursor_y,
                    self.state.align,
                    self.state.width,
                    self.state.height,
                    self.int_value(val, env),
                    self.int_value(max, env),
                    self.state.color,
                );
            }
            HudStmt::DrawPicVar {
                val,
                min,
                max,
                first_img,
                last_img,
                pattern,
            } => {
                self.draw_pic_var(env, canvas, val, min, max, first_img, last_img, pattern);
            }
            HudStmt::DrawBar { val, max } => {
                canvas.draw_bar(
                    self.state.cursor_x,
                    self.state.cursor_y,
                    self.state.align,
                    self.state.width,
                    self.state.height,
                    self.int_value(val, env),
                    self.int_value(max, env),
                    self.state.color,
                    None,
                );
            }
            HudStmt::DrawNum(value) => {
                canvas.draw_sbnums(
                    self.int_value(value, env),
                    self.state.cursor_x,
                    self.state.cursor_y,
                    self.state.width,
                    self.state.height,
                    self.state.align,
                    self.state.color,
                );
            }
            HudStmt::DrawStretchNum(value) => {
                canvas.draw_stretch_sbnums(
                    self.int_value(value, env),
                    self.state.cursor_x,
                    self.state.cursor_y,
                    self.state.width,
                    self.state.height,
                    self.state.align,
                    self.state.color,
                );
            }
            HudStmt::DrawString(text) => {
                self.aligned_text(canvas, text.clone(), false, self.state.color)
            }
            HudStmt::DrawStringNum(value) => self.aligned_text(
                canvas,
                format_number(self.value(value, env)),
                false,
                self.state.color,
            ),
            HudStmt::DrawStringRepeat { text, count } => {
                self.aligned_text(
                    canvas,
                    text.repeat(self.int_value(count, env).max(0) as usize),
                    false,
                    self.state.color,
                );
            }
            HudStmt::DrawStringRepeatConfigString { text, index } => {
                let count = env
                    .config_strings
                    .get(self.int_value(index, env))
                    .parse::<usize>()
                    .unwrap_or(0);
                self.aligned_text(canvas, text.repeat(count), false, self.state.color);
            }
            HudStmt::DrawStatString(index) => {
                let value = env.config_strings.get(self.int_value(index, env));
                self.aligned_text(canvas, value, true, self.state.color);
            }
            HudStmt::DrawCleanStatString(index) => {
                let value = strip_color_tokens(env.config_strings.get(self.int_value(index, env)));
                self.aligned_text(canvas, value, false, self.state.color);
            }
            HudStmt::DrawItemName(tag) => {
                if let Some(item) = items::item_by_tag(self.int_value(tag, env)) {
                    self.aligned_text(canvas, item.name, false, self.state.color);
                }
            }
            HudStmt::DrawLocationName(location) => {
                let name = env.config_strings.get(self.int_value(location, env));
                self.aligned_text(canvas, name, true, self.state.color);
            }
            HudStmt::DrawPlayerName(id) => {
                if let Some(player) = env.player(self.int_value(id, env)) {
                    let [_, _, _, alpha] = self.state.color;
                    self.aligned_text(canvas, &player.name, true, [1.0, 1.0, 1.0, alpha]);
                }
            }
            HudStmt::DrawCleanPlayerName(id) => {
                if let Some(player) = env.player(self.int_value(id, env)) {
                    self.aligned_text(
                        canvas,
                        strip_color_tokens(&player.name),
                        false,
                        self.state.color,
                    );
                }
            }
            HudStmt::DrawClock => self.draw_clock(env, canvas),
            HudStmt::DrawTimer(value) => {
                let ticks = self.int_value(value, env);
                if ticks >= 0 {
                    let tenths = ticks;
                    let minutes = tenths / 600;
                    let seconds = (tenths / 10) % 60;
                    let decimal = tenths % 10;
                    self.aligned_text(
                        canvas,
                        format!("{minutes:02}:{seconds:02}.{decimal:01}"),
                        false,
                        self.state.color,
                    );
                }
            }
            HudStmt::DrawHelpString => {
                self.aligned_text(canvas, &env.help_text, true, self.state.color)
            }
            HudStmt::DrawPointing => {
                if env.toggles.show_pointed_player != 0 && env.pointed_player > 0 {
                    self.aligned_text(canvas, &env.pointing_text, true, self.state.color);
                }
            }
            HudStmt::DrawTeamMates => {
                if env.toggles.show_teammates != 0 && env.stat(HudStat::Scoreboard) == 0.0 {
                    widgets::draw_team_locations(canvas, env);
                }
            }
            HudStmt::DrawTeamInfo => {
                self.aligned_text(canvas, &env.team_info_text, true, self.state.color)
            }
            HudStmt::DrawObituaries {
                internal_align,
                icon_size,
            } => {
                self.draw_obituaries(
                    env,
                    canvas,
                    self.value(internal_align, env),
                    self.value(icon_size, env),
                );
            }
            HudStmt::DrawAwards => self.draw_awards(env, canvas),
            HudStmt::DrawCrosshair => {
                if !env.hide_crosshair {
                    widgets::draw_crosshair(
                        canvas,
                        env,
                        [self.state.cursor_x, self.state.cursor_y],
                    );
                }
            }
            HudStmt::DrawKeyState(key) => self.draw_key(env, canvas, key),
            HudStmt::DrawNetIcon => {
                if !env.net_icon.is_empty() {
                    self.aligned_pic(&env.net_icon, env, canvas, [0.0, 0.0, 1.0, 1.0], 0.0);
                }
            }
            HudStmt::DrawChat {
                pad_x,
                pad_y,
                shader,
            } => {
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
                    self.state.color,
                );
                let old_x = self.state.cursor_x;
                let old_y = self.state.cursor_y;
                self.state.cursor_x += self.state.scale_x(self.value(pad_x, env), env);
                self.state.cursor_y += self.state.scale_y(self.value(pad_y, env), env);
                self.aligned_text(canvas, &env.chat_text, true, self.state.color);
                self.state.cursor_x = old_x;
                self.state.cursor_y = old_y;
            }
            HudStmt::DrawWeaponIcon => {
                if let Some(icon) = widgets::active_weapon_icon(env) {
                    self.aligned_pic(icon, env, canvas, [0.0, 0.0, 1.0, 1.0], 0.0);
                }
            }
            HudStmt::DrawWeaponIcons { off_x, off_y, w, h } => {
                self.draw_weapon_icons(
                    env,
                    canvas,
                    self.value(off_x, env),
                    self.value(off_y, env),
                    self.value(w, env),
                    self.value(h, env),
                );
            }
            HudStmt::DrawWeaponWeakAmmo {
                off_x,
                off_y,
                font_size,
            } => {
                self.draw_weapon_ammo(
                    env,
                    canvas,
                    self.value(off_x, env),
                    self.value(off_y, env),
                    self.value(font_size, env),
                    false,
                );
            }
            HudStmt::DrawWeaponStrongAmmo {
                off_x,
                off_y,
                font_size,
            } => {
                self.draw_weapon_ammo(
                    env,
                    canvas,
                    self.value(off_x, env),
                    self.value(off_y, env),
                    self.value(font_size, env),
                    true,
                );
            }
            HudStmt::DrawWeaponCross {
                ammo_offset,
                ammo_size,
            } => {
                self.draw_weapon_cross(
                    env,
                    canvas,
                    self.value(ammo_offset, env),
                    self.value(ammo_size, env),
                );
            }
            HudStmt::DrawCaptureAreas(a, b, c) => {
                let [x, y, size] = [self.value(a, env), self.value(b, env), self.value(c, env)];
                for (offset, index) in [env.image_alpha, env.image_beta].into_iter().enumerate() {
                    if let Some(path) = env.images.get(index) {
                        widgets::draw_pic(
                            canvas,
                            env,
                            path,
                            x + offset as f32 * size,
                            y,
                            size,
                            size,
                            [0.0, 0.0, 1.0, 1.0],
                            0.0,
                            self.state.color,
                        );
                    }
                }
            }
            HudStmt::DrawMiniMap {
                draw_player_names,
                draw_item_names,
            } => {
                if env.toggles.show_minimap != 0 {
                    widgets::draw_minimap_for_env(
                        canvas,
                        env,
                        self.state.align,
                        self.state.cursor_x,
                        self.state.cursor_y,
                        self.state.width,
                        self.state.height,
                        self.state.color,
                        &self.state.font.family,
                        self.int_value(draw_player_names, env) != 0,
                        self.int_value(draw_item_names, env) != 0,
                    );
                }
            }
            HudStmt::DrawModelByIndex(index) => {
                self.draw_model_item(env, canvas, self.int_value(index, env), None)
            }
            HudStmt::DrawModelByItemIndex(tag) => {
                self.draw_model_item(env, canvas, self.int_value(tag, env), None)
            }
            HudStmt::DrawModelByName { model, shader } => {
                self.draw_model(
                    env,
                    canvas,
                    vec![model.clone()],
                    (!shader.is_empty() && shader != "0" && !shader.eq_ignore_ascii_case("null"))
                        .then_some(shader.clone()),
                );
            }
            HudStmt::TouchAttack
            | HudStmt::TouchJump
            | HudStmt::TouchSpecial
            | HudStmt::TouchCrouch
            | HudStmt::TouchView
            | HudStmt::TouchMove
            | HudStmt::TouchScores
            | HudStmt::TouchQuickMenu(_)
            | HudStmt::TouchDropItem(_)
            | HudStmt::TouchClassAction(_) => {}
        }
    }

    fn draw_pic_var(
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

    fn draw_clock(&self, env: &HudEnv, canvas: &mut Canvas) {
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

    fn draw_obituaries(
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

    fn draw_awards(&self, env: &HudEnv, canvas: &mut Canvas) {
        if !env.toggles.show_awards {
            return;
        }
        if let Some(award) = env.tracker.awards.last() {
            self.aligned_text(canvas, &award.text, true, self.state.color);
        }
    }

    fn draw_key(&self, env: &HudEnv, canvas: &mut Canvas, key: &str) {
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

    fn draw_weapon_icons(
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

    fn draw_weapon_ammo(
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

    fn draw_weapon_cross(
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

    fn draw_model_item(&self, env: &HudEnv, canvas: &mut Canvas, tag: i32, shader: Option<String>) {
        if let Some(item) = items::item_by_tag(tag) {
            self.draw_model(
                env,
                canvas,
                item.models.iter().map(ToString::to_string).collect(),
                shader,
            );
        }
    }

    fn draw_model(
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

fn anchor_h(value: i32) -> HAnchor {
    match value.clamp(1, 3) {
        1 => HAnchor::Left,
        3 => HAnchor::Right,
        _ => HAnchor::Center,
    }
}

fn anchor_v(value: i32) -> VAnchor {
    match value.clamp(1, 3) {
        1 => VAnchor::Top,
        3 => VAnchor::Bottom,
        _ => VAnchor::Middle,
    }
}

fn format_number(value: f32) -> String {
    if value.fract() == 0.0 {
        (value as i32).to_string()
    } else {
        value.to_string()
    }
}

fn custom_weapon_icon<'a>(state: &'a CursorState, slot: &WeaponSlot) -> Option<&'a str> {
    let index = usize::try_from(slot.tag - items::WEAP_GUNBLADE).ok()?;
    if slot.owned {
        state
            .custom_weapon_pics
            .get(index)
            .and_then(Option::as_deref)
    } else {
        state
            .custom_nogun_pics
            .get(index)
            .and_then(Option::as_deref)
    }
}
