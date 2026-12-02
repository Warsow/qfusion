//! Parsed-HUD statement evaluator and execution entry points.
//!
//! [`crate::hud::runtime::exec::HudExecutor`] does not return an error and does
//! not execute a script environment of its own. It consumes a parsed
//! [`qf_content::hud::HudProgram`] and a snapshot-like
//! [`crate::hud::runtime::env::HudEnv`], evaluates numeric expressions through
//! [`qf_content::hud::HudStatProvider`], and appends supported draw operations to
//! a [`qf_render::canvas::Canvas`]. The script is conditional,
//! stateful only through the executor's cursor state, and has no control flow
//! beyond nested `if`/`ifnot` blocks.
#![allow(
    clippy::assign_op_pattern,
    clippy::collapsible_if,
    clippy::too_many_arguments
)]

use qf_content::hud::ast::{FontSizeArg, HudProgram, HudStmt, NumExpr, StrOrExpr};
use qf_content::hud::{HudStat, HudStatProvider};
use qf_content::items;
use qf_render::canvas::font::strip_color_tokens;
use qf_render::canvas::{Canvas, FontStyle, HudAlign};

use super::super::env::HudEnv;
use super::super::widgets::{self};
use super::cursor::{CursorState, ScaleMode, anchor_h, anchor_v, format_number};
/// Stateful interpreter for a parsed Warsow-style HUD program.
///
/// The stateful portion is [`crate::hud::runtime::exec::CursorState`]: every call to
/// [`crate::hud::runtime::exec::HudExecutor::execute`] resets it before processing statements. The
/// environment and canvas are borrowed for an execution; the environment is
/// read, and supported draw statements append commands or model entries.
#[derive(Default)]
pub struct HudExecutor {
    /// Current cursor, size, alignment, color, font, rotation, and custom-icon
    /// state used by the statements being executed.
    pub state: CursorState,
}

impl HudExecutor {
    /// Creates an executor with [`crate::hud::runtime::exec::CursorState::default`].
    ///
    /// The fresh state is enough to execute an ordinary HUD program. Calling
    /// [`crate::hud::runtime::exec::HudExecutor::execute`] later resets it again before the new program
    /// starts.
    pub fn new() -> Self {
        Self::default()
    }

    /// Executes `program` using `env` and appends any supported rendering commands
    /// to `canvas`.
    ///
    /// The executor resets [`crate::hud::runtime::exec::CursorState`] to its defaults before the first
    /// statement. A nested `if`/`ifnot` body executes in the same state, so cursor
    /// and style changes inside it remain observable after the block. Numeric
    /// expressions are evaluated against `env`; integer statements truncate their
    /// evaluated `f32` with a Rust `as i32` conversion. `execute` does not clear
    /// `canvas`, return an error, or roll back already-appended commands.
    ///
    /// Precache, touch-action, and other statements that have no presentation
    /// implementation are ignored for rendering. Parsing diagnostics belong to
    /// the [`qf_content::hud::HudProgram`] returned by the HUD parser and are not re-emitted here.
    pub fn execute(&mut self, program: &HudProgram, env: &HudEnv, canvas: &mut Canvas) {
        self.state = CursorState::default();
        self.execute_body(&program.statements, env, canvas);
    }

    /// Parses no input and executes an already-parsed `program` with fresh state.
    ///
    /// This is a convenience for a one-shot execution: it creates a new
    /// [`crate::hud::runtime::exec::HudExecutor`], calls
    /// [`crate::hud::runtime::exec::HudExecutor::execute`], and leaves `canvas`
    /// as the accumulated rendering result. Existing canvas contents are retained.
    ///
    /// # Examples
    ///
    /// ```
    /// use qf_client::hud::runtime::{HudEnv, HudExecutor};
    /// use qf_content::hud::parse_hud_script;
    /// use qf_render::canvas::Canvas;
    ///
    /// let program = parse_hud_script(
    ///     "example",
    ///     "setCursor 10 20\nsetSize 32 32\ndrawPicByName cursor",
    /// );
    /// assert!(program.warnings.is_empty());
    /// let env = HudEnv::new(800.0, 600.0);
    /// let mut canvas = Canvas::default();
    ///
    /// HudExecutor::execute_program(&program, &env, &mut canvas);
    ///
    /// assert_eq!(canvas.commands.len(), 1);
    /// ```
    pub fn execute_program(program: &HudProgram, env: &HudEnv, canvas: &mut Canvas) {
        HudExecutor::new().execute(program, env, canvas);
    }

    /// Executes a slice of statements sequentially with shared executor state.
    ///
    /// Nested `if` and `ifnot` bodies call this method recursively, so style,
    /// cursor, and alignment changes persist after a conditional body.
    pub(super) fn execute_body(
        &mut self,
        statements: &[HudStmt],
        env: &HudEnv,
        canvas: &mut Canvas,
    ) {
        for statement in statements {
            self.execute_statement(statement, env, canvas);
        }
    }

    /// Evaluates a numeric expression against `env`.
    pub(super) fn value(&self, expression: &NumExpr, env: &HudEnv) -> f32 {
        expression.eval(env)
    }

    /// Evaluates `expression` and converts the result to `i32`.
    ///
    /// The conversion uses a Rust `as i32` cast, truncating a finite fractional
    /// value and saturating out-of-range floating-point values as Rust defines.
    pub(super) fn int_value(&self, expression: &NumExpr, env: &HudEnv) -> i32 {
        self.value(expression, env) as i32
    }

    /// Computes the top-left origin of the current cursor box after alignment.
    ///
    /// The result applies [`crate::hud::runtime::exec::CursorState::align`] to `cursor_x`, `cursor_y`,
    /// `width`, and `height`.
    pub(super) fn box_origin(&self) -> [f32; 2] {
        self.state.align.place(
            self.state.cursor_x,
            self.state.cursor_y,
            self.state.width,
            self.state.height,
        )
    }

    /// Adds an aligned picture command for `shader` to `canvas`.
    ///
    /// The current box origin and size, UV rectangle, rotation, and RGBA state
    /// supply the picture inputs.
    pub(super) fn aligned_pic(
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

    /// Adds an aligned styled-text command for `text` to `canvas`.
    ///
    /// The text uses the current font and alignment, cursor position, supplied
    /// color, and the `parse` color-token setting. This helper does not apply a
    /// maximum text width.
    pub(super) fn aligned_text(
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

    /// Dispatches one parsed HUD statement and updates state or appends rendering
    /// commands as its implementation defines.
    ///
    /// Conditions evaluate numeric expressions and treat any nonzero integer
    /// result as true. The executor ignores unsupported presentation-only
    /// statements such as precache and touch-action commands.
    pub(super) fn execute_statement(
        &mut self,
        statement: &HudStmt,
        env: &HudEnv,
        canvas: &mut Canvas,
    ) {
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
}
