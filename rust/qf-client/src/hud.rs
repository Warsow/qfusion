//! Minimal HUD system: anchored elements drawing coloured rectangles into a [`Canvas`].
//!
//! Everything here is pure (no GPU or window types) so layout and values are unit
//! tested; `render.rs` only uploads the canvas rectangles in a 2D overlay pass.
//! Elements read a [`HudState`] snapshot and never affect gameplay.
// Anchors and accessors beyond the first element are the extension surface for later elements.
#![allow(dead_code)]

use std::fmt::Write;

use qf_math::Vec3;
use serde::{Deserialize, Serialize};

use crate::hud_layout::{self, ElementLayout, HudLayout};

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Screen {
    pub width: f32,
    pub height: f32,
    /// Window scale factor (DPI); multiplied into element sizes.
    pub scale: f32,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub enum HAnchor {
    Left,
    Center,
    Right,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub enum VAnchor {
    Top,
    Middle,
    Bottom,
}

#[derive(Clone, Copy, Debug, PartialEq, Serialize, Deserialize)]
pub struct Anchor {
    pub horizontal: HAnchor,
    pub vertical: VAnchor,
    /// Distance from the anchored edge in logical pixels (scaled by DPI); positive moves inward.
    pub margin: [f32; 2],
}

impl Anchor {
    /// Top-left pixel position of a box of `size` pixels placed by this anchor.
    pub fn place(&self, screen: &Screen, size: [f32; 2]) -> [f32; 2] {
        let margin = [self.margin[0] * screen.scale, self.margin[1] * screen.scale];
        let x = match self.horizontal {
            HAnchor::Left => margin[0],
            HAnchor::Center => (screen.width - size[0]) * 0.5 + margin[0],
            HAnchor::Right => screen.width - size[0] - margin[0],
        };
        let y = match self.vertical {
            VAnchor::Top => margin[1],
            VAnchor::Middle => (screen.height - size[1]) * 0.5 + margin[1],
            VAnchor::Bottom => screen.height - size[1] - margin[1],
        };
        // Keep the box on screen when a saved layout came from a larger window.
        [
            x.min(screen.width - size[0]).max(0.0),
            y.min(screen.height - size[1]).max(0.0),
        ]
    }
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Rect {
    pub x: f32,
    pub y: f32,
    pub w: f32,
    pub h: f32,
    pub color: [f32; 4],
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct HudAlign {
    pub horizontal: HAnchor,
    pub vertical: VAnchor,
}

impl HudAlign {
    pub const fn new(horizontal: HAnchor, vertical: VAnchor) -> Self {
        Self {
            horizontal,
            vertical,
        }
    }

    pub fn place(self, x: f32, y: f32, w: f32, h: f32) -> [f32; 2] {
        [self.horizontal_align(x, w), self.vertical_align(y, h)]
    }

    pub fn horizontal_align(self, x: f32, w: f32) -> f32 {
        cg_horizontal_align_for_width(x, self.horizontal, w)
    }

    pub fn vertical_align(self, y: f32, h: f32) -> f32 {
        cg_vertical_align_for_height(y, self.vertical, h)
    }
}

pub fn cg_horizontal_align_for_width(x: f32, align: HAnchor, width: f32) -> f32 {
    match align {
        HAnchor::Left => x,
        HAnchor::Center => x - width * 0.5,
        HAnchor::Right => x - width,
    }
}

pub fn cg_vertical_align_for_height(y: f32, align: VAnchor, height: f32) -> f32 {
    match align {
        VAnchor::Top => y,
        VAnchor::Middle => y - height * 0.5,
        VAnchor::Bottom => y - height,
    }
}
impl Default for HAnchor {
    fn default() -> Self {
        Self::Left
    }
}

impl Default for VAnchor {
    fn default() -> Self {
        Self::Top
    }
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum HudBlend {
    Alpha,
    Additive,
    Custom(qf_content::shader::Blend),
}

impl HudBlend {
    pub fn factors(self) -> qf_content::shader::Blend {
        use qf_content::shader::{Blend, BlendFactor};
        match self {
            Self::Alpha => Blend {
                src: BlendFactor::SrcAlpha,
                dst: BlendFactor::OneMinusSrcAlpha,
            },
            Self::Additive => Blend {
                src: BlendFactor::One,
                dst: BlendFactor::One,
            },
            Self::Custom(blend) => blend,
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct HudQuad {
    pub shader: String,
    pub x: f32,
    pub y: f32,
    pub w: f32,
    pub h: f32,
    pub uv: [f32; 4],
    pub rotation: f32,
    pub color: [f32; 4],
    pub team_colors: Option<[[f32; 4]; 2]>,
    pub blend: HudBlend,
}

impl HudQuad {
    pub fn corners(&self) -> [[f32; 2]; 4] {
        rotated_quad_corners([self.x, self.y], [self.w, self.h], self.rotation)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FontStyle {
    Normal,
    Bold,
    Italic,
    BoldItalic,
}

#[derive(Clone, Debug, PartialEq)]
pub struct FontSpec {
    pub family: String,
    pub style: FontStyle,
    pub size_px: f32,
}

#[derive(Clone, Debug, PartialEq)]
pub struct SbNums {
    pub value: i32,
    pub align: HudAlign,
    pub x: f32,
    pub y: f32,
    pub char_w: f32,
    pub char_h: f32,
    pub color: [f32; 4],
}

#[derive(Clone, Debug, PartialEq)]
pub struct ProportionalBar {
    pub x: f32,
    pub y: f32,
    pub w: f32,
    pub h: f32,
    pub value: i32,
    pub max_value: i32,
    pub align: HudAlign,
    pub color: [f32; 4],
    pub shader: Option<String>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct StyledText {
    pub font: FontSpec,
    pub align: HudAlign,
    pub pos: [f32; 2],
    pub color: [f32; 4],
    pub parse_color_tokens: bool,
    pub max_width: Option<f32>,
    pub text: String,
}

#[derive(Clone, Debug, PartialEq)]
pub struct HudModelDraw {
    pub models: Vec<String>,
    pub shader_override: Option<String>,
    pub x: f32,
    pub y: f32,
    pub w: f32,
    pub h: f32,
    pub yaw_degrees: f32,
}
pub enum HudDrawCmd {
    Pic(HudQuad),
    SbNums(SbNums),
    ProportionalBar(ProportionalBar),
    Text(StyledText),
}

#[derive(Default)]
pub struct Canvas {
    pub rects: Vec<Rect>,
    pub commands: Vec<HudDrawCmd>,
    pub models_3d: Vec<HudModelDraw>,
}

impl Canvas {
    pub fn clear(&mut self) {
        self.rects.clear();
        self.commands.clear();
        self.models_3d.clear();
    }

    pub fn draw_model(&mut self, draw: HudModelDraw) {
        self.models_3d.push(draw);
    }

    pub fn draw_solid_rect(&mut self, x: f32, y: f32, w: f32, h: f32, color: [f32; 4]) {
        self.draw_sub_pic(
            "$whiteimage",
            x,
            y,
            w,
            h,
            [0.0, 0.0, 1.0, 1.0],
            0.0,
            color,
            HudBlend::Alpha,
            None,
        );
    }

    pub fn draw_pic(
        &mut self,
        shader: impl Into<String>,
        x: f32,
        y: f32,
        w: f32,
        h: f32,
        color: [f32; 4],
    ) {
        self.draw_sub_pic(
            shader,
            x,
            y,
            w,
            h,
            [0.0, 0.0, 1.0, 1.0],
            0.0,
            color,
            HudBlend::Alpha,
            None,
        );
    }

    #[allow(clippy::too_many_arguments)]
    pub fn draw_sub_pic(
        &mut self,
        shader: impl Into<String>,
        x: f32,
        y: f32,
        w: f32,
        h: f32,
        uv: [f32; 4],
        rotation: f32,
        color: [f32; 4],
        blend: HudBlend,
        team_colors: Option<[[f32; 4]; 2]>,
    ) {
        self.commands.push(HudDrawCmd::Pic(HudQuad {
            shader: shader.into(),
            x,
            y,
            w,
            h,
            uv,
            rotation,
            color,
            team_colors,
            blend,
        }));
    }

    pub fn draw_rotated_pic(
        &mut self,
        shader: impl Into<String>,
        x: f32,
        y: f32,
        w: f32,
        h: f32,
        angle: f32,
        color: [f32; 4],
    ) {
        self.draw_sub_pic(
            shader,
            x,
            y,
            w,
            h,
            [0.0, 0.0, 1.0, 1.0],
            angle,
            color,
            HudBlend::Alpha,
            None,
        );
    }

    pub fn draw_bar(
        &mut self,
        x: f32,
        y: f32,
        align: HudAlign,
        w: f32,
        h: f32,
        value: i32,
        max_value: i32,
        color: [f32; 4],
        shader: Option<&str>,
    ) {
        if value < 1 || max_value < 1 || w < 1.0 || h < 1.0 {
            return;
        }
        self.commands
            .push(HudDrawCmd::ProportionalBar(ProportionalBar {
                x,
                y,
                w,
                h,
                value,
                max_value,
                align,
                color,
                shader: shader.map(str::to_owned),
            }));
    }

    pub fn draw_pic_bar(
        &mut self,
        shader: &str,
        x: f32,
        y: f32,
        align: HudAlign,
        w: f32,
        h: f32,
        value: i32,
        max_value: i32,
        color: [f32; 4],
    ) {
        self.draw_bar(x, y, align, w, h, value, max_value, color, Some(shader));
    }

    pub fn draw_sbnums(
        &mut self,
        value: i32,
        x: f32,
        y: f32,
        char_w: f32,
        char_h: f32,
        align: HudAlign,
        color: [f32; 4],
    ) {
        self.commands.push(HudDrawCmd::SbNums(SbNums {
            value,
            align,
            x,
            y,
            char_w,
            char_h,
            color,
        }));
    }

    pub fn draw_stretch_sbnums(
        &mut self,
        value: i32,
        x: f32,
        y: f32,
        box_w: f32,
        char_h: f32,
        align: HudAlign,
        color: [f32; 4],
    ) {
        let len = value.to_string().chars().count() as f32;
        let char_w = if len * char_h <= box_w {
            char_h
        } else {
            box_w / len.max(1.0)
        };
        self.draw_sbnums(value, x, y, char_w, char_h, align, color);
    }

    pub fn draw_styled_text(
        &mut self,
        font: FontSpec,
        align: HudAlign,
        pos: [f32; 2],
        color: [f32; 4],
        parse_color_tokens: bool,
        max_width: Option<f32>,
        text: impl Into<String>,
    ) {
        self.commands.push(HudDrawCmd::Text(StyledText {
            font,
            align,
            pos,
            color,
            parse_color_tokens,
            max_width,
            text: text.into(),
        }));
    }

    pub fn text(&mut self, text: &str, origin: [f32; 2], pixel: f32, color: [f32; 4]) {
        let mut x = origin[0];
        for ch in text.chars() {
            if let Some(rows) = glyph(ch.to_ascii_uppercase()) {
                for (row, bits) in rows.iter().enumerate() {
                    for col in 0..GLYPH_WIDTH {
                        if bits & (1 << (GLYPH_WIDTH - 1 - col)) != 0 {
                            self.rects.push(Rect {
                                x: x + col as f32 * pixel,
                                y: origin[1] + row as f32 * pixel,
                                w: pixel,
                                h: pixel,
                                color,
                            });
                        }
                    }
                }
            }
            x += (GLYPH_WIDTH + 1) as f32 * pixel;
        }
    }

    pub fn shadowed_text(&mut self, text: &str, origin: [f32; 2], pixel: f32, color: [f32; 4]) {
        let offset = (pixel * 0.5).max(1.0);
        self.text(
            text,
            [origin[0] + offset, origin[1] + offset],
            pixel,
            [0.0, 0.0, 0.0, 0.75],
        );
        self.text(text, origin, pixel, color);
    }
}

pub fn rotated_quad_corners(pos: [f32; 2], size: [f32; 2], angle_degrees: f32) -> [[f32; 2]; 4] {
    let [cx, cy] = [pos[0] + size[0] * 0.5, pos[1] + size[1] * 0.5];
    let (sin, cos) = angle_degrees.to_radians().sin_cos();
    [
        [-size[0] * 0.5, -size[1] * 0.5],
        [size[0] * 0.5, -size[1] * 0.5],
        [size[0] * 0.5, size[1] * 0.5],
        [-size[0] * 0.5, size[1] * 0.5],
    ]
    .map(|[x, y]| [cx + x * cos - y * sin, cy + x * sin + y * cos])
}

pub fn sbnums_frame(ch: char) -> Option<usize> {
    match ch {
        '0'..='9' => Some((ch as u8 - b'0') as usize),
        '-' => Some(10),
        _ => None,
    }
}

pub fn sbnums_uv(frame: usize) -> [f32; 4] {
    let u = (frame & 3) as f32 * 0.25;
    let v = (frame >> 2) as f32 * 0.25;
    [u, v, u + 0.25, v + 0.25]
}

pub fn proportional_bar_slice(bar: &ProportionalBar) -> Option<(f32, f32, [f32; 4])> {
    if bar.value < 1 || bar.max_value < 1 || bar.w < 1.0 || bar.h < 1.0 {
        return None;
    }
    let frac = (bar.value as f32 / bar.max_value as f32).min(1.0);
    let mut w = bar.w;
    let mut h = bar.h;
    let mut uv = [0.0, 0.0, 1.0, 1.0];
    if h > w {
        h *= frac;
        match bar.align.vertical {
            VAnchor::Top => uv[3] = frac,
            VAnchor::Middle => {
                uv[1] = (1.0 - frac) * 0.5;
                uv[3] = 1.0 - uv[1];
            }
            VAnchor::Bottom => uv[1] = 1.0 - frac,
        }
    } else {
        w *= frac;
        match bar.align.horizontal {
            HAnchor::Left => uv[2] = frac,
            HAnchor::Center => {
                uv[0] = (1.0 - frac) * 0.5;
                uv[2] = 1.0 - uv[0];
            }
            HAnchor::Right => uv[0] = 1.0 - frac,
        }
    }
    let [x, y] = bar.align.place(bar.x, bar.y, w, h);
    Some((x, y, uv))
}
const GLYPH_WIDTH: usize = 5;
const GLYPH_HEIGHT: usize = 7;

pub fn text_size(chars: usize, pixel: f32) -> [f32; 2] {
    let width = if chars == 0 {
        0
    } else {
        chars * (GLYPH_WIDTH + 1) - 1
    };
    [width as f32 * pixel, GLYPH_HEIGHT as f32 * pixel]
}

fn glyph(ch: char) -> Option<[u8; GLYPH_HEIGHT]> {
    Some(match ch {
        '0' => [14, 17, 19, 21, 25, 17, 14],
        '1' => [4, 12, 4, 4, 4, 4, 14],
        '2' => [14, 17, 1, 2, 4, 8, 31],
        '3' => [31, 2, 4, 2, 1, 17, 14],
        '4' => [2, 6, 10, 18, 31, 2, 2],
        '5' => [31, 16, 30, 1, 1, 17, 14],
        '6' => [6, 8, 16, 30, 17, 17, 14],
        '7' => [31, 1, 2, 4, 8, 8, 8],
        '8' => [14, 17, 17, 14, 17, 17, 14],
        '9' => [14, 17, 17, 15, 1, 2, 12],
        'U' => [17, 17, 17, 17, 17, 17, 14],
        'P' => [30, 17, 17, 30, 16, 16, 16],
        'S' => [15, 16, 16, 14, 1, 1, 30],
        'A' => [14, 17, 17, 31, 17, 17, 17],
        'B' => [30, 17, 17, 30, 17, 17, 30],
        'C' => [14, 17, 16, 16, 16, 17, 14],
        'D' => [30, 17, 17, 17, 17, 17, 30],
        'E' => [31, 16, 16, 30, 16, 16, 31],
        'F' => [31, 16, 16, 30, 16, 16, 16],
        'G' => [14, 17, 16, 23, 17, 17, 15],
        'H' => [17, 17, 17, 31, 17, 17, 17],
        'I' => [14, 4, 4, 4, 4, 4, 14],
        'J' => [7, 2, 2, 2, 2, 18, 12],
        'K' => [17, 18, 20, 24, 20, 18, 17],
        'L' => [16, 16, 16, 16, 16, 16, 31],
        'M' => [17, 27, 21, 21, 17, 17, 17],
        'N' => [17, 17, 25, 21, 19, 17, 17],
        'O' => [14, 17, 17, 17, 17, 17, 14],
        'Q' => [14, 17, 17, 17, 21, 18, 13],
        'R' => [30, 17, 17, 30, 20, 18, 17],
        'T' => [31, 4, 4, 4, 4, 4, 4],
        'V' => [17, 17, 17, 17, 17, 10, 4],
        'W' => [17, 17, 17, 21, 21, 21, 10],
        'X' => [17, 17, 10, 4, 10, 17, 17],
        'Y' => [17, 17, 10, 4, 4, 4, 4],
        'Z' => [31, 1, 2, 4, 8, 16, 31],
        ':' => [0, 4, 0, 0, 0, 4, 0],
        '/' => [1, 1, 2, 4, 8, 16, 16],
        '-' => [0, 0, 0, 31, 0, 0, 0],
        '!' => [4, 4, 4, 4, 4, 0, 4],
        '%' => [24, 25, 2, 4, 8, 19, 3],
        '.' => [0, 0, 0, 0, 0, 12, 12],
        _ => return None,
    })
}
/// Snapshot of render-side state for HUD elements.
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct HudState {
    pub velocity: Vec3,
    pub frame_seconds: f32,
}

/// Horizontal speed in units per second, as the legacy `viewState->xyspeed`
/// (`source/client/cgame/cg_view.cpp`) used by `cg_showSpeed`.
pub fn horizontal_speed(velocity: Vec3) -> f32 {
    velocity.length_xy()
}

pub trait HudElement {
    fn update(&mut self, state: &HudState);
    fn draw(&self, screen: &Screen, canvas: &mut Canvas);
}

/// Units-per-second counter. The shown number refreshes at a fixed rate so it is
/// readable, and its text buffer is reused.
pub struct UpsCounter {
    layout: ElementLayout,
    shown: u32,
    since_refresh: f32,
    text: String,
}

impl UpsCounter {
    pub fn set_layout(&mut self, layout: ElementLayout) {
        self.layout = layout;
    }

    pub const REFRESH_SECONDS: f32 = 0.1;
    const PIXEL: f32 = 3.0;

    pub fn new() -> Self {
        Self {
            layout: HudLayout::default_for(hud_layout::UPS),
            shown: 0,
            since_refresh: Self::REFRESH_SECONDS,
            text: String::with_capacity(8),
        }
    }

    pub fn shown(&self) -> u32 {
        self.shown
    }
}

impl Default for UpsCounter {
    fn default() -> Self {
        Self::new()
    }
}

impl HudElement for UpsCounter {
    fn update(&mut self, state: &HudState) {
        self.since_refresh += state.frame_seconds;
        if self.since_refresh < Self::REFRESH_SECONDS {
            return;
        }
        self.since_refresh = 0.0;
        self.shown = horizontal_speed(state.velocity).round() as u32;
        self.text.clear();
        let _ = write!(self.text, "{}", self.shown);
    }

    fn draw(&self, screen: &Screen, canvas: &mut Canvas) {
        if !self.layout.enabled {
            return;
        }
        let pixel = Self::PIXEL * self.layout.scale * screen.scale;
        let number = text_size(self.text.chars().count(), pixel);
        let label = text_size(3, pixel * 0.5);
        let gap = pixel;
        let size = [number[0].max(label[0]), number[1] + gap + label[1]];
        let [x, y] = self.layout.anchor.place(screen, size);
        let white = [1.0, 1.0, 1.0, 1.0];
        canvas.shadowed_text(
            &self.text,
            [x + (size[0] - number[0]) * 0.5, y],
            pixel,
            white,
        );
        canvas.shadowed_text(
            "UPS",
            [x + (size[0] - label[0]) * 0.5, y + number[1] + gap],
            pixel * 0.5,
            [0.8, 0.8, 0.8, 1.0],
        );
    }
}

/// Frames-per-second counter in the top-right corner. The shown value is the average over
/// [`FpsCounter::WINDOW_SECONDS`] so it stays readable, drawn like [`UpsCounter`].
pub struct FpsCounter {
    layout: ElementLayout,
    shown: u32,
    frames: u32,
    elapsed: f32,
    text: String,
}

impl FpsCounter {
    pub fn set_layout(&mut self, layout: ElementLayout) {
        self.layout = layout;
    }

    pub const WINDOW_SECONDS: f32 = 0.5;
    const PIXEL: f32 = 3.0;

    pub fn new() -> Self {
        Self {
            layout: HudLayout::default_for(hud_layout::FPS),
            shown: 0,
            frames: 0,
            elapsed: 0.0,
            text: String::from("0"),
        }
    }

    pub fn shown(&self) -> u32 {
        self.shown
    }
}

impl Default for FpsCounter {
    fn default() -> Self {
        Self::new()
    }
}

impl HudElement for FpsCounter {
    fn update(&mut self, state: &HudState) {
        if state.frame_seconds <= 0.0 || state.frame_seconds.is_nan() {
            return;
        }
        self.frames += 1;
        self.elapsed += state.frame_seconds;
        if self.elapsed < Self::WINDOW_SECONDS {
            return;
        }
        self.shown = (self.frames as f32 / self.elapsed).round() as u32;
        self.frames = 0;
        self.elapsed = 0.0;
        self.text.clear();
        let _ = write!(self.text, "{}", self.shown);
    }

    fn draw(&self, screen: &Screen, canvas: &mut Canvas) {
        if !self.layout.enabled {
            return;
        }
        let pixel = Self::PIXEL * self.layout.scale * screen.scale;
        let number = text_size(self.text.chars().count(), pixel);
        let label = text_size(3, pixel * 0.5);
        let gap = pixel;
        let size = [number[0].max(label[0]), number[1] + gap + label[1]];
        let [x, y] = self.layout.anchor.place(screen, size);
        canvas.shadowed_text(
            &self.text,
            [x + (size[0] - number[0]) * 0.5, y],
            pixel,
            [1.0, 1.0, 1.0, 1.0],
        );
        canvas.shadowed_text(
            "FPS",
            [x + (size[0] - label[0]) * 0.5, y + number[1] + gap],
            pixel * 0.5,
            [0.8, 0.8, 0.8, 1.0],
        );
    }
}

/// What the recording indicator currently shows.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum RecordStatus {
    Idle,
    Recording {
        ticks: usize,
    },
    /// A status message (for example "REC SAVED") shown for a few seconds.
    Message(&'static str),
}

/// Movement-recording indicator in the top-left corner: a red dot with the tick count while
/// recording, then a short status message when a recording is saved or refused.
pub struct RecordIndicator {
    layout: ElementLayout,
    status: RecordStatus,
    message_left: f32,
    text: String,
}

impl RecordIndicator {
    pub fn set_layout(&mut self, layout: ElementLayout) {
        self.layout = layout;
    }

    pub const MESSAGE_SECONDS: f32 = 4.0;
    const PIXEL: f32 = 3.0;

    pub fn new() -> Self {
        Self {
            layout: HudLayout::default_for(hud_layout::RECORD),
            status: RecordStatus::Idle,
            message_left: 0.0,
            text: String::with_capacity(16),
        }
    }

    pub fn status(&self) -> RecordStatus {
        self.status
    }

    pub fn set_recording(&mut self, ticks: usize) {
        self.status = RecordStatus::Recording { ticks };
        self.text.clear();
        let _ = write!(self.text, "REC {ticks}");
    }

    pub fn show_message(&mut self, message: &'static str) {
        self.status = RecordStatus::Message(message);
        self.message_left = Self::MESSAGE_SECONDS;
        self.text.clear();
        self.text.push_str(message);
    }
}

impl Default for RecordIndicator {
    fn default() -> Self {
        Self::new()
    }
}

impl HudElement for RecordIndicator {
    fn update(&mut self, state: &HudState) {
        if let RecordStatus::Message(_) = self.status {
            self.message_left -= state.frame_seconds;
            if self.message_left <= 0.0 {
                self.status = RecordStatus::Idle;
                self.text.clear();
            }
        }
    }

    fn draw(&self, screen: &Screen, canvas: &mut Canvas) {
        if !self.layout.enabled {
            return;
        }
        let pixel = Self::PIXEL * self.layout.scale * screen.scale;
        let (dot, color) = match self.status {
            RecordStatus::Idle => return,
            RecordStatus::Recording { .. } => (true, [1.0, 0.2, 0.2, 1.0]),
            RecordStatus::Message(_) => (false, [1.0, 1.0, 1.0, 1.0]),
        };
        let text = text_size(self.text.chars().count(), pixel);
        let dot_size = if dot { text[1] + pixel * 2.0 } else { 0.0 };
        let [x, y] = self
            .layout
            .anchor
            .place(screen, [dot_size + text[0], text[1]]);
        if dot {
            canvas.rects.push(Rect {
                x,
                y,
                w: text[1],
                h: text[1],
                color,
            });
        }
        canvas.shadowed_text(&self.text, [x + dot_size, y], pixel, color);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const SCREEN: Screen = Screen {
        width: 1000.0,
        height: 600.0,
        scale: 1.0,
    };

    fn anchor(horizontal: HAnchor, vertical: VAnchor, margin: [f32; 2]) -> Anchor {
        Anchor {
            horizontal,
            vertical,
            margin,
        }
    }

    #[test]
    fn model_draws_are_retained_until_canvas_clear() {
        let draw = HudModelDraw {
            models: vec!["models/test/base.md3".into()],
            shader_override: None,
            x: 1.0,
            y: 2.0,
            w: 3.0,
            h: 4.0,
            yaw_degrees: 45.0,
        };
        let mut canvas = Canvas::default();
        canvas.draw_model(draw.clone());
        assert_eq!(canvas.models_3d, vec![draw]);
        canvas.clear();
        assert!(canvas.models_3d.is_empty());
    }
    #[test]
    fn proportional_bars_slice_size_and_uv_on_each_anchor() {
        let bar = |hanchor, vanchor, w, h| ProportionalBar {
            x: 100.0,
            y: 80.0,
            w,
            h,
            value: 1,
            max_value: 2,
            align: HudAlign::new(hanchor, vanchor),
            color: [1.0; 4],
            shader: None,
        };
        let horizontal = [
            (HAnchor::Left, 100.0, [0.0, 0.0, 0.5, 1.0]),
            (HAnchor::Center, 75.0, [0.25, 0.0, 0.75, 1.0]),
            (HAnchor::Right, 50.0, [0.5, 0.0, 1.0, 1.0]),
        ];
        for (anchor, x, uv) in horizontal {
            let (got_x, got_y, got_uv) =
                proportional_bar_slice(&bar(anchor, VAnchor::Top, 100.0, 20.0)).unwrap();
            assert_eq!([got_x, got_y], [x, 80.0]);
            assert_eq!(got_uv, uv);
        }
        let vertical = [
            (VAnchor::Top, 80.0, [0.0, 0.0, 1.0, 0.5]),
            (VAnchor::Middle, 55.0, [0.0, 0.25, 1.0, 0.75]),
            (VAnchor::Bottom, 30.0, [0.0, 0.5, 1.0, 1.0]),
        ];
        for (anchor, y, uv) in vertical {
            let (got_x, got_y, got_uv) =
                proportional_bar_slice(&bar(HAnchor::Left, anchor, 20.0, 100.0)).unwrap();
            assert_eq!([got_x, got_y], [100.0, y]);
            assert_eq!(got_uv, uv);
        }
    }

    #[test]
    fn sbnums_maps_digits_and_negative_sign() {
        for digit in 0..=9 {
            assert_eq!(
                sbnums_uv(digit),
                [
                    (digit & 3) as f32 / 4.0,
                    (digit / 4) as f32 / 4.0,
                    (digit & 3) as f32 / 4.0 + 0.25,
                    (digit / 4) as f32 / 4.0 + 0.25
                ]
            );
        }
        let frames: Vec<_> = "-42".chars().map(|c| sbnums_frame(c).unwrap()).collect();
        assert_eq!(frames, [10, 4, 2]);
        assert_eq!(sbnums_uv(frames[0]), [0.5, 0.5, 0.75, 0.75]);
    }

    #[test]
    fn rotated_quad_centers_and_cardinal_angles() {
        let check = |angle: f32, expected: [[f32; 2]; 4]| {
            let got = rotated_quad_corners([10.0, 20.0], [4.0, 2.0], angle);
            for (a, b) in got.iter().zip(expected) {
                assert!(
                    (a[0] - b[0]).abs() < 1e-4 && (a[1] - b[1]).abs() < 1e-4,
                    "{got:?}"
                );
            }
        };
        check(
            0.0,
            [[10.0, 20.0], [14.0, 20.0], [14.0, 22.0], [10.0, 22.0]],
        );
        check(
            90.0,
            [[13.0, 19.0], [13.0, 23.0], [11.0, 23.0], [11.0, 19.0]],
        );
        check(
            -90.0,
            [[11.0, 23.0], [11.0, 19.0], [13.0, 19.0], [13.0, 23.0]],
        );
        check(
            180.0,
            [[14.0, 22.0], [10.0, 22.0], [10.0, 20.0], [14.0, 20.0]],
        );
    }
    #[test]
    fn anchors_place_boxes_relative_to_screen() {
        let size = [100.0, 20.0];
        let p = |h, v| anchor(h, v, [10.0, 5.0]).place(&SCREEN, size);
        assert_eq!(p(HAnchor::Left, VAnchor::Top), [10.0, 5.0]);
        assert_eq!(p(HAnchor::Center, VAnchor::Bottom), [460.0, 575.0]);
        assert_eq!(p(HAnchor::Right, VAnchor::Middle), [890.0, 295.0]);
    }

    #[test]
    fn margins_scale_with_dpi() {
        let screen = Screen {
            scale: 2.0,
            ..SCREEN
        };
        let a = anchor(HAnchor::Left, VAnchor::Top, [10.0, 5.0]);
        assert_eq!(a.place(&screen, [1.0, 1.0]), [20.0, 10.0]);
    }

    fn frame(seconds: f32) -> HudState {
        HudState {
            frame_seconds: seconds,
            ..HudState::default()
        }
    }

    #[test]
    fn fps_averages_over_window_and_rounds() {
        let mut fps = FpsCounter::new();
        // 60 Hz frames: 0.5 s window is not complete until 30 frames have passed.
        for _ in 0..29 {
            fps.update(&frame(1.0 / 60.0));
        }
        assert_eq!(fps.shown(), 0, "not refreshed before the window ends");
        fps.update(&frame(1.0 / 60.0));
        assert_eq!(fps.shown(), 60);
        // Uneven frame times average to 4 frames in 0.5 s = 8 fps.
        for s in [0.1, 0.2, 0.1, 0.1] {
            fps.update(&frame(s));
        }
        assert_eq!(fps.shown(), 8);
        // Zero or negative frame times are ignored.
        fps.update(&frame(0.0));
        fps.update(&frame(-1.0));
        assert_eq!(fps.shown(), 8);
    }

    #[test]
    fn fps_draws_top_right_without_overlapping_record_indicator() {
        let mut fps = FpsCounter::new();
        fps.update(&frame(1.0));
        let mut rec = RecordIndicator::new();
        rec.set_recording(12345);
        for screen in [
            SCREEN,
            Screen {
                width: 1920.0,
                height: 1080.0,
                scale: 2.0,
            },
        ] {
            let (mut a, mut b) = (Canvas::default(), Canvas::default());
            fps.draw(&screen, &mut a);
            rec.draw(&screen, &mut b);
            let max_x = a.rects.iter().map(|r| r.x + r.w).fold(0.0, f32::max);
            let min_x = a.rects.iter().map(|r| r.x).fold(f32::MAX, f32::min);
            let min_y = a.rects.iter().map(|r| r.y).fold(f32::MAX, f32::min);
            assert!(max_x <= screen.width, "inside the screen");
            assert!(
                max_x > screen.width - 24.0 * screen.scale,
                "hugs the right edge"
            );
            assert!(min_y >= 0.0 && min_y < 24.0 * screen.scale, "at the top");
            let rec_max_x = b.rects.iter().map(|r| r.x + r.w).fold(0.0, f32::max);
            assert!(rec_max_x < min_x, "clear of the top-left indicator");
        }
    }

    #[test]
    fn speed_is_horizontal_only() {
        assert_eq!(horizontal_speed(Vec3::new(3.0, 4.0, 1000.0)), 5.0);
        assert_eq!(horizontal_speed(Vec3::new(0.0, 0.0, -500.0)), 0.0);
    }

    #[test]
    fn text_size_counts_spacing() {
        assert_eq!(text_size(0, 2.0), [0.0, 14.0]);
        assert_eq!(text_size(3, 2.0), [34.0, 14.0]);
    }

    #[test]
    fn counter_refreshes_at_fixed_rate_with_rounding() {
        let mut ups = UpsCounter::new();
        let state = |speed: f32, dt: f32| HudState {
            velocity: Vec3::new(speed, 0.0, 0.0),
            frame_seconds: dt,
        };
        ups.update(&state(320.4, 0.001));
        assert_eq!(ups.shown(), 320);
        ups.update(&state(500.0, 0.05));
        assert_eq!(ups.shown(), 320, "not refreshed before the interval");
        ups.update(&state(500.6, 0.06));
        assert_eq!(ups.shown(), 501);
    }

    #[test]
    fn counter_draws_centered_near_bottom() {
        let mut ups = UpsCounter::new();
        ups.update(&HudState {
            velocity: Vec3::new(320.0, 0.0, 0.0),
            frame_seconds: 1.0,
        });
        let mut canvas = Canvas::default();
        ups.draw(&SCREEN, &mut canvas);
        assert!(!canvas.rects.is_empty());
        let min_x = canvas.rects.iter().map(|r| r.x).fold(f32::MAX, f32::min);
        let max_x = canvas.rects.iter().map(|r| r.x + r.w).fold(0.0, f32::max);
        assert!(((min_x + max_x) * 0.5 - 500.0).abs() < 4.0, "centered");
        let max_y = canvas.rects.iter().map(|r| r.y + r.h).fold(0.0, f32::max);
        assert!(max_y < 600.0 && max_y > 500.0, "bottom area, got {max_y}");
    }

    #[test]
    fn indicator_is_hidden_until_recording() {
        let mut rec = RecordIndicator::new();
        let mut canvas = Canvas::default();
        rec.draw(&SCREEN, &mut canvas);
        assert!(canvas.rects.is_empty());
        rec.set_recording(42);
        assert_eq!(rec.status(), RecordStatus::Recording { ticks: 42 });
        rec.draw(&SCREEN, &mut canvas);
        assert!(!canvas.rects.is_empty());
        assert!(
            canvas.rects.iter().all(|r| r.x < 200.0 && r.y < 100.0),
            "top-left"
        );
    }

    #[test]
    fn status_message_expires() {
        let mut rec = RecordIndicator::new();
        rec.show_message("REC SAVED");
        let tick = |dt| HudState {
            velocity: Vec3::ZERO,
            frame_seconds: dt,
        };
        rec.update(&tick(1.0));
        assert_eq!(rec.status(), RecordStatus::Message("REC SAVED"));
        rec.update(&tick(RecordIndicator::MESSAGE_SECONDS));
        assert_eq!(rec.status(), RecordStatus::Idle);
    }

    #[test]
    fn status_message_letters_all_have_glyphs() {
        for word in ["REC SAVED", "REC FAILED", "REC NEED WALK", "REC STOPPED"] {
            for ch in word.chars().filter(|c| *c != ' ') {
                assert!(glyph(ch).is_some(), "missing glyph {ch}");
            }
        }
    }
}
