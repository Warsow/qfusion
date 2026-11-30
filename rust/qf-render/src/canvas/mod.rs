#![allow(dead_code, clippy::derivable_impls, clippy::too_many_arguments)]
pub mod font;

use serde::{Deserialize, Serialize};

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
pub const GLYPH_WIDTH: usize = 5;
pub const GLYPH_HEIGHT: usize = 7;

pub fn text_size(chars: usize, pixel: f32) -> [f32; 2] {
    let width = if chars == 0 {
        0
    } else {
        chars * (GLYPH_WIDTH + 1) - 1
    };
    [width as f32 * pixel, GLYPH_HEIGHT as f32 * pixel]
}

pub fn glyph(ch: char) -> Option<[u8; GLYPH_HEIGHT]> {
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
}
