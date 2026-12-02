//! Immediate-mode HUD commands, screen layout, and bitmap text helpers.
//!
//! [`Canvas`] is a GPU-neutral command buffer for HUD rectangles, images,
//! bars, counters, styled text, and 3-D model draws.  Callers populate it each
//! frame and a [`crate::overlay::OverlayRenderer`] consumes it.  The canvas
//! coordinate system is top-left: `+X` is right and `+Y` is down.  Quad UV
//! coordinates use normalized `[u0, v0, u1, v1]` ranges.
//!
//! Alignment and primitive layout functions are runnable without a GPU:
//!
//! ```
//! use qf_render::canvas::{Canvas, HAnchor, HudAlign, VAnchor};
//! let align = HudAlign::new(HAnchor::Center, VAnchor::Middle);
//! assert_eq!(align.place(100.0, 50.0, 20.0, 10.0), [90.0, 45.0]);
//! let mut canvas = Canvas::default();
//! canvas.text("A", [10.0, 20.0], 1.0, [1.0; 4]);
//! assert!(!canvas.rects.is_empty());
//! ```

#![allow(dead_code, clippy::derivable_impls, clippy::too_many_arguments)]

/// TrueType/bitmap font atlas layout and Quake-style color parsing.
pub mod font;

use serde::{Deserialize, Serialize};

/// Logical target dimensions and display scale for canvas layout.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Screen {
    /// Target width in pixels, such as the physical surface width supplied by
    /// the client.
    pub width: f32,
    /// Target height in pixels, such as the physical surface height supplied by
    /// the client.
    pub height: f32,
    /// Window scale factor (DPI).  [`Anchor::place`] applies it to logical
    /// anchor margins.
    pub scale: f32,
}

/// Horizontal edge used by canvas anchors.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub enum HAnchor {
    /// Anchor to the left edge.
    Left,
    /// Anchor to the horizontal center.
    Center,
    /// Anchor to the right edge.
    Right,
}

/// Vertical edge used by canvas anchors.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub enum VAnchor {
    /// Anchor to the top edge.
    Top,
    /// Anchor to the vertical middle.
    Middle,
    /// Anchor to the bottom edge.
    Bottom,
}

/// A saved or runtime screen-space anchor.
///
/// Margins are layout offsets in logical pixels and are multiplied by
/// [`Screen::scale`] during placement.  For `Left`, `Top`, `Right`, and
/// `Bottom` edge anchors, a positive margin moves the box inward.  For
/// `Center` and `Middle`, a positive margin moves the box right or down,
/// respectively.  The final top-left position is clamped to the target
/// rectangle.
#[derive(Clone, Copy, Debug, PartialEq, Serialize, Deserialize)]
pub struct Anchor {
    /// Horizontal edge to anchor against.
    pub horizontal: HAnchor,
    /// Vertical edge to anchor against.
    pub vertical: VAnchor,
    /// Logical horizontal and vertical layout offsets.  Each component is
    /// multiplied by [`Screen::scale`].  Positive edge margins move inward;
    /// positive center or middle offsets move right or down.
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

/// Axis-aligned solid-color rectangle in top-left screen coordinates.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Rect {
    /// Left edge in screen pixels.
    pub x: f32,
    /// Top edge in screen pixels.
    pub y: f32,
    /// Width in screen pixels.
    pub w: f32,
    /// Height in screen pixels.
    pub h: f32,
    /// RGBA color array passed to the HUD renderer.
    pub color: [f32; 4],
}

/// Two-axis alignment point used for HUD primitives and proportional bars.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct HudAlign {
    /// Horizontal anchor applied to a width.
    pub horizontal: HAnchor,
    /// Vertical anchor applied to a height.
    pub vertical: VAnchor,
}

impl HudAlign {
    /// Creates an alignment from separate horizontal and vertical anchors.
    pub const fn new(horizontal: HAnchor, vertical: VAnchor) -> Self {
        Self {
            horizontal,
            vertical,
        }
    }

    /// Converts an anchor point `(x, y)` and box size to a top-left position.
    ///
    /// Left/top alignment preserves the supplied coordinate, center alignment
    /// subtracts half the size, and right/bottom alignment subtracts the full
    /// size.
    pub fn place(self, x: f32, y: f32, w: f32, h: f32) -> [f32; 2] {
        [self.horizontal_align(x, w), self.vertical_align(y, h)]
    }

    /// Computes the left edge for an anchor point `x` and box width `w`.
    pub fn horizontal_align(self, x: f32, w: f32) -> f32 {
        cg_horizontal_align_for_width(x, self.horizontal, w)
    }

    /// Computes the top edge for an anchor point `y` and box height `h`.
    pub fn vertical_align(self, y: f32, h: f32) -> f32 {
        cg_vertical_align_for_height(y, self.vertical, h)
    }
}

/// Computes a top-left horizontal position for an alignment point and width.
///
/// `Left` returns `x`, `Center` returns `x - width / 2`, and `Right` returns
/// `x - width`.  Negative or overflow widths are not normalized.
pub fn cg_horizontal_align_for_width(x: f32, align: HAnchor, width: f32) -> f32 {
    match align {
        HAnchor::Left => x,
        HAnchor::Center => x - width * 0.5,
        HAnchor::Right => x - width,
    }
}

/// Computes a top-left vertical position for an alignment point and height.
///
/// `Top` returns `y`, `Middle` returns `y - height / 2`, and `Bottom` returns
/// `y - height`.  Negative or overflow heights are not normalized.
pub fn cg_vertical_align_for_height(y: f32, align: VAnchor, height: f32) -> f32 {
    match align {
        VAnchor::Top => y,
        VAnchor::Middle => y - height * 0.5,
        VAnchor::Bottom => y - height,
    }
}

/// Default horizontal anchor is [`crate::canvas::HAnchor::Left`].
impl Default for HAnchor {
    fn default() -> Self {
        Self::Left
    }
}

/// Default vertical anchor is [`crate::canvas::VAnchor::Top`].
impl Default for VAnchor {
    fn default() -> Self {
        Self::Top
    }
}

/// Source/destination blend preset for a HUD picture.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum HudBlend {
    /// Standard source-alpha / inverse-source-alpha blending.
    Alpha,
    /// Additive blending: source `1`, destination `1`.
    Additive,
    /// Caller-supplied source/destination factors.
    Custom(qf_content::shader::Blend),
}

impl HudBlend {
    /// Converts this preset to the shader blend-factor pair used by the HUD pass.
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

/// Deferred picture draw in top-left screen coordinates.
#[derive(Clone, Debug, PartialEq)]
pub struct HudQuad {
    /// Shader/texture name resolved by the asset and shader systems.
    pub shader: String,
    /// Left edge of the unrotated quad in screen pixels.
    pub x: f32,
    /// Top edge of the unrotated quad in screen pixels.
    pub y: f32,
    /// Width in screen pixels.
    pub w: f32,
    /// Height in screen pixels.
    pub h: f32,
    /// Normalized source rectangle `[u0, v0, u1, v1]`.
    pub uv: [f32; 4],
    /// Clockwise rotation in degrees for screen-space coordinates.
    pub rotation: f32,
    /// RGBA multiply/tint color.
    pub color: [f32; 4],
    /// Optional pair of team RGBA colors consumed by team-aware shaders.
    pub team_colors: Option<[[f32; 4]; 2]>,
    /// Blend preset or custom factors.
    pub blend: HudBlend,
}

impl HudQuad {
    /// Returns top-left, top-right, bottom-right, and bottom-left corners.
    ///
    /// The center is `(x + w / 2, y + h / 2)` and positive angles use the
    /// top-left screen coordinate convention.
    pub fn corners(&self) -> [[f32; 2]; 4] {
        rotated_quad_corners([self.x, self.y], [self.w, self.h], self.rotation)
    }
}

/// Typeface style requested by styled HUD text.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FontStyle {
    /// Regular face.
    Normal,
    /// Bold face when the font family resolver provides one.
    Bold,
    /// Italic face when the font family resolver provides one.
    Italic,
    /// Bold-italic face when the font family resolver provides one.
    BoldItalic,
}

/// Font family, style, and logical pixel size for a styled text draw.
#[derive(Clone, Debug, PartialEq)]
pub struct FontSpec {
    /// Engine/font-family name used to choose an asset path.
    pub family: String,
    /// Requested face style.
    pub style: FontStyle,
    /// Glyph size in logical screen pixels.
    pub size_px: f32,
}

/// Deferred scoreboard-number draw using a 4 x 4 digit atlas.
#[derive(Clone, Debug, PartialEq)]
pub struct SbNums {
    /// Integer to render; digits and a minus sign are supported.
    pub value: i32,
    /// Horizontal and vertical anchor for the number as a whole.
    pub align: HudAlign,
    /// Anchor x in screen pixels.
    pub x: f32,
    /// Anchor y in screen pixels.
    pub y: f32,
    /// Width of one atlas character in screen pixels.
    pub char_w: f32,
    /// Height of one atlas character in screen pixels.
    pub char_h: f32,
    /// RGBA tint for the characters.
    pub color: [f32; 4],
}

/// Deferred proportional bar whose filled portion follows a value/max fraction.
#[derive(Clone, Debug, PartialEq)]
pub struct ProportionalBar {
    /// Anchor x in screen pixels.
    pub x: f32,
    /// Anchor y in screen pixels.
    pub y: f32,
    /// Full bar width in screen pixels.
    pub w: f32,
    /// Full bar height in screen pixels.
    pub h: f32,
    /// Current integer value.
    pub value: i32,
    /// Maximum integer value.  Values at or below zero make direct slicing invalid.
    pub max_value: i32,
    /// Anchor semantics for the filled portion.
    pub align: HudAlign,
    /// RGBA tint.
    pub color: [f32; 4],
    /// Optional picture shader for the bar instead of the default solid fill.
    pub shader: Option<String>,
}

/// Deferred styled text draw.
#[derive(Clone, Debug, PartialEq)]
pub struct StyledText {
    /// Font family, style, and size.
    pub font: FontSpec,
    /// Alignment point semantics for the text block.
    pub align: HudAlign,
    /// Anchor position `[x, y]` in screen pixels.
    pub pos: [f32; 2],
    /// Default RGBA text color.
    pub color: [f32; 4],
    /// Whether `^0` through `^9` and `^^` text tokens are interpreted.
    pub parse_color_tokens: bool,
    /// Optional maximum text width used for wrapping.
    pub max_width: Option<f32>,
    /// UTF-8 text or source string containing optional color tokens.
    pub text: String,
}

/// Deferred 3-D model draw in the HUD overlay.
#[derive(Clone, Debug, PartialEq)]
pub struct HudModelDraw {
    /// Ordered model asset names, resolved by the HUD model renderer.
    pub models: Vec<String>,
    /// Optional shader name replacing the models' normal shader.
    pub shader_override: Option<String>,
    /// X coordinate in screen pixels supplied to the HUD model renderer.
    pub x: f32,
    /// Y coordinate in screen pixels supplied to the HUD model renderer.
    pub y: f32,
    /// Layout-box width in screen pixels.
    pub w: f32,
    /// Layout-box height in screen pixels.
    pub h: f32,
    /// Model yaw in degrees.
    pub yaw_degrees: f32,
}

/// A CPU-side HUD draw command.
pub enum HudDrawCmd {
    /// A textured or solid picture quad.
    Pic(HudQuad),
    /// A scoreboard-number draw.
    SbNums(SbNums),
    /// A proportional bar.
    ProportionalBar(ProportionalBar),
    /// A laid-out styled-text draw.
    Text(StyledText),
}

/// Immediate-mode collection of HUD draw commands for one frame.
///
/// Retained lists are consumed by overlay code and should be cleared by the
/// caller between frame updates.  Directly constructed fields are public for
/// compatibility and can be modified before rendering, but normal code should
/// use the `draw_*` methods so command ordering and validation are preserved.
#[derive(Default)]
pub struct Canvas {
    /// Axis-aligned solid rectangles used by bitmap `text`.
    pub rects: Vec<Rect>,
    /// Ordered 2-D picture, number, bar, and styled-text commands.
    pub commands: Vec<HudDrawCmd>,
    /// Ordered 3-D HUD model draws.
    pub models_3d: Vec<HudModelDraw>,
}

impl Canvas {
    /// Removes every rectangle, 2-D command, and 3-D model from this canvas.
    ///
    /// Existing allocation capacity is retained by `Vec::clear`; no GPU resources
    /// are owned or released by this CPU-only collection.
    pub fn clear(&mut self) {
        self.rects.clear();
        self.commands.clear();
        self.models_3d.clear();
    }

    /// Appends a 3-D HUD model draw.
    pub fn draw_model(&mut self, draw: HudModelDraw) {
        self.models_3d.push(draw);
    }

    /// Appends a solid-color textured quad using `$whiteimage`.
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

    /// Appends an unrotated picture quad with full UVs and alpha blending.
    ///
    /// `shader` is converted into a string asset/shader name.  The quad uses
    /// `[0, 0, 1, 1]` UV coordinates and no team-color override.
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

    /// Appends a configurable picture quad command.
    ///
    /// `uv` is `[u0, v0, u1, v1]` in normalized texture coordinates and
    /// `rotation` is clockwise in degrees for top-left screen coordinates.
    /// `team_colors` supplies an optional two-team RGBA pair to shaders that
    /// recognize it.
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

    /// Appends an alpha-blended picture quad with a rotation in degrees.
    ///
    /// The quad has full UVs and no team-color override; positive angles follow
    /// the top-left screen coordinate convention.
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

    /// Appends a proportional fill bar if all required dimensions and values are valid.
    ///
    /// The command is omitted when `value < 1`, `max_value < 1`, `w < 1`, or
    /// `h < 1`.  Valid values are sliced between zero and `max_value` by the
    /// overlay implementation; `shader` optionally supplies a picture shader.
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

    /// Appends a proportional fill bar rendered with `shader`.
    ///
    /// This is equivalent to [`crate::canvas::Canvas::draw_bar`] with `Some(shader)`; invalid
    /// dimensions or values are handled by `draw_bar`.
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

    /// Appends integer score/number characters at an anchored screen position.
    ///
    /// Digits and a minus sign are looked up in the score-number atlas.  The
    /// character width and height are used independently, allowing stretched
    /// digits.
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

    /// Appends score-number characters fitted into a maximum box width.
    ///
    /// If `len * char_h` fits `box_w`, each character is `char_h` pixels wide;
    /// otherwise character width is `box_w / len`.  The result is passed to
    /// [`crate::canvas::Canvas::draw_sbnums`].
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

    /// Appends a font-laid-out text command.
    ///
    /// `text` is converted into a `String`.  With `parse_color_tokens`, Quake
    /// `^0` through `^9` and `^^` tokens are interpreted by the font layout
    /// stage.  `max_width` enables wrapping and `pos` is interpreted according
    /// to `align`.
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

    /// Adds solid rectangles for the crate's 5x7 uppercase bitmap glyph set.
    ///
    /// Characters are converted to ASCII uppercase.  Unsupported characters
    /// still advance by one glyph cell (6 * `pixel`).  Each set 5x7 pixel is
    /// emitted as a rectangle sized `pixel` by `pixel`.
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

    /// Adds a dark offset copy followed by the normal bitmap text.
    ///
    /// The shadow offset is `pixel * 0.5`, with a minimum of 1.0 screen pixel,
    /// and the shadow color is black at 75% alpha.  The original `origin`,
    /// `pixel`, and `color` are used for the foreground.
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

/// Rotates a top-left-positioned screen quad around its center.
///
/// `pos` is the unrotated top-left corner and `size` is `[width, height]`.
/// Positive angles rotate clockwise in screen coordinates (`+Y` down).  The
/// returned order is top-left, top-right, bottom-right, bottom-left.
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

/// Maps a digit or minus sign to its scoreboard atlas frame index.
///
/// Digits `0` through `9` map to frames `0` through `9`, `-` maps to frame
/// `10`, and unsupported characters return `None`.
pub fn sbnums_frame(ch: char) -> Option<usize> {
    match ch {
        '0'..='9' => Some((ch as u8 - b'0') as usize),
        '-' => Some(10),
        _ => None,
    }
}

/// Converts a 4x4 scoreboard atlas frame to normalized `[u0,v0,u1,v1]` UVs.
///
/// Frame `10` is the minus sign.  Frames are laid out row-major; callers should
/// pass indices `0` through `15`, while atlas variants normally use `0..=10`.
pub fn sbnums_uv(frame: usize) -> [f32; 4] {
    let u = (frame & 3) as f32 * 0.25;
    let v = (frame >> 2) as f32 * 0.25;
    [u, v, u + 0.25, v + 0.25]
}

/// Computes a proportional bar's filled top-left position and source UVs.
///
/// Returns `None` when value, maximum, width, or height fails the bar drawer's
/// positive checks.  The fill fraction is `value / max_value`, capped at `1.0`
/// in the implementation.  Bars that are taller than wide fill vertically;
/// all other bars fill horizontally.  Horizontal/vertical alignment determines
/// which edge or center remains fixed.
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
/// Width of every 5x7 bitmap glyph cell, in pixels before `pixel` scaling.
pub const GLYPH_WIDTH: usize = 5;
/// Height of every 5x7 bitmap glyph, in pixels before `pixel` scaling.
pub const GLYPH_HEIGHT: usize = 7;

/// Computes the scaled 5x7 bitmap text size for a character count.
///
/// Empty text has width zero.  Non-empty text uses
/// `chars * (GLYPH_WIDTH + 1) - 1` bitmap columns; height is
/// `GLYPH_HEIGHT * pixel`.
pub fn text_size(chars: usize, pixel: f32) -> [f32; 2] {
    let width = if chars == 0 {
        0
    } else {
        chars * (GLYPH_WIDTH + 1) - 1
    };
    [width as f32 * pixel, GLYPH_HEIGHT as f32 * pixel]
}

/// Returns a supported character's 5x7 bitmap row data.
///
/// Each row stores five pixels in bits 4 through 0: column 0 uses bit 4 and
/// column 4 uses bit 0 (the renderer scans from left to right).  Digits, a subset of uppercase
/// letters, and common punctuation are supported; unsupported characters
/// return `None`.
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
