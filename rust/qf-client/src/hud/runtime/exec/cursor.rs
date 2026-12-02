//! Cursor, alignment, scaling, and custom weapon-icon state used while executing
//! one HUD program. Coordinates are in canvas pixels and remain independent from
//! the environment fields that produced the numerical expressions.
//!
//! A [`crate::hud::runtime::exec::CursorState`] starts at the default cursor and is reset by
//! [`HudExecutor::execute`](crate::hud::runtime::exec::HudExecutor::execute)
//! for each complete program execution. Its state changes between statements, so later statements
//! observe the cursor, size, alignment, color, font, and custom-icon choices
//! established by earlier statements.

use qf_content::hud::constants::{HEIGHT, WIDTH};
use qf_content::items;
use qf_render::canvas::{FontSpec, FontStyle, HAnchor, HudAlign, VAnchor};

use super::super::env::HudEnv;
use super::super::widgets::WeaponSlot;
/// Scaling rule selected by `setScale` while evaluating cursor and size values.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ScaleMode {
    /// Scale x coordinates and widths by the 800-pixel reference width and y
    /// coordinates and heights by the 600-pixel reference height.
    Default,
    /// Leave every value unchanged.
    NoScale,
    /// Scale every value by `vid_width / 800`.
    Width,
    /// Scale every value by `vid_height / 600`.
    Height,
}

impl ScaleMode {
    /// Converts an integer script scale constant to a `ScaleMode`.
    ///
    /// `1` is no scaling, `2` scales by width, `3` scales by height, and every
    /// other value uses [`crate::hud::runtime::exec::ScaleMode::Default`].
    pub(super) fn from_value(value: i32) -> Self {
        match value {
            1 => Self::NoScale,
            2 => Self::Width,
            3 => Self::Height,
            _ => Self::Default,
        }
    }
}
/// Current script-controlled cursor, layout, and rendering state.
///
/// A fresh executor starts with zero cursor and size, default alignment, white
/// RGBA, the `"Droid Sans"` normal 14-pixel font, no custom weapon icons, and
/// no model rotation. Statements mutate this value in place; each
/// [`crate::hud::runtime::exec::HudExecutor::execute`]
/// call replaces it with defaults before evaluating the program.
#[derive(Clone, Debug, PartialEq)]
pub struct CursorState {
    /// Current cursor x coordinate in canvas pixels.
    pub cursor_x: f32,
    /// Current cursor y coordinate in canvas pixels.
    pub cursor_y: f32,
    /// Current box width in canvas pixels.
    pub width: f32,
    /// Current box height in canvas pixels.
    pub height: f32,
    /// Scaling rule used when script expressions set or move cursor and size values.
    pub scale_mode: ScaleMode,
    /// Horizontal and vertical alignment used to place boxes and text.
    pub align: HudAlign,
    /// RGBA drawing color. Every channel is normally in the range `0.0..=1.0`.
    pub color: [f32; 4],
    /// Font family, style, and pixel size used by text drawing statements.
    pub font: FontSpec,
    /// Per-axis model rotation rates used by model-drawing statements.
    ///
    /// The second component is yaw degrees per second; it is multiplied by
    /// `HudEnv::time_secs` to produce a model yaw in degrees.
    pub rotation_speed: [f32; 3],
    /// Optional shader used for the selection highlight around weapon icons.
    pub custom_weapon_select: Option<String>,
    /// Custom owned-weapon shaders, indexed from gunblade through the ten
    /// supported weapon positions.
    pub custom_weapon_pics: [Option<String>; 10],
    /// Custom no-gun weapon shaders, indexed in the same order as
    /// [`crate::hud::runtime::exec::CursorState::custom_weapon_pics`].
    pub custom_nogun_pics: [Option<String>; 10],
    /// X/Y offset stored by touch weapon-drop commands.
    ///
    /// The executor stores the evaluated values without applying cursor scaling.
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
    /// Applies this state's x-axis scaling rule to a value.
    ///
    /// [`crate::hud::runtime::exec::ScaleMode::NoScale`] returns `value` unchanged.
    /// [`crate::hud::runtime::exec::ScaleMode::Height`]
    /// uses the 600-pixel height factor, while
    /// [`crate::hud::runtime::exec::ScaleMode::Default`] and
    /// [`crate::hud::runtime::exec::ScaleMode::Width`] use the 800-pixel width factor.
    ///
    /// The result is a canvas-pixel value. It is not rounded here.
    pub fn scale_x(&self, value: f32, env: &HudEnv) -> f32 {
        match self.scale_mode {
            ScaleMode::NoScale | ScaleMode::Height => match self.scale_mode {
                ScaleMode::NoScale => value,
                _ => value * env.vid_h_factor(),
            },
            ScaleMode::Width | ScaleMode::Default => value * env.vid_w_factor(),
        }
    }

    /// Applies this state's y-axis scaling rule to a value.
    ///
    /// [`crate::hud::runtime::exec::ScaleMode::NoScale`] returns `value` unchanged.
    /// [`crate::hud::runtime::exec::ScaleMode::Width`] uses the 800-pixel width factor, while
    /// [`crate::hud::runtime::exec::ScaleMode::Height`] and
    /// [`crate::hud::runtime::exec::ScaleMode::Default`] use the 600-pixel height
    /// factor.
    ///
    /// The result is a canvas-pixel value. It is not rounded here.
    pub fn scale_y(&self, value: f32, env: &HudEnv) -> f32 {
        match self.scale_mode {
            ScaleMode::NoScale => value,
            ScaleMode::Width => value * env.vid_w_factor(),
            ScaleMode::Height | ScaleMode::Default => value * env.vid_h_factor(),
        }
    }
}

impl HudEnv {
    /// Returns the viewport width divided by the 800-pixel reference width.
    pub(crate) fn vid_w_factor(&self) -> f32 {
        self.vid_width / WIDTH as f32
    }

    /// Returns the viewport height divided by the 600-pixel reference height.
    pub(crate) fn vid_h_factor(&self) -> f32 {
        self.vid_height / HEIGHT as f32
    }
}

/// Converts a script horizontal anchor value to a canvas horizontal anchor.
///
/// Values clamp to `1..=3`; `1` is left, `2` is center, and `3` is right.
pub(super) fn anchor_h(value: i32) -> HAnchor {
    match value.clamp(1, 3) {
        1 => HAnchor::Left,
        3 => HAnchor::Right,
        _ => HAnchor::Center,
    }
}

/// Converts a script vertical anchor value to a canvas vertical anchor.
///
/// Values clamp to `1..=3`; `1` is top, `2` is middle, and `3` is bottom.
pub(super) fn anchor_v(value: i32) -> VAnchor {
    match value.clamp(1, 3) {
        1 => VAnchor::Top,
        3 => VAnchor::Bottom,
        _ => VAnchor::Middle,
    }
}

/// Formats an evaluated number for string drawing.
///
/// Integral values are converted to an `i32` and emitted without a decimal
/// point. Non-integral values use Rust's `f32` display representation.
pub(super) fn format_number(value: f32) -> String {
    if value.fract() == 0.0 {
        (value as i32).to_string()
    } else {
        value.to_string()
    }
}

/// Resolves a custom owned or no-gun shader for `slot`.
///
/// The weapon tag is offset by `WEAP_GUNBLADE` and used as an index into the
/// ten-entry custom-icon arrays. Tags outside that index range and arrays
/// without an entry return `None`.
pub(super) fn custom_weapon_icon<'a>(state: &'a CursorState, slot: &WeaponSlot) -> Option<&'a str> {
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
