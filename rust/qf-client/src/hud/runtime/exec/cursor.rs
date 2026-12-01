use qf_content::hud::constants::{HEIGHT, WIDTH};
use qf_content::items;
use qf_render::canvas::{FontSpec, FontStyle, HAnchor, HudAlign, VAnchor};

use super::super::env::HudEnv;
use super::super::widgets::WeaponSlot;
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ScaleMode {
    Default,
    NoScale,
    Width,
    Height,
}

impl ScaleMode {
    pub(super) fn from_value(value: i32) -> Self {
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

pub(super) fn anchor_h(value: i32) -> HAnchor {
    match value.clamp(1, 3) {
        1 => HAnchor::Left,
        3 => HAnchor::Right,
        _ => HAnchor::Center,
    }
}

pub(super) fn anchor_v(value: i32) -> VAnchor {
    match value.clamp(1, 3) {
        1 => VAnchor::Top,
        3 => VAnchor::Bottom,
        _ => VAnchor::Middle,
    }
}

pub(super) fn format_number(value: f32) -> String {
    if value.fract() == 0.0 {
        (value as i32).to_string()
    } else {
        value.to_string()
    }
}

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
