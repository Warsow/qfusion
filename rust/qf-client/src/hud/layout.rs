//! Per-element HUD layout (enabled, anchor, scale, colour) persisted as TOML.
//!
//! Client-only presentation data: it never enters the sim or demo state.
// Consumed incrementally by the menu and customization screens.
#![allow(dead_code)]

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use serde::{Deserialize, Serialize};

use crate::hud::crosshair::CrosshairShape;
use qf_render::canvas::{Anchor, HAnchor, VAnchor};

pub const UPS: &str = "ups";
pub const FPS: &str = "fps";
pub const RECORD: &str = "record";
pub const WEAPONS: &str = "weapons";
pub const AMMO: &str = "ammo";
pub const CROSSHAIR: &str = "crosshair";

#[derive(Clone, Copy, Debug, PartialEq, Serialize, Deserialize)]
#[serde(default)]
pub struct ElementLayout {
    pub enabled: bool,
    pub anchor: Anchor,
    /// Multiplies the element's font pixel size.
    pub scale: f32,
    /// Overrides the element's main colour (RGBA, 0..1) when set.
    pub color: Option<[f32; 4]>,
}

impl ElementLayout {
    pub const MIN_SCALE: f32 = 0.5;
    pub const MAX_SCALE: f32 = 4.0;

    pub const fn new(horizontal: HAnchor, vertical: VAnchor, margin: [f32; 2]) -> Self {
        Self {
            enabled: true,
            anchor: Anchor {
                horizontal,
                vertical,
                margin,
            },
            scale: 1.0,
            color: None,
        }
    }

    /// Replaces out-of-range or non-finite values from a hand-edited file.
    fn sanitized(mut self, default: &ElementLayout) -> Self {
        if !self.scale.is_finite() {
            self.scale = default.scale;
        }
        self.scale = self.scale.clamp(Self::MIN_SCALE, Self::MAX_SCALE);
        if self.anchor.margin.iter().any(|m| !m.is_finite()) {
            self.anchor.margin = default.anchor.margin;
        }
        if let Some(c) = self.color
            && c.iter().any(|v| !v.is_finite())
        {
            self.color = None;
        }
        self.color = self.color.map(|c| c.map(|v| v.clamp(0.0, 1.0)));
        self
    }
}

impl Default for ElementLayout {
    fn default() -> Self {
        Self::new(HAnchor::Left, VAnchor::Top, [16.0, 16.0])
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(default)]
pub struct HudLayout {
    pub elements: BTreeMap<String, ElementLayout>,
    /// Shape of the crosshair element.
    pub crosshair: CrosshairShape,
    pub hud: String,
    pub spec_hud: String,
    pub show_fps: bool,
    pub show_speed: i32,
    pub show_pickup: bool,
    pub show_item_timers: bool,
    pub show_strafe: bool,
    pub show_pressed_keys: bool,
    pub show_minimap: i32,
    pub show_teammates: i32,
}

impl HudLayout {
    pub fn default_for(name: &str) -> ElementLayout {
        match name {
            UPS => ElementLayout::new(HAnchor::Center, VAnchor::Bottom, [0.0, 48.0]),
            FPS => ElementLayout::new(HAnchor::Right, VAnchor::Top, [16.0, 16.0]),
            RECORD => ElementLayout::new(HAnchor::Left, VAnchor::Top, [16.0, 16.0]),
            WEAPONS => ElementLayout::new(HAnchor::Right, VAnchor::Bottom, [16.0, 16.0]),
            AMMO => ElementLayout::new(HAnchor::Right, VAnchor::Bottom, [16.0, 88.0]),
            CROSSHAIR => ElementLayout::new(HAnchor::Center, VAnchor::Middle, [0.0, 0.0]),
            _ => ElementLayout::default(),
        }
    }

    /// Layout of `name`, falling back to its built-in default. The crosshair is always centred.
    pub fn get(&self, name: &str) -> ElementLayout {
        let layout = self
            .elements
            .get(name)
            .copied()
            .unwrap_or_else(|| Self::default_for(name));
        Self::pinned(name, layout)
    }

    pub fn set(&mut self, name: &str, layout: ElementLayout) {
        self.elements
            .insert(name.to_owned(), Self::pinned(name, layout));
    }

    /// Whether the user can move `name`; the crosshair stays at the screen centre.
    pub fn movable(name: &str) -> bool {
        name != CROSSHAIR
    }

    fn pinned(name: &str, mut layout: ElementLayout) -> ElementLayout {
        if !Self::movable(name) {
            layout.anchor = Self::default_for(name).anchor;
        }
        layout
    }

    pub fn reset(&mut self) {
        *self = Self::default();
    }

    pub fn parse(text: &str) -> Result<Self, toml::de::Error> {
        let mut layout: Self = toml::from_str(text)?;
        for (name, element) in &mut layout.elements {
            *element = Self::pinned(name, element.sanitized(&Self::default_for(name)));
        }
        layout.crosshair = layout.crosshair.sanitized();
        layout.hud = layout.hud.trim().to_owned();
        if layout.hud.is_empty() {
            layout.hud = "adem".to_owned();
        }
        layout.spec_hud = layout.spec_hud.trim().to_owned();
        if layout.spec_hud.is_empty() {
            layout.spec_hud = "spec".to_owned();
        }
        layout.show_speed = layout.show_speed.clamp(0, 3);
        layout.show_minimap = layout.show_minimap.clamp(0, 2);
        layout.show_teammates = layout.show_teammates.clamp(0, 2);
        Ok(layout)
    }

    pub fn to_hud_toggles(&self) -> crate::hud::runtime::HudToggles {
        crate::hud::runtime::HudToggles {
            show_fps: self.show_fps,
            show_speed: self.show_speed,
            show_pickup: self.show_pickup,
            show_item_timers: self.show_item_timers,
            show_strafe: self.show_strafe,
            show_pressed_keys: self.show_pressed_keys,
            show_minimap: self.show_minimap,
            show_teammates: self.show_teammates,
            ..crate::hud::runtime::HudToggles::default()
        }
    }

    pub fn to_toml(&self) -> String {
        toml::to_string_pretty(self).expect("layout serializes")
    }

    /// Loads `path`; a missing or invalid file yields defaults (the error is returned for logging).
    pub fn load(path: &Path) -> (Self, Option<String>) {
        match std::fs::read_to_string(path) {
            Ok(text) => match Self::parse(&text) {
                Ok(layout) => (layout, None),
                Err(e) => (Self::default(), Some(format!("{}: {e}", path.display()))),
            },
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => (Self::default(), None),
            Err(e) => (Self::default(), Some(format!("{}: {e}", path.display()))),
        }
    }

    pub fn save(&self, path: &Path) -> std::io::Result<()> {
        if let Some(dir) = path.parent() {
            std::fs::create_dir_all(dir)?;
        }
        std::fs::write(path, self.to_toml())
    }
}

impl Default for HudLayout {
    fn default() -> Self {
        Self {
            elements: [UPS, FPS, RECORD, WEAPONS, AMMO, CROSSHAIR]
                .into_iter()
                .map(|name| (name.to_owned(), Self::default_for(name)))
                .collect(),
            crosshair: CrosshairShape::default(),
            hud: "adem".to_owned(),
            spec_hud: "spec".to_owned(),
            show_fps: false,
            show_speed: 1,
            show_pickup: true,
            show_item_timers: true,
            show_strafe: false,
            show_pressed_keys: false,
            show_minimap: 1,
            show_teammates: 2,
        }
    }
}

/// User config directory for qfusion (`%APPDATA%\qfusion`, `$XDG_CONFIG_HOME/qfusion`
/// or `~/.config/qfusion`).
pub fn config_dir() -> Option<PathBuf> {
    let base = if cfg!(windows) {
        std::env::var_os("APPDATA").map(PathBuf::from)
    } else {
        std::env::var_os("XDG_CONFIG_HOME")
            .map(PathBuf::from)
            .or_else(|| std::env::var_os("HOME").map(|h| PathBuf::from(h).join(".config")))
    };
    base.map(|b| b.join("qfusion"))
}

pub fn layout_path() -> Option<PathBuf> {
    config_dir().map(|d| d.join("hud.toml"))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn defaults_match_original_placement() {
        let layout = HudLayout::default();
        let ups = layout.get(UPS);
        assert_eq!(ups.anchor.horizontal, HAnchor::Center);
        assert_eq!(ups.anchor.vertical, VAnchor::Bottom);
        assert_eq!(ups.anchor.margin, [0.0, 48.0]);
        assert!(ups.enabled);
        assert_eq!(layout.get("unknown"), ElementLayout::default());
    }

    #[test]
    fn round_trips_through_toml() {
        let mut layout = HudLayout::default();
        let mut fps = layout.get(FPS);
        fps.enabled = false;
        fps.scale = 2.0;
        fps.color = Some([1.0, 0.5, 0.0, 1.0]);
        fps.anchor = Anchor {
            horizontal: HAnchor::Left,
            vertical: VAnchor::Middle,
            margin: [4.0, 8.0],
        };
        layout.set(FPS, fps);
        assert_eq!(HudLayout::parse(&layout.to_toml()).unwrap(), layout);
    }

    #[test]
    fn partial_file_falls_back_per_field() {
        let layout = HudLayout::parse("[elements.fps]\nenabled = false\n").unwrap();
        let fps = layout.get(FPS);
        assert!(!fps.enabled);
        assert_eq!(fps.scale, 1.0);
        assert_eq!(layout.get(UPS), HudLayout::default_for(UPS));
    }

    #[test]
    fn out_of_range_values_are_clamped() {
        let layout =
            HudLayout::parse("[elements.fps]\nscale = 100.0\ncolor = [2.0, -1.0, 0.5, 1.0]\n")
                .unwrap();
        let fps = layout.get(FPS);
        assert_eq!(fps.scale, ElementLayout::MAX_SCALE);
        assert_eq!(fps.color, Some([1.0, 0.0, 0.5, 1.0]));
    }

    #[test]
    fn crosshair_shape_round_trips_and_old_files_get_defaults() {
        use crate::hud::crosshair::CrosshairStyle;
        let mut layout = HudLayout::default();
        layout.crosshair.style = CrosshairStyle::CrossDot;
        layout.crosshair.gap = 6.0;
        assert_eq!(HudLayout::parse(&layout.to_toml()).unwrap(), layout);
        let old = HudLayout::parse("[elements.fps]\nenabled = false\n").unwrap();
        assert_eq!(old.crosshair, CrosshairShape::default());
        assert!(old.get(CROSSHAIR).enabled);
        let bad = HudLayout::parse("[crosshair]\nsize = 9999.0\n").unwrap();
        assert_eq!(bad.crosshair.size, CrosshairShape::MAX_SIZE);
    }

    #[test]
    fn invalid_or_missing_file_yields_defaults() {
        let dir = std::env::temp_dir().join(format!("qf-hud-layout-{}", std::process::id()));
        let path = dir.join("hud.toml");
        let (layout, error) = HudLayout::load(&path);
        assert_eq!(layout, HudLayout::default());
        assert!(error.is_none());

        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(&path, "elements = 3 ???").unwrap();
        let (layout, error) = HudLayout::load(&path);
        assert_eq!(layout, HudLayout::default());
        assert!(error.is_some());

        let mut custom = HudLayout::default();
        custom.reset();
        custom.save(&path).unwrap();
        assert_eq!(HudLayout::load(&path), (custom, None));
        std::fs::remove_dir_all(&dir).unwrap();
    }
}
