//! Persisted presentation layout for fallback and scripted HUD elements.
//!
//! Each named element has an enabled flag, a screen anchor, a layout scale, and an optional RGBA
//! override. Layout values are client-only settings: they never enter the simulation or demo
//! state. They are consumed by the menu/customization UI and applied to the fallback elements
//! and runtime HUD toggles.
//!
//! Screen anchors use [`qf_render::canvas::Anchor`], with screen coordinates measured in pixels
//! from the top-left. A margin is measured in logical pixels and is multiplied by the viewport
//! DPI scale when placed. Scales are clamped to the range exposed by
//! [`crate::hud::layout::ElementLayout::MIN_SCALE`] through
//! [`crate::hud::layout::ElementLayout::MAX_SCALE`], and the crosshair element
//! is always pinned to the screen centre.
#![allow(dead_code)]

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use serde::{Deserialize, Serialize};

use crate::hud::crosshair::CrosshairShape;
use qf_render::canvas::{Anchor, HAnchor, VAnchor};

/// Layout element name for the units-per-second counter.
pub const UPS: &str = "ups";
/// Layout element name for the frames-per-second counter.
pub const FPS: &str = "fps";
/// Layout element name for the movement-recording indicator.
pub const RECORD: &str = "record";
/// Layout element name for the weapon-slot bar.
pub const WEAPONS: &str = "weapons";
/// Layout element name for the selected-weapon ammo block.
pub const AMMO: &str = "ammo";
/// Layout element name for the crosshair.
///
/// This element is not movable: [`HudLayout::get`] and [`HudLayout::set`] always pin it to the
/// centre of the screen.
pub const CROSSHAIR: &str = "crosshair";

#[derive(Clone, Copy, Debug, PartialEq, Serialize, Deserialize)]
#[serde(default)]
/// Layout and presentation overrides for one named HUD element.
///
/// Scale and margin values use logical-pixel units before viewport DPI scaling. RGBA components
/// are stored as floating-point values from `0.0` through `1.0`; hand-edited values outside that
/// range are clamped when TOML is parsed.
pub struct ElementLayout {
    /// Whether the element is drawn. Disabled elements produce no fallback drawing commands.
    pub enabled: bool,
    /// Screen anchor and inward margin for the element's top-left box.
    pub anchor: Anchor,
    /// Multiplies the element's logical-pixel dimensions; parsed values are clamped to
    /// [`ElementLayout::MIN_SCALE`] through [`ElementLayout::MAX_SCALE`].
    pub scale: f32,
    /// Overrides the element's main colour (RGBA, 0..1) when set.
    pub color: Option<[f32; 4]>,
}

impl ElementLayout {
    /// Smallest layout scale accepted during TOML sanitization.
    pub const MIN_SCALE: f32 = 0.5;
    /// Largest layout scale accepted during TOML sanitization.
    pub const MAX_SCALE: f32 = 4.0;

    /// Creates an enabled element layout at the requested anchor and logical-pixel margin.
    ///
    /// The initial scale is `1.0` and no explicit RGBA colour override is installed.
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
/// Complete client-side HUD layout and preset selection.
///
/// `elements` stores overrides for named fallback elements. The remaining fields select Warsow
/// HUD programs and optional runtime overlays. Values in this type are presentation settings,
/// not simulation state, and may be reset or replaced without changing a session or demo.
pub struct HudLayout {
    /// Per-name element layouts keyed by constants such as [`UPS`] and [`CROSSHAIR`].
    ///
    /// Missing names resolve through [`HudLayout::default_for`]; entries for the crosshair are
    /// centre-pinned by [`HudLayout::get`] and [`HudLayout::set`].
    pub elements: BTreeMap<String, ElementLayout>,
    /// Shape of the crosshair element.
    pub crosshair: CrosshairShape,
    /// Asset name of the regular-play HUD program.
    pub hud: String,
    /// Asset name of the spectator HUD program.
    pub spec_hud: String,
    /// Whether the fallback FPS counter is enabled.
    pub show_fps: bool,
    /// Units-per-second display mode. Parsed values are clamped to `0..=3`.
    pub show_speed: i32,
    /// Whether the runtime HUD should show recent pickup feedback.
    pub show_pickup: bool,
    /// Whether the runtime HUD should show item respawn timers.
    pub show_item_timers: bool,
    /// Whether the runtime HUD should show strafe/acceleration feedback.
    pub show_strafe: bool,
    /// Whether the runtime HUD should show currently pressed movement/action keys.
    pub show_pressed_keys: bool,
    /// Minimap display mode. Parsed values are clamped to `0..=2`.
    pub show_minimap: i32,
    /// Teammate marker display mode. Parsed values are clamped to `0..=2`.
    pub show_teammates: i32,
}

impl HudLayout {
    /// Returns the built-in layout for a named HUD element.
    ///
    /// Recognized names include [`UPS`], [`FPS`], [`RECORD`], [`WEAPONS`], [`AMMO`], and
    /// [`CROSSHAIR`]. Unknown names receive the top-left default with a `[16, 16]` logical-pixel
    /// margin. The crosshair default is centred at the origin with a zero margin.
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

    /// Returns the effective layout of `name`, falling back to its built-in default.
    ///
    /// A missing element entry does not mutate [`Self::elements`]. The crosshair is always
    /// replaced with a centre/middle anchor before the value is returned, regardless of a saved
    /// off-centre entry.
    pub fn get(&self, name: &str) -> ElementLayout {
        let layout = self
            .elements
            .get(name)
            .copied()
            .unwrap_or_else(|| Self::default_for(name));
        Self::pinned(name, layout)
    }

    /// Stores `layout` under `name`, pinning the crosshair to the screen centre.
    ///
    /// Other element names may be moved freely. Saving an off-centre crosshair layout is
    /// therefore not enough to move it; the crosshair anchor is normalized before storage.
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

    /// Replaces this layout with [`HudLayout::default`].
    ///
    /// The replacement includes built-in element placement, the default crosshair shape, default
    /// HUD preset names, and default runtime overlay toggles.
    pub fn reset(&mut self) {
        *self = Self::default();
    }

    /// Parses and sanitizes HUD layout TOML.
    ///
    /// `serde(default)` supplies missing fields and elements, scale and margin values are checked
    /// for finite ranges, crosshair geometry is clamped, preset names are trimmed, and the three
    /// integer display modes are clamped to their supported ranges. A crosshair entry cannot
    /// override its centre-pinned position.
    ///
    /// # Examples
    ///
    /// ```rust
    /// use qf_client::hud::layout::{HudLayout, FPS};
    ///
    /// let layout = HudLayout::parse("[elements.fps]\nenabled = false\n").unwrap();
    /// assert!(!layout.get(FPS).enabled);
    /// assert_eq!(layout.show_speed, 1);
    /// ```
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

    /// Converts the layout fields used by scripted/runtime HUD overlays into
    /// [`crate::hud::runtime::HudToggles`].
    ///
    /// Fields that are not represented directly by this TOML layout retain the defaults from
    /// [`crate::hud::runtime::HudToggles::default`].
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

    /// Serializes this layout as deterministic, human-readable TOML.
    ///
    /// The layout's data model is fully serializable, so this method uses `expect` internally for
    /// the serialization operation and does not return a serialization error.
    pub fn to_toml(&self) -> String {
        toml::to_string_pretty(self).expect("layout serializes")
    }

    /// Loads and parses `path`.
    ///
    /// A missing file yields [`HudLayout::default`] with no error. Invalid TOML or any other read
    /// failure yields defaults and a human-readable error string containing the path and cause.
    /// The caller may log that string and continue with the fallback layout.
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

    /// Creates parent directories as needed and writes this layout as TOML.
    ///
    /// Existing files are replaced. The result reports I/O failures from directory creation or
    /// file writing.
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

/// Returns the platform user configuration directory for qfusion.
///
/// On Windows this is `%APPDATA%\qfusion`. On Unix-like systems it uses
/// `$XDG_CONFIG_HOME/qfusion` when `XDG_CONFIG_HOME` is set, otherwise `~/.config/qfusion`.
/// The function returns `None` when neither supported platform variable is available.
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

/// Returns the conventional TOML layout path below [`config_dir`], when available.
///
/// The current filename is `hud.toml`. Callers use this for loading and saving the
/// [`HudLayout`] without prescribing a user-specific directory themselves.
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
