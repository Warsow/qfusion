//! Weapon bar, current-weapon label and ammo counter.
//!
//! Pure drawing from a [`crate::hud::weapon::WeaponSnapshot`] taken from the local player's
//! [`qf_sim::combat::Inventory`]. The client feeds
//! [`crate::hud::weapon::WeaponSnapshot::from_inventory`] once per frame, outside the sim.
use std::fmt::Write;

use qf_sim::combat::{Inventory, WeaponId};

use crate::hud::layout::{self, ElementLayout, HudLayout};
use qf_render::canvas::{Canvas, Rect, Screen, text_size};

/// Ammunition count at or below which the fallback weapon HUD uses a low-ammo warning colour.
///
/// Weapons with `ammo_per_shot == 0` are free-use weapons and do not enter this low-ammo path.
pub const LOW_AMMO: u32 = 5;

#[derive(Clone, Debug, PartialEq)]
/// Frame snapshot of a player's selected weapon and canonical owned-weapon slots.
///
/// The snapshot is presentation data copied from [`qf_sim::combat::Inventory`]; it does not expose or mutate
/// inventory state. `slots` contains canonical weapon order and the remaining ammo associated
/// with each owned weapon.
pub struct WeaponSnapshot {
    /// Weapon being used (or switching to, if a switch is pending).
    pub selected: Option<WeaponId>,
    /// Owned weapons in canonical order with their ammo.
    pub slots: Vec<(WeaponId, u32)>,
}

impl WeaponSnapshot {
    /// Copies the pending-or-selected weapon and owned slots out of `inventory`.
    ///
    /// A pending weapon switch takes precedence over the currently selected weapon. Ownership
    /// and ammo values come from [`qf_sim::combat::Inventory::owned`], in the inventory's canonical order.
    pub fn from_inventory(inventory: &Inventory) -> Self {
        Self {
            selected: inventory.pending().or(inventory.selected()),
            slots: inventory.owned().collect(),
        }
    }

    /// Returns the ammo count for the selected weapon, if it is present in [`Self::slots`].
    ///
    /// `None` means no weapon is selected or the selected weapon is absent from the snapshot's
    /// owned list. It does not imply that the weapon is free to use.
    ///
    /// # Examples
    ///
    /// ```rust
    /// use qf_client::hud::weapon::WeaponSnapshot;
    /// use qf_sim::combat::WeaponId;
    ///
    /// let snapshot = WeaponSnapshot {
    ///     selected: Some(WeaponId::RocketLauncher),
    ///     slots: vec![(WeaponId::RocketLauncher, 10)],
    /// };
    /// assert_eq!(snapshot.selected_ammo(), Some(10));
    /// ```
    pub fn selected_ammo(&self) -> Option<u32> {
        let selected = self.selected?;
        self.slots.iter().find(|(w, _)| *w == selected).map(|s| s.1)
    }
}

/// Fallback renderer for the selected weapon/ammo block and owned-weapon bar.
///
/// Drawing is passive: [`WeaponHud::draw`] emits canvas rectangles and text from
/// [`WeaponHud::snapshot`] and the stored element layouts. It does not inspect or modify the
/// simulation inventory. Narrow screens shrink the weapon bar so the bar remains within 8 logical
/// pixels of each horizontal edge.
pub struct WeaponHud {
    /// Latest weapon snapshot copied from the local inventory, or `None` outside inventory state.
    pub snapshot: Option<WeaponSnapshot>,
    bar: ElementLayout,
    ammo: ElementLayout,
}

impl WeaponHud {
    const PIXEL: f32 = 3.0;

    /// Creates a renderer with no snapshot and the built-in weapon/ammo layouts.
    pub fn new() -> Self {
        Self {
            snapshot: None,
            bar: HudLayout::default_for(layout::WEAPONS),
            ammo: HudLayout::default_for(layout::AMMO),
        }
    }

    /// Approximate viewport-pixel size of the selected-weapon name/ammo block.
    ///
    /// The calculation uses a 12-character name width, a 3-character ammo width, and the same
    /// 3-pixel fallback unit used by [`WeaponHud::draw`]. Both layout and screen/DPI scale affect
    /// the result.
    pub fn ammo_size(layout_scale: f32, screen_scale: f32) -> [f32; 2] {
        let pixel = Self::PIXEL * layout_scale * screen_scale;
        let name = text_size(12, pixel * 0.5);
        let ammo = text_size(3, pixel * 2.0);
        [name[0].max(ammo[0]), name[1] + pixel + ammo[1]]
    }

    /// Approximate viewport-pixel size of a weapon bar containing `slots` cells.
    ///
    /// It includes one gap between adjacent cells and assumes the bar has not been narrowed to
    /// fit a viewport. [`WeaponHud::draw`] may apply an additional width reduction.
    pub fn bar_size(slots: usize, layout_scale: f32, screen_scale: f32) -> [f32; 2] {
        let pixel = Self::PIXEL * layout_scale * screen_scale;
        let cell = Self::cell_size(pixel);
        let count = slots as f32;
        [count * cell[0] + (count - 1.0).max(0.0) * pixel, cell[1]]
    }

    fn cell_size(pixel: f32) -> [f32; 2] {
        let text = text_size(4, pixel * 0.75);
        [text[0] + pixel * 2.0, text[1] * 2.0 + pixel * 3.0]
    }

    /// Applies the layout entries named [`crate::hud::layout::WEAPONS`] and
    /// [`crate::hud::layout::AMMO`].
    ///
    /// This copies element enabled/anchor/scale/colour settings; it does not alter the snapshot.
    pub fn set_layout(&mut self, layout: &HudLayout) {
        self.bar = layout.get(layout::WEAPONS);
        self.ammo = layout.get(layout::AMMO);
    }

    /// Appends selected-ammo and weapon-bar drawing commands to `canvas`.
    ///
    /// With no snapshot, no commands are appended. Otherwise each independently enabled element
    /// is drawn with the supplied viewport size and DPI scale. A free-ammo weapon is shown as
    /// `--`; ordinary counts at or below [`LOW_AMMO`] use red warning text.
    pub fn draw(&self, screen: &Screen, canvas: &mut Canvas) {
        let Some(snapshot) = &self.snapshot else {
            return;
        };
        self.draw_ammo(snapshot, screen, canvas);
        self.draw_bar(snapshot, screen, canvas);
    }

    fn draw_ammo(&self, snapshot: &WeaponSnapshot, screen: &Screen, canvas: &mut Canvas) {
        let layout = &self.ammo;
        let Some(weapon) = snapshot.selected else {
            return;
        };
        if !layout.enabled {
            return;
        }
        let pixel = Self::PIXEL * layout.scale * screen.scale;
        let name = weapon.def().name.to_uppercase();
        let free = weapon.def().ammo_per_shot == 0;
        let mut ammo = String::new();
        if free {
            ammo.push_str("--");
        } else {
            let _ = write!(ammo, "{}", snapshot.selected_ammo().unwrap_or(0));
        }
        let name_size = text_size(name.chars().count(), pixel * 0.5);
        let ammo_size = text_size(ammo.chars().count(), pixel * 2.0);
        let gap = pixel;
        let size = [
            name_size[0].max(ammo_size[0]),
            name_size[1] + gap + ammo_size[1],
        ];
        let [x, y] = layout.anchor.place(screen, size);
        canvas.shadowed_text(
            &name,
            [x + (size[0] - name_size[0]) * 0.5, y],
            pixel * 0.5,
            [0.8, 0.8, 0.8, 1.0],
        );
        let low = !free && snapshot.selected_ammo().unwrap_or(0) <= LOW_AMMO;
        let default = if low {
            [1.0, 0.25, 0.2, 1.0]
        } else {
            [1.0, 1.0, 1.0, 1.0]
        };
        canvas.shadowed_text(
            &ammo,
            [x + (size[0] - ammo_size[0]) * 0.5, y + name_size[1] + gap],
            pixel * 2.0,
            if low {
                default
            } else {
                layout.color.unwrap_or(default)
            },
        );
    }

    fn draw_bar(&self, snapshot: &WeaponSnapshot, screen: &Screen, canvas: &mut Canvas) {
        let layout = &self.bar;
        if !layout.enabled || snapshot.slots.is_empty() {
            return;
        }
        let mut pixel = Self::PIXEL * layout.scale * screen.scale;
        let count = snapshot.slots.len() as f32;
        // Every dimension is linear in `pixel`, so shrink it until the bar fits the window.
        let unit = Self::bar_size(snapshot.slots.len(), 1.0, 1.0)[0] / Self::PIXEL;
        let max_width = (screen.width - 8.0).max(1.0);
        if unit * pixel > max_width {
            pixel = max_width / unit;
        }
        let cell_chars = 4;
        let text = text_size(cell_chars, pixel * 0.75);
        let pad = pixel;
        let cell = [text[0] + pad * 2.0, text[1] * 2.0 + pad * 3.0];
        let gap = pad;
        let size = [count * cell[0] + (count - 1.0) * gap, cell[1]];
        let [x, y] = layout.anchor.place(screen, size);
        let color = layout.color.unwrap_or([1.0, 1.0, 1.0, 1.0]);
        for (i, (weapon, ammo)) in snapshot.slots.iter().enumerate() {
            let cx = x + i as f32 * (cell[0] + gap);
            let selected = snapshot.selected == Some(*weapon);
            canvas.rects.push(Rect {
                x: cx,
                y,
                w: cell[0],
                h: cell[1],
                color: if selected {
                    [0.25, 0.3, 0.45, 0.85]
                } else {
                    [0.0, 0.0, 0.0, 0.45]
                },
            });
            let tint = if selected {
                color
            } else {
                [color[0] * 0.7, color[1] * 0.7, color[2] * 0.7, color[3]]
            };
            canvas.text(
                &weapon.def().short_name.to_uppercase(),
                [cx + pad, y + pad],
                pixel * 0.75,
                tint,
            );
            let free = weapon.def().ammo_per_shot == 0;
            let low = !free && *ammo <= LOW_AMMO;
            canvas.text(
                &if free {
                    "--".to_string()
                } else {
                    ammo.to_string()
                },
                [cx + pad, y + pad * 2.0 + text[1]],
                pixel * 0.75,
                if low { [1.0, 0.25, 0.2, 1.0] } else { tint },
            );
        }
    }
}

impl Default for WeaponHud {
    fn default() -> Self {
        Self::new()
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

    fn inventory() -> Inventory {
        let mut inv = Inventory::default();
        inv.give_weapon(WeaponId::RocketLauncher, 10);
        inv.give_weapon(WeaponId::Electrobolt, 3);
        inv
    }

    #[test]
    fn snapshot_lists_owned_weapons_and_selected_ammo() {
        let mut inv = inventory();
        inv.select_best();
        let snap = WeaponSnapshot::from_inventory(&inv);
        assert!(snap.slots.contains(&(WeaponId::RocketLauncher, 10)));
        assert!(snap.slots.iter().all(|(w, _)| inv.owns(*w)));
        let selected = snap.selected.expect("a weapon is selected");
        assert_eq!(snap.selected_ammo(), Some(inv.ammo(selected)));
    }

    #[test]
    fn nothing_is_drawn_without_a_snapshot() {
        let hud = WeaponHud::new();
        let mut canvas = Canvas::default();
        hud.draw(&SCREEN, &mut canvas);
        assert!(canvas.rects.is_empty());
    }

    #[test]
    fn draws_inside_the_screen_and_respects_disable() {
        let mut inv = inventory();
        inv.select_best();
        let mut hud = WeaponHud::new();
        hud.snapshot = Some(WeaponSnapshot::from_inventory(&inv));
        let mut canvas = Canvas::default();
        hud.draw(&SCREEN, &mut canvas);
        assert!(!canvas.rects.is_empty());
        for r in &canvas.rects {
            assert!(r.x >= 0.0 && r.y >= 0.0, "{r:?}");
            assert!(r.x + r.w <= SCREEN.width + 0.01 && r.y + r.h <= SCREEN.height + 0.01);
        }

        let mut layout = HudLayout::default();
        for name in [layout::WEAPONS, layout::AMMO] {
            let mut element = layout.get(name);
            element.enabled = false;
            layout.set(name, element);
        }
        hud.set_layout(&layout);
        canvas.clear();
        hud.draw(&SCREEN, &mut canvas);
        assert!(canvas.rects.is_empty());
    }

    #[test]
    fn full_loadout_fits_a_narrow_window() {
        let screen = Screen {
            width: 640.0,
            height: 400.0,
            scale: 1.0,
        };
        let mut hud = WeaponHud::new();
        hud.snapshot = Some(WeaponSnapshot {
            selected: Some(WeaponId::Gunblade),
            slots: WeaponId::ALL.iter().map(|w| (*w, 10)).collect(),
        });
        let mut canvas = Canvas::default();
        hud.draw(&screen, &mut canvas);
        for r in &canvas.rects {
            assert!(r.x >= -0.01 && r.x + r.w <= screen.width + 0.01, "{r:?}");
        }
    }

    #[test]
    fn low_ammo_turns_red() {
        let mut hud = WeaponHud::new();
        hud.snapshot = Some(WeaponSnapshot {
            selected: Some(WeaponId::Electrobolt),
            slots: vec![(WeaponId::Electrobolt, 1)],
        });
        let mut canvas = Canvas::default();
        hud.draw(&SCREEN, &mut canvas);
        assert!(
            canvas
                .rects
                .iter()
                .any(|r| r.color == [1.0, 0.25, 0.2, 1.0])
        );
    }
}
