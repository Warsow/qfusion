//! Shared weapon and rendering helpers used by the HUD runtime and frame
//! presentation.
//!
//! Functions in this module append to a [`qf_render::canvas::Canvas`] or resolve environment data
//! into the input types expected by canvas and minimap renderers. Coordinates,
//! widths, heights, offsets, icon sizes, and text positions are in viewport
//! pixels unless a function explicitly says otherwise. RGBA arrays use channels
//! in the `0.0..=1.0` range. World positions for minimap and teammate rendering
//! remain world-space values.
#![allow(clippy::too_many_arguments)]

use qf_content::hud::constants::{TEAM_ALPHA, TEAM_BETA, TEAM_PLAYERS, TEAM_SPECTATOR};
use qf_content::items;
use qf_sim::combat::WeaponId;

use crate::hud::world_overlays::{
    MiniMapIcon, MiniMapParams, TeammateMarker, draw_minimap, draw_teammates,
};
use qf_render::canvas::{Canvas, FontSpec, HudAlign, HudBlend};

use super::env::{HudEnv, tag_to_weapon_id, weapon_id_to_tag};

/// One weapon entry derived from the latest
/// [`WeaponSnapshot`](crate::hud::weapon::WeaponSnapshot) and item database.
///
/// The entry carries both the script-facing item tag and the typed weapon
/// identifier, plus ammunition and ownership/selection state used by weapon
/// list, icon, and ammo renderers.
#[derive(Clone, Debug, PartialEq)]
pub struct WeaponSlot {
    /// Weapon identifier represented by this slot.
    pub weapon: WeaponId,
    /// Warsow-style item tag for this weapon.
    pub tag: i32,
    /// Strong ammunition count in the latest weapon snapshot.
    ///
    /// This is `0` for an unowned slot or a slot with no ammunition entry.
    pub ammo: u32,
    /// Whether the weapon snapshot contains this weapon.
    pub owned: bool,
    /// Whether this weapon is the snapshot's selected weapon.
    pub selected: bool,
}

/// Builds the ordered list of weapons owned or carrying ammunition in `env`.
///
/// Slots follow [`qf_sim::combat::WeaponId::ALL`] order. A weapon is included when the
/// environment's latest [`WeaponSnapshot`](crate::hud::weapon::WeaponSnapshot)
/// owns it or reports a positive ammunition count; the method does not add
/// every weapon with a zero-valued entry. `owned` and `selected` describe the
/// snapshot, while `tag` is converted with
/// [`crate::hud::runtime::env::weapon_id_to_tag`].
pub fn weapon_list(env: &HudEnv) -> Vec<WeaponSlot> {
    let snapshot = env.weapon_snapshot.as_ref();
    let slots: Vec<_> = WeaponId::ALL
        .into_iter()
        .filter_map(|weapon| {
            let slot = snapshot.and_then(|snapshot| {
                snapshot
                    .slots
                    .iter()
                    .find(|(entry, _)| *entry == weapon)
                    .copied()
            });
            let owned = slot.is_some();
            let ammo = slot.map(|(_, ammo)| ammo).unwrap_or(0);
            (owned || ammo > 0).then(|| WeaponSlot {
                weapon,
                tag: weapon_id_to_tag(weapon),
                ammo,
                owned,
                selected: snapshot.and_then(|snapshot| snapshot.selected) == Some(weapon),
            })
        })
        .collect();
    slots
}

/// Resolves the shader to draw for a weapon slot.
///
/// Unowned slots use the item definition's `nogun_icon`. An owned Gunblade with
/// positive ammunition uses the blast icon, and an owned, charging Instagun
/// uses its charge-stage icon (`_0`, `_1`, or `_2`). Other owned weapons use
/// the normal item icon. Returns `None` if the item tag or appropriate icon is
/// unavailable.
pub fn weapon_icon(env: &HudEnv, slot: &WeaponSlot) -> Option<&'static str> {
    if !slot.owned {
        return items::item_by_tag(slot.tag).and_then(|item| item.nogun_icon);
    }
    if slot.weapon == WeaponId::Gunblade && slot.ammo > 0 {
        return Some("gfx/hud/icons/weapon/gunblade_blast");
    }
    if slot.weapon == WeaponId::Instagun && env.instagun_charging {
        let charge = env.instagun_charge.clamp(0, 2);
        return match charge {
            0 => Some("gfx/hud/icons/weapon/instagun_0"),
            1 => Some("gfx/hud/icons/weapon/instagun_1"),
            _ => Some("gfx/hud/icons/weapon/instagun_2"),
        };
    }
    items::item_by_tag(slot.tag).and_then(|item| item.icon)
}

/// Resolves the icon shader for the weapon selected in `env`.
///
/// The selected item's tag is converted to a `WeaponId`. If no matching slot is
/// present in the weapon snapshot, a synthetic owned and selected slot is used
/// with `env.ammo` for ammunition and `env.weapon_item` for the tag. Returns
/// `None` if the tag is unknown or no icon can be resolved.
pub fn active_weapon_icon(env: &HudEnv) -> Option<&'static str> {
    let weapon = tag_to_weapon_id(env.weapon_item)?;
    let slot = weapon_list(env)
        .into_iter()
        .find(|slot| slot.weapon == weapon)
        .unwrap_or(WeaponSlot {
            weapon,
            tag: env.weapon_item,
            ammo: env.ammo.max(0) as u32,
            owned: true,
            selected: true,
        });
    weapon_icon(env, &slot)
}

/// Returns the HUD team RGBA color for an integer team identifier.
///
/// Alpha and Beta use `env.toggles.team_colors` entries `0` and `1`. Players
/// are white, spectators are a medium gray, and unrecognized values are white.
pub fn team_color(env: &HudEnv, team: i32) -> [f32; 4] {
    match team {
        TEAM_ALPHA => env.toggles.team_colors[0],
        TEAM_BETA => env.toggles.team_colors[1],
        TEAM_PLAYERS => [1.0, 1.0, 1.0, 1.0],
        TEAM_SPECTATOR => [0.65, 0.65, 0.65, 1.0],
        _ => [1.0, 1.0, 1.0, 1.0],
    }
}

/// Adds a sub-picture draw command with alpha blending and the environment's
/// team palette.
///
/// `x`, `y`, `w`, and `h` are viewport-pixel positions and dimensions.
/// `uv` is `[s1, t1, s2, t2]`; `rotation` is in degrees. `color` is an RGBA
/// multiplier. The environment's two team colors are supplied to the canvas for
/// shader/team tint handling.
pub fn draw_pic(
    canvas: &mut Canvas,
    env: &HudEnv,
    shader: &str,
    x: f32,
    y: f32,
    w: f32,
    h: f32,
    uv: [f32; 4],
    rotation: f32,
    color: [f32; 4],
) {
    canvas.draw_sub_pic(
        shader,
        x,
        y,
        w,
        h,
        uv,
        rotation,
        color,
        HudBlend::Alpha,
        Some(env.toggles.team_colors),
    );
}

/// Appends the resolved crosshair rectangles to `canvas`.
///
/// `center` is in viewport pixels. The shape is sanitized before use, then
/// thickness, length, and gap are scaled from the 600-pixel reference height
/// and rounded with minimum values of one pixel. Cross and dot styles append
/// separate dark outlines and foreground rectangles. This function does not
/// inspect [`crate::hud::runtime::env::HudEnv::hide_crosshair`]; callers decide
/// whether to hide it.
pub fn draw_crosshair(canvas: &mut Canvas, env: &HudEnv, center: [f32; 2]) {
    use crate::hud::crosshair::CrosshairStyle;
    use qf_render::canvas::Rect;
    let shape = env.crosshair.shape.sanitized();
    let scale = env.vid_height / 600.0;
    let thickness = (shape.thickness * scale).round().max(1.0);
    let length = (shape.size * scale).round().max(1.0);
    let gap = (shape.gap * scale).round();
    let half = (thickness * 0.5).floor();
    let cross = matches!(
        shape.style,
        CrosshairStyle::Cross | CrosshairStyle::CrossDot
    );
    let dot = matches!(shape.style, CrosshairStyle::Dot | CrosshairStyle::CrossDot);
    let mut parts = Vec::new();
    if cross {
        parts.push([center[0] + gap, center[1] - half, length, thickness]);
        parts.push([
            center[0] - gap - length,
            center[1] - half,
            length,
            thickness,
        ]);
        parts.push([center[0] - half, center[1] + gap, thickness, length]);
        parts.push([
            center[0] - half,
            center[1] - gap - length,
            thickness,
            length,
        ]);
    }
    if dot {
        parts.push([center[0] - half, center[1] - half, thickness, thickness]);
    }
    let outline = [0.0, 0.0, 0.0, 0.6 * env.crosshair.color[3]];
    let edge = (scale * 0.5).round().max(1.0);
    for part in &parts {
        canvas.rects.push(Rect {
            x: part[0] - edge,
            y: part[1] - edge,
            w: part[2] + edge * 2.0,
            h: part[3] + edge * 2.0,
            color: outline,
        });
    }
    for part in parts {
        canvas.rects.push(Rect {
            x: part[0],
            y: part[1],
            w: part[2],
            h: part[3],
            color: env.crosshair.color,
        });
    }
}

/// Adds a minimap command populated from the environment's current state.
///
/// `x`, `y`, `w`, and `h` are viewport-pixel placement values. `align`,
/// `font_family`, name/item flags, and `color` control minimap presentation.
/// Player, item, and custom-icon lists are converted from `env`, and minimap
/// world bounds, dimensions, team colors, and texture availability are passed
/// through to the shared world-overlay renderer.
pub fn draw_minimap_for_env(
    canvas: &mut Canvas,
    env: &HudEnv,
    align: HudAlign,
    x: f32,
    y: f32,
    w: f32,
    h: f32,
    color: [f32; 4],
    font_family: &str,
    draw_player_names: bool,
    draw_item_names: bool,
) {
    let players = env.minimap_players();
    let items = env.minimap_items();
    let icons: Vec<_> = env
        .minimap_icons
        .iter()
        .map(|icon| MiniMapIcon {
            origin: icon.origin,
            shader: &icon.shader,
            size: icon.size,
            color: icon.color,
        })
        .collect();
    draw_minimap(
        canvas,
        MiniMapParams {
            map_name: &env.map_name,
            world_mins: env.world_mins,
            world_maxs: env.world_maxs,
            x,
            y,
            w,
            h,
            align,
            color,
            vid_width: env.vid_width,
            vid_height: env.vid_height,
            font_family,
            draw_player_names,
            draw_item_names,
            players: &players,
            items: &items,
            icons: &icons,
            team_colors: env.toggles.team_colors,
            has_minimap_texture: env.has_minimap_texture,
        },
    );
}

/// Adds teammate-location overlays using the environment's view and team state.
///
/// Alpha-team environments use the first configured team color and Beta-team
/// environments use the second. Spectators and unknown teams use the Alpha
/// entry too. The forward vector and all view dimensions come from `env`.
pub fn draw_team_locations(canvas: &mut Canvas, env: &HudEnv) {
    let team = env.toggles.team_colors[if env.team == TEAM_BETA { 1 } else { 0 }];
    draw_teammates(
        canvas,
        env.teammate_mvp,
        env.eye,
        crate::hud::runtime::env::view_forward(env.view_angles),
        env.vid_width,
        env.vid_height,
        team,
        &env.teammate_markers,
        env.toggles.show_teammates,
    );
}

/// Adds one styled-text command using a font, alignment, viewport position, and
/// RGBA color.
///
/// `x` and `y` are viewport-pixel cursor positions. When
/// `parse_color_tokens` is true, engine-style color tokens in `text` are parsed;
/// otherwise the text is drawn literally. `max_width` is forwarded directly;
/// this helper currently passes `None`, so callers may use it where wrapping or
/// clipping is not needed.
pub fn draw_text(
    canvas: &mut Canvas,
    font: FontSpec,
    align: HudAlign,
    x: f32,
    y: f32,
    color: [f32; 4],
    parse_color_tokens: bool,
    max_width: Option<f32>,
    text: impl Into<String>,
) {
    canvas.draw_styled_text(
        font,
        align,
        [x, y],
        color,
        parse_color_tokens,
        max_width,
        text,
    );
}

/// Creates an occluded, carrier-marked teammate marker at `origin`.
///
/// The returned marker is positioned in world coordinates and has
/// `is_carrier == true` and `occluded == true`.
pub fn carrier_marker(origin: qf_math::Vec3) -> TeammateMarker {
    TeammateMarker {
        origin,
        is_carrier: true,
        occluded: true,
    }
}
