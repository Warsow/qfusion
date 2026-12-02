//! World-and-minimap HUD overlay helpers matching legacy cgame presentation rules.
//!
//! This module separates pure projection/layout calculations from scripted HUD state. Minimap
//! coordinates use world `x`/`y` for horizontal placement and world `z` for a clamped depth
//! marker scale. Screen rectangles and names use viewport-pixel coordinates with the origin at
//! the top-left. Teammate and pointed-player helpers consume world origins plus camera/view data
//! and append only on-screen canvas commands.
//!
//! The helper types in this file are rendering inputs; callers should treat their slices and
//! fields as the current frame's snapshot rather than mutable game state.

#![allow(dead_code)]

use qf_content::hud::constants::{TEAM_ALPHA, TEAM_BETA};
use qf_math::{Mat4, Vec3};

use qf_render::canvas::{Canvas, FontSpec, FontStyle, HAnchor, HudAlign, VAnchor};

#[derive(Clone, Copy, Debug)]
/// Current-frame player data needed to draw a minimap marker.
pub struct MiniMapPlayer<'a> {
    /// Player world-space origin; its `x`/`y` coordinates are projected into the minimap.
    pub origin: Vec3,
    /// Legacy team constant used to select Alpha/Beta/neutral marker colour.
    pub team: i32,
    /// Whether this is the local/self player, which adds the downward self-arrow.
    pub is_self: bool,
    /// Player name, including optional color tokens that are stripped before screen text.
    pub name: &'a str,
}

#[derive(Clone, Copy, Debug)]
/// Current-frame world item data needed to draw a minimap pickup icon.
pub struct MiniMapItem<'a> {
    /// Item world-space origin projected onto the minimap.
    pub origin: Vec3,
    /// Asset shader/path for the item icon.
    pub icon: &'a str,
    /// Short name shown when item-name labels are enabled.
    pub short_name: &'a str,
}

#[derive(Clone, Copy, Debug)]
/// Current-frame arbitrary world icon data for the minimap.
pub struct MiniMapIcon<'a> {
    /// World-space origin projected onto the minimap.
    pub origin: Vec3,
    /// Asset shader/path for the icon.
    pub shader: &'a str,
    /// Logical icon size multiplied by the 600-pixel reference-height scale.
    pub size: f32,
    /// RGBA icon colour with normalized components.
    pub color: [f32; 4],
}

/// Complete parameters for one minimap draw call.
///
/// World bounds are squared in `x`/`y` before projection. Positions and
/// dimensions are in viewport pixels; labels and markers scale with video
/// height. The draw function emits nothing if `has_minimap_texture` is false.
pub struct MiniMapParams<'a> {
    /// Map identifier used as `minimaps/{map_name}`.
    pub map_name: &'a str,
    /// Lower world-space bounds before square expansion.
    pub world_mins: Vec3,
    /// Upper world-space bounds before square expansion.
    pub world_maxs: Vec3,
    /// Minimap anchor base x position in viewport pixels.
    pub x: f32,
    /// Minimap anchor base y position in viewport pixels.
    pub y: f32,
    /// Width of the minimap rectangle in viewport pixels.
    pub w: f32,
    /// Height of the minimap rectangle in viewport pixels.
    pub h: f32,
    /// Alignment used to place the minimap box.
    pub align: HudAlign,
    /// Base texture/minimap RGBA colour with normalized components.
    pub color: [f32; 4],
    /// Current viewport width in pixels.
    pub vid_width: f32,
    /// Current viewport height in pixels.
    pub vid_height: f32,
    /// Font family used for player and item labels.
    pub font_family: &'a str,
    /// Whether cleaned player names are drawn beside player markers.
    pub draw_player_names: bool,
    /// Whether item short names are drawn beside item icons.
    pub draw_item_names: bool,
    /// Player markers for the current frame.
    pub players: &'a [MiniMapPlayer<'a>],
    /// Pickup items for the current frame.
    pub items: &'a [MiniMapItem<'a>],
    /// Arbitrary world icons for the current frame.
    pub icons: &'a [MiniMapIcon<'a>],
    /// Alpha/Beta team marker colours, in that order.
    pub team_colors: [[f32; 4]; 2],
    /// Whether a `minimaps/{map_name}` texture exists and may be drawn.
    pub has_minimap_texture: bool,
}

#[derive(Clone, Copy, Debug)]
/// One teammate used for world-space screen indicator placement.
pub struct TeammateMarker {
    /// Teammate origin in world units; indicators use a head point 56 units above it.
    pub origin: Vec3,
    /// Whether this teammate is carrying the bomb/objective.
    pub is_carrier: bool,
    /// Whether the teammate is hidden by world geometry in the trace used by the caller.
    pub occluded: bool,
}

#[derive(Clone, Copy, Debug)]
/// Candidate player for pointed-player ray/box selection.
pub struct PointedPlayer {
    /// HUD entity/player ID returned on a successful hit.
    pub id: i32,
    /// Player origin in world units.
    pub origin: Vec3,
    /// Whether this candidate is alive and eligible for selection.
    pub alive: bool,
}

#[derive(Clone, Copy, Debug, PartialEq)]
/// Projection of one world point into a square minimap and normalized world depth.
pub struct MiniMapProjection {
    /// Squared world bounds used for the projection.
    pub mins: Vec3,
    /// Squared upper world bounds used for the projection.
    pub maxs: Vec3,
    /// Horizontal screen offset in the minimap rectangle, from left to right.
    pub x: f32,
    /// Vertical screen offset in the minimap rectangle, top relative to north; y increases downward.
    pub y: f32,
    /// Normalized height fraction in `0.0..=1.0`, from the projected Z bounds.
    pub z: f32,
}

/// Expands world `x`/`y` bounds to a square and ensures a non-degenerate Z range.
///
/// The side with the smaller horizontal span is padded equally on both bounds. `x` and `y` then
/// have the same span, preserving map aspect rather than stretching points. If an axis span is
/// less than `1.0` world unit, it is replaced with a span centred on the original midpoint.
/// The Z axis receives the same minimum-span normalization.
pub fn square_minimap_bounds(world_mins: Vec3, world_maxs: Vec3) -> (Vec3, Vec3) {
    let mut mins = world_mins;
    let mut maxs = world_maxs;
    let x = (maxs.x - mins.x).abs();
    let y = (maxs.y - mins.y).abs();
    if y > x {
        let pad = (y - x) * 0.5;
        mins.x -= pad;
        maxs.x += pad;
    } else {
        let pad = (x - y) * 0.5;
        mins.y -= pad;
        maxs.y += pad;
    }
    if maxs.x - mins.x < 1.0 {
        let center = (mins.x + maxs.x) * 0.5;
        mins.x = center - 0.5;
        maxs.x = center + 0.5;
    }
    if maxs.y - mins.y < 1.0 {
        let center = (mins.y + maxs.y) * 0.5;
        mins.y = center - 0.5;
        maxs.y = center + 0.5;
    }
    if maxs.z - mins.z < 1.0 {
        let center = (mins.z + maxs.z) * 0.5;
        mins.z = center - 0.5;
        maxs.z = center + 0.5;
    }
    (mins, maxs)
}

/// Projects a world point into a `w` by `h` minimap rectangle.
///
/// The world bounds are squared with [`square_minimap_bounds`] first. X increases from left to
/// right, Y is inverted from world Y so it increases downward in screen space, and Z is clamped
/// to `0.0..=1.0`. The returned `mins`/`maxs` describe the squared bounds actually used.
///
/// # Examples
///
/// ```rust
/// use qf_client::hud::world_overlays::minimap_project;
/// use qf_math::Vec3;
///
/// let projected = minimap_project(
///     Vec3::new(50.0, 25.0, 50.0),
///     Vec3::ZERO,
///     Vec3::new(100.0, 50.0, 100.0),
///     200.0,
///     100.0,
/// );
/// assert_eq!(projected.x, 100.0);
/// assert_eq!(projected.y, 50.0);
/// assert_eq!(projected.z, 0.5);
/// ```
pub fn minimap_project(
    p: Vec3,
    world_mins: Vec3,
    world_maxs: Vec3,
    w: f32,
    h: f32,
) -> MiniMapProjection {
    let (mins, maxs) = square_minimap_bounds(world_mins, world_maxs);
    let map_w = maxs.x - mins.x;
    let map_h = maxs.y - mins.y;
    let map_z = maxs.z - mins.z;
    MiniMapProjection {
        mins,
        maxs,
        x: (p.x - mins.x) / map_w * w,
        y: h - (p.y - mins.y) / map_h * h,
        z: ((p.z - mins.z) / map_z).clamp(0.0, 1.0),
    }
}

/// Draws a minimap texture and optional player/item/icon overlays.
///
/// With no minimap texture the function returns before appending any command. Otherwise it
/// places the texture with `params.align`, projects every supplied origin through the same
/// square world bounds, scales names/icons by `vid_height / 600.0`, and strips Quake-style colour
/// tokens from labels. Player markers use Alpha/Beta team colors or neutral white and include a
/// yellow arrow for `is_self`.
pub fn draw_minimap(canvas: &mut Canvas, params: MiniMapParams<'_>) {
    if !params.has_minimap_texture {
        return;
    }
    let (mins, maxs) = square_minimap_bounds(params.world_mins, params.world_maxs);
    let [x, y] = params.align.place(params.x, params.y, params.w, params.h);
    canvas.draw_pic(
        format!("minimaps/{}", params.map_name),
        x,
        y,
        params.w,
        params.h,
        params.color,
    );
    let scale = params.vid_height / 600.0;
    let project = |p: Vec3| minimap_project(p, mins, maxs, params.w, params.h);
    let draw_name = |canvas: &mut Canvas, name: &str, px: f32, py: f32, right: bool| {
        let clean = qf_render::canvas::font::strip_color_tokens(name);
        if clean.is_empty() {
            return;
        }
        canvas.draw_styled_text(
            FontSpec {
                family: params.font_family.into(),
                style: FontStyle::Normal,
                size_px: 9.0 * scale,
            },
            HudAlign::new(
                if right { HAnchor::Right } else { HAnchor::Left },
                VAnchor::Middle,
            ),
            [px, py],
            [1.0, 1.0, 1.0, params.color[3]],
            false,
            None,
            clean,
        );
    };

    for item in params.items {
        let p = project(item.origin);
        let size = 15.0 * scale;
        canvas.draw_pic(
            item.icon,
            x + p.x - size * 0.5,
            y + p.y - size * 0.5,
            size,
            size,
            [1.0, 1.0, 1.0, params.color[3]],
        );
        if params.draw_item_names {
            draw_name(
                canvas,
                item.short_name,
                x + p.x,
                y + p.y - size * 0.5,
                x + params.w * 0.5 >= params.vid_width * 0.5,
            );
        }
    }
    for icon in params.icons {
        let p = project(icon.origin);
        let size = icon.size * scale;
        canvas.draw_pic(
            icon.shader,
            x + p.x - size * 0.5,
            y + p.y - size * 0.5,
            size,
            size,
            icon.color,
        );
    }
    for player in params.players {
        let p = project(player.origin);
        let mut marker_color = if player.team == TEAM_BETA {
            params.team_colors[1]
        } else if player.team == TEAM_ALPHA {
            params.team_colors[0]
        } else {
            [1.0, 1.0, 1.0, params.color[3]]
        };
        marker_color[3] = (params.color[3] + 0.3).clamp(0.0, 1.0);
        let size = (3.0 + p.z * 10.0) * scale;
        let px = x + p.x;
        let py = y + p.y;
        canvas.draw_solid_rect(px - size * 0.5, py - size * 0.5, size, size, marker_color);
        if player.is_self {
            let arrow = size.max(8.0 * scale);
            canvas.draw_pic(
                "gfx/2d/arrow_down",
                px - arrow * 0.5,
                py - size * 0.5 - arrow,
                arrow,
                arrow,
                [1.0, 1.0, 0.0, params.color[3]],
            );
        }
        if params.draw_player_names {
            draw_name(
                canvas,
                player.name,
                px,
                py,
                x + params.w * 0.5 >= params.vid_width * 0.5,
            );
        }
    }
}

#[allow(clippy::too_many_arguments)]
/// Projects teammates onto the screen and appends carrier/teammate indicators.
///
/// `mode == 1` shows only occluded teammates; `mode == 2` shows all eligible teammates. Any other
/// mode is a no-op. Eligible origins are tested at a head point 56 world units above
/// `teammate.origin`, must lie in front of the eye along `forward`, must be inside the supplied
/// view-projection clip volume, and must project within the viewport. Icons are
/// `18 * vid_height / 600` pixels and are clamped inside the viewport so the full box remains on
/// screen.
pub fn draw_teammates(
    canvas: &mut Canvas,
    mvp: Mat4,
    eye: Vec3,
    forward: Vec3,
    vid_width: f32,
    vid_height: f32,
    team_color: [f32; 4],
    teammates: &[TeammateMarker],
    mode: i32,
) {
    if mode != 1 && mode != 2 {
        return;
    }
    let pic_size = 18.0 * vid_height / 600.0;
    for teammate in teammates {
        if mode == 1 && !teammate.occluded {
            continue;
        }
        let head = teammate.origin + Vec3::new(0.0, 0.0, 56.0);
        if (head - eye).dot(forward) <= 0.0 {
            continue;
        }
        let clip = mvp.transform_point(head);
        if clip.w <= 0.0 {
            continue;
        }
        let ndc_x = clip.x / clip.w;
        let ndc_y = clip.y / clip.w;
        let sx = (ndc_x * 0.5 + 0.5) * vid_width;
        let sy = (1.0 - (ndc_y * 0.5 + 0.5)) * vid_height;
        if sx < 0.0 || sx > vid_width || sy < 0.0 || sy > vid_height {
            continue;
        }
        let max_x = (vid_width - pic_size).max(0.0);
        let max_y = (vid_height - pic_size).max(0.0);
        canvas.draw_pic(
            if teammate.is_carrier {
                "gfx/indicators/teamcarrier_indicator"
            } else {
                "gfx/indicators/teammate_indicator"
            },
            (sx - pic_size * 0.5).clamp(0.0, max_x),
            (sy - pic_size * 0.5).clamp(0.0, max_y),
            pic_size,
            pic_size,
            team_color,
        );
    }
}

fn ray_aabb(eye: Vec3, direction: Vec3, mins: Vec3, maxs: Vec3) -> Option<f32> {
    let mut near = 0.0_f32;
    let mut far = 2048.0_f32;
    for axis in 0..3 {
        let origin = eye[axis];
        let dir = direction[axis];
        if dir.abs() < f32::EPSILON {
            if origin < mins[axis] || origin > maxs[axis] {
                return None;
            }
            continue;
        }
        let t1 = (mins[axis] - origin) / dir;
        let t2 = (maxs[axis] - origin) / dir;
        near = near.max(t1.min(t2));
        far = far.min(t1.max(t2));
        if near > far {
            return None;
        }
    }
    Some(near)
}

/// Returns the closest alive candidate intersected by the forward ray and accepted by line of sight.
///
/// `forward` is normalized before use. Each candidate is tested against a fixed axis-aligned
/// box centred on `origin`: half-width/half-depth `16` and vertical range `-24..=40`. The
/// `line_of_sight` callback receives the eye and the first ray/box intersection point and must
/// return `true` for unobstructed candidates. The result is the candidate ID with the smallest
/// intersection distance; dead candidates and zero/degenerate forward vectors are ignored.
pub fn find_pointed_player<F>(
    eye: Vec3,
    forward: Vec3,
    candidates: &[PointedPlayer],
    line_of_sight: F,
) -> Option<i32>
where
    F: Fn(Vec3, Vec3) -> bool,
{
    let direction = forward.normalized();
    if direction == Vec3::ZERO {
        return None;
    }
    candidates
        .iter()
        .filter(|player| player.alive)
        .filter_map(|player| {
            let mins = player.origin + Vec3::new(-16.0, -16.0, -24.0);
            let maxs = player.origin + Vec3::new(16.0, 16.0, 40.0);
            let distance = ray_aabb(eye, direction, mins, maxs)?;
            let hit = eye + direction * distance;
            (line_of_sight)(eye, hit).then_some((distance, player.id))
        })
        .min_by(|a, b| a.0.total_cmp(&b.0))
        .map(|(_, id)| id)
}

#[cfg(test)]
mod tests {
    use super::*;
    use qf_content::hud::constants::TEAM_BETA;
    use qf_render::canvas::HudDrawCmd;

    fn near(a: f32, b: f32) {
        assert!((a - b).abs() < 1e-4, "{a} != {b}");
    }

    #[test]
    fn minimap_squares_xy_and_inverts_y() {
        let (mins, maxs) =
            square_minimap_bounds(Vec3::new(0.0, 0.0, -10.0), Vec3::new(100.0, 50.0, 90.0));
        assert_eq!(maxs.x - mins.x, maxs.y - mins.y);
        assert_eq!([mins.y, maxs.y], [-25.0, 75.0]);
        let project =
            |p| minimap_project(p, Vec3::ZERO, Vec3::new(100.0, 50.0, 100.0), 200.0, 100.0);
        near(project(Vec3::new(0.0, 0.0, 0.0)).x, 0.0);
        near(project(Vec3::new(0.0, 0.0, 0.0)).y, 75.0);
        near(project(Vec3::new(50.0, 25.0, 50.0)).x, 100.0);
        near(project(Vec3::new(50.0, 25.0, 50.0)).y, 50.0);
        near(project(Vec3::new(100.0, 50.0, 100.0)).x, 200.0);
        near(project(Vec3::new(100.0, 50.0, 100.0)).y, 25.0);
    }

    #[test]
    fn minimap_draws_team_and_self_markers() {
        let players = [MiniMapPlayer {
            origin: Vec3::new(50.0, 50.0, 50.0),
            team: TEAM_BETA,
            is_self: true,
            name: "^7Bob",
        }];
        let params = MiniMapParams {
            map_name: "test",
            world_mins: Vec3::ZERO,
            world_maxs: Vec3::splat(100.0),
            x: 10.0,
            y: 20.0,
            w: 100.0,
            h: 100.0,
            align: HudAlign::default(),
            color: [1.0; 4],
            vid_width: 800.0,
            vid_height: 600.0,
            font_family: "Warsow",
            draw_player_names: false,
            draw_item_names: false,
            players: &players,
            items: &[],
            icons: &[],
            team_colors: [[1.0, 0.0, 0.0, 1.0], [0.0, 0.0, 1.0, 1.0]],
            has_minimap_texture: true,
        };
        let mut canvas = Canvas::default();
        draw_minimap(&mut canvas, params);
        assert!(
            canvas
                .commands
                .iter()
                .any(|c| matches!(c, HudDrawCmd::Pic(p) if p.shader == "minimaps/test"))
        );
        assert!(
            canvas
                .commands
                .iter()
                .any(|c| matches!(c, HudDrawCmd::Pic(p) if p.shader == "gfx/2d/arrow_down"))
        );
        assert!(
            canvas
                .commands
                .iter()
                .any(|c| matches!(c, HudDrawCmd::Pic(p) if p.color == [0.0, 0.0, 1.0, 1.0]))
        );
    }

    #[test]
    fn teammates_project_in_front_and_select_indicators() {
        let aspect = 4.0 / 3.0;
        let mvp = Mat4::perspective_rh_reversed_z(
            qf_math::fov_y_from_x(90.0, aspect),
            aspect,
            1.0,
            4096.0,
        ) * Mat4::look_at_rh(Vec3::ZERO, Vec3::X, Vec3::Z);
        let teammates = [
            TeammateMarker {
                origin: Vec3::new(100.0, 0.0, -56.0),
                is_carrier: true,
                occluded: true,
            },
            TeammateMarker {
                origin: Vec3::new(-100.0, 0.0, -56.0),
                is_carrier: false,
                occluded: true,
            },
        ];
        let mut canvas = Canvas::default();
        draw_teammates(
            &mut canvas,
            mvp,
            Vec3::ZERO,
            Vec3::X,
            800.0,
            600.0,
            [1.0; 4],
            &teammates,
            2,
        );
        assert_eq!(canvas.commands.len(), 1);
        let HudDrawCmd::Pic(pic) = &canvas.commands[0] else {
            panic!()
        };
        assert_eq!(pic.shader, "gfx/indicators/teamcarrier_indicator");
        near(pic.x + pic.w * 0.5, 400.0);
        near(pic.y + pic.h * 0.5, 300.0);

        let filtered = [
            TeammateMarker {
                origin: Vec3::new(100.0, 0.0, -56.0),
                is_carrier: true,
                occluded: false,
            },
            TeammateMarker {
                origin: Vec3::new(100.0, 1.0, -56.0),
                is_carrier: false,
                occluded: true,
            },
        ];
        canvas.clear();
        draw_teammates(
            &mut canvas,
            mvp,
            Vec3::ZERO,
            Vec3::X,
            800.0,
            600.0,
            [1.0; 4],
            &filtered,
            1,
        );
        assert_eq!(canvas.commands.len(), 1);
        assert!(
            matches!(&canvas.commands[0], HudDrawCmd::Pic(p) if p.shader == "gfx/indicators/teammate_indicator")
        );
    }

    #[test]
    fn pointed_player_hits_closest_unobstructed_target() {
        let players = [
            PointedPlayer {
                id: 7,
                origin: Vec3::new(100.0, 0.0, 0.0),
                alive: true,
            },
            PointedPlayer {
                id: 8,
                origin: Vec3::new(300.0, 0.0, 0.0),
                alive: true,
            },
        ];
        assert_eq!(
            find_pointed_player(Vec3::ZERO, Vec3::X, &players, |_, hit| hit.x < 200.0),
            Some(7)
        );
        assert_eq!(
            find_pointed_player(Vec3::ZERO, Vec3::X, &players, |_, _| false),
            None
        );
    }
}
