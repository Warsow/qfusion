//! Pure HUD world-overlay helpers matching the legacy cgame drawing rules.

#![allow(dead_code)]

use qf_content::hud::constants::{TEAM_ALPHA, TEAM_BETA};
use qf_math::{Mat4, Vec3};

use qf_render::canvas::{Canvas, FontSpec, FontStyle, HAnchor, HudAlign, VAnchor};

#[derive(Clone, Copy, Debug)]
pub struct MiniMapPlayer<'a> {
    pub origin: Vec3,
    pub team: i32,
    pub is_self: bool,
    pub name: &'a str,
}

#[derive(Clone, Copy, Debug)]
pub struct MiniMapItem<'a> {
    pub origin: Vec3,
    pub icon: &'a str,
    pub short_name: &'a str,
}

#[derive(Clone, Copy, Debug)]
pub struct MiniMapIcon<'a> {
    pub origin: Vec3,
    pub shader: &'a str,
    pub size: f32,
    pub color: [f32; 4],
}

pub struct MiniMapParams<'a> {
    pub map_name: &'a str,
    pub world_mins: Vec3,
    pub world_maxs: Vec3,
    pub x: f32,
    pub y: f32,
    pub w: f32,
    pub h: f32,
    pub align: HudAlign,
    pub color: [f32; 4],
    pub vid_width: f32,
    pub vid_height: f32,
    pub font_family: &'a str,
    pub draw_player_names: bool,
    pub draw_item_names: bool,
    pub players: &'a [MiniMapPlayer<'a>],
    pub items: &'a [MiniMapItem<'a>],
    pub icons: &'a [MiniMapIcon<'a>],
    pub team_colors: [[f32; 4]; 2],
    pub has_minimap_texture: bool,
}

#[derive(Clone, Copy, Debug)]
pub struct TeammateMarker {
    pub origin: Vec3,
    pub is_carrier: bool,
    pub occluded: bool,
}

#[derive(Clone, Copy, Debug)]
pub struct PointedPlayer {
    pub id: i32,
    pub origin: Vec3,
    pub alive: bool,
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct MiniMapProjection {
    pub mins: Vec3,
    pub maxs: Vec3,
    pub x: f32,
    pub y: f32,
    pub z: f32,
}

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
