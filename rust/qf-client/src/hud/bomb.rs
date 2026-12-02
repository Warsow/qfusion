//! Legacy fallback drawing for Bomb and Defuse match presentation.
//!
//! This module converts [`crate::session::BombHud`] snapshot fields into top-centre match text, a progress bar,
//! and bottom-left health/armor text. It is used only when no scripted regular HUD program is
//! available.
//!
//! On-screen positions use logical bomb-HUD offsets multiplied by
//! [`qf_render::canvas::Screen::scale`], and text/rectangles are appended to the supplied canvas.

use crate::session::BombHud;
use qf_render::canvas::{Anchor, Canvas, HAnchor, Rect, Screen, VAnchor, text_size};

fn warmup_status_text(hud: &BombHud) -> &'static str {
    if hud.spectating {
        "SPECTATING - PRESS ESC TO JOIN"
    } else if hud.ready {
        "READY - WAITING FOR MATCH"
    } else {
        "WARMUP - PRESS ESC -> READY"
    }
}

/// Appends the fallback Bomb and Defuse HUD for the current `hud` snapshot.
///
/// The score and match state are centred near the top, warmup uses a status prompt instead of
/// clock/role text, and armed/defused/exploded bomb text uses state-specific warning or success
/// colours. Positive [`crate::session::BombHud::progress`] appends a 200-pixel-wide progress bar with a clamped
/// fill from `0.0` to `1.0`. The postmatch winner and spectator mode are reflected directly, and
/// alive non-spectators receive bottom-left health/armor text; dead players receive `DEAD`.
///
/// All vertical top offsets and the 200-pixel progress width are multiplied by
/// [`qf_render::canvas::Screen::scale`]. The bottom-left vitals anchor is 16 logical pixels from
/// the left and bottom edges.
pub fn draw_bomb_hud(hud: &BombHud, screen: &Screen, canvas: &mut Canvas) {
    let pixel = 2.0 * screen.scale;
    let white = [1.0, 1.0, 1.0, 1.0];
    let centered = |canvas: &mut Canvas, text: &str, y: f32, scale: f32, color| {
        let anchor = Anchor {
            horizontal: HAnchor::Center,
            vertical: VAnchor::Top,
            margin: [0.0, 0.0],
        };
        let size = text_size(text.chars().count(), pixel * scale);
        let [x, _] = anchor.place(screen, size);
        canvas.shadowed_text(text, [x, y * screen.scale], pixel * scale, color);
    };
    centered(
        canvas,
        &format!("ALPHA {} - {} BETA", hud.score[0], hud.score[1]),
        8.0,
        1.0,
        white,
    );
    centered(canvas, &hud.state_text(), 28.0, 1.0, white);
    if hud.match_state == "warmup" {
        centered(
            canvas,
            warmup_status_text(hud),
            48.0,
            1.0,
            [1.0, 0.9, 0.3, 1.0],
        );
    } else {
        centered(canvas, &hud.clock_text(), 48.0, 2.0, white);
        if !hud.spectating {
            centered(canvas, hud.role_text(), 80.0, 1.0, [0.8, 0.8, 0.8, 1.0]);
        }
    }
    if let Some(text) = hud.bomb_text() {
        let color = match hud.bomb.as_str() {
            "armed" | "exploded" => [1.0, 0.3, 0.2, 1.0],
            "defused" => [0.3, 1.0, 0.4, 1.0],
            _ => [1.0, 0.9, 0.3, 1.0],
        };
        centered(canvas, &text, 100.0, 1.0, color);
    }
    if hud.progress > 0.0 {
        let width = 200.0 * screen.scale;
        let height = 8.0 * screen.scale;
        let x = (screen.width - width) * 0.5;
        let y = 124.0 * screen.scale;
        canvas.rects.push(Rect {
            x,
            y,
            w: width,
            h: height,
            color: [0.0, 0.0, 0.0, 0.6],
        });
        canvas.rects.push(Rect {
            x,
            y,
            w: width * hud.progress.clamp(0.0, 1.0),
            h: height,
            color: [1.0, 0.9, 0.3, 0.9],
        });
    }
    if hud.winner >= 0 && hud.match_state == "postmatch" {
        let name = if hud.winner == 0 { "ALPHA" } else { "BETA" };
        centered(canvas, &format!("{name} WINS"), 150.0, 2.0, white);
    }
    if hud.spectating {
        return;
    }
    let status = if hud.alive {
        format!("HP {}  AR {}", hud.health, hud.armor)
    } else {
        "DEAD".into()
    };
    let anchor = Anchor {
        horizontal: HAnchor::Left,
        vertical: VAnchor::Bottom,
        margin: [16.0, 16.0],
    };
    let size = text_size(status.chars().count(), pixel * 2.0);
    let health_color = if hud.health <= 25 {
        [1.0, 0.3, 0.2, 1.0]
    } else {
        white
    };
    canvas.shadowed_text(
        &status,
        anchor.place(screen, size),
        pixel * 2.0,
        health_color,
    );
}

#[cfg(test)]
mod tests {
    use super::*;

    const SCREEN: Screen = Screen {
        width: 1280.0,
        height: 720.0,
        scale: 1.0,
    };

    fn draw(state: &BombHud) -> Canvas {
        let mut canvas = Canvas::default();
        draw_bomb_hud(state, &SCREEN, &mut canvas);
        canvas
    }

    #[test]
    fn warmup_spectator_status_replaces_clock_role_and_dead_vitals() {
        let state = BombHud {
            match_state: "warmup".into(),
            spectating: true,
            alive: false,
            ready: false,
            ..BombHud::default()
        };
        assert_eq!(warmup_status_text(&state), "SPECTATING - PRESS ESC TO JOIN");
        let canvas = draw(&state);
        for command in &canvas.commands {
            if let qf_render::canvas::HudDrawCmd::Text(text) = command {
                assert!(!text.text.contains("ATTACK"));
                assert!(!text.text.contains("DEFEND"));
                assert!(!text.text.contains("DEAD"));
                assert!(!text.text.contains("0:00"));
            }
        }
    }

    #[test]
    fn active_armed_and_dead_states_draw_rects() {
        for hud in [
            BombHud {
                alive: true,
                bomb: "planting".into(),
                progress: 0.4,
                ..BombHud::default()
            },
            BombHud {
                alive: true,
                bomb: "armed".into(),
                progress: 0.8,
                ..BombHud::default()
            },
            BombHud {
                alive: false,
                bomb: "exploded".into(),
                ..BombHud::default()
            },
        ] {
            let canvas = draw(&hud);
            assert!(!canvas.rects.is_empty());
            assert!(canvas.rects.iter().all(|r| r.x >= 0.0 && r.y >= 0.0));
        }
    }
}
