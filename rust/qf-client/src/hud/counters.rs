//! Frame-derived HUD counters and the movement-recording indicator.
//!
//! These elements are presentation-only. [`crate::hud::counters::HudState`] carries the local velocity and the elapsed
//! seconds for one frame, while the counters apply refresh or averaging windows before updating
//! their displayed text. UPS is the horizontal speed in units per second, FPS is an average over
//! a half-second window, and recording state is a short-lived status display.
//!
//! Layout anchoring and all on-screen sizes use logical-pixel layout data multiplied by the
//! [`qf_render::canvas::Screen`] DPI scale. Counter text and rect positions are therefore top-left
//! coordinates in the current viewport, not simulation or world coordinates.
use std::fmt::Write;

use qf_math::Vec3;
use qf_render::canvas::{Canvas, Rect, Screen, text_size};

use crate::hud::layout::{self, ElementLayout, HudLayout};
#[derive(Clone, Debug, Default, PartialEq)]
/// One frame of client data used to advance fallback HUD counters.
pub struct HudState {
    /// Local velocity in world units per second; counters use only the horizontal components.
    pub velocity: Vec3,
    /// Elapsed frame time in seconds.
    pub frame_seconds: f32,
}

/// Horizontal speed in units per second, as the legacy `viewState->xyspeed`
/// (`source/client/cgame/cg_view.cpp`) used by `cg_showSpeed`.
///
/// This is the Euclidean length of the velocity's horizontal `x` and `y` components. The vertical
/// `z` component is ignored.
///
/// # Examples
///
/// ```rust
/// use qf_client::hud::counters::horizontal_speed;
/// use qf_math::Vec3;
///
/// assert_eq!(horizontal_speed(Vec3::new(3.0, 4.0, 100.0)), 5.0);
/// ```
pub fn horizontal_speed(velocity: Vec3) -> f32 {
    velocity.length_xy()
}

/// Interface implemented by frame-driven fallback HUD elements.
pub trait HudElement {
    /// Advances transient state using elapsed frame data.
    fn update(&mut self, state: &HudState);
    /// Appends this element's rectangles and text to `canvas` in screen pixels.
    fn draw(&self, screen: &Screen, canvas: &mut Canvas);
}

/// Units-per-second counter. The shown number refreshes at a fixed rate so it is
/// readable, and its text buffer is reused.
///
/// The counter displays horizontal velocity, excluding the vertical component. Layout anchoring
/// comes from [`HudLayout`] and can be disabled or moved by a valid element layout.
pub struct UpsCounter {
    layout: ElementLayout,
    shown: u32,
    since_refresh: f32,
    text: String,
}

impl UpsCounter {
    /// Applies an element layout, including enabled state, anchor, scale, and color.
    pub fn set_layout(&mut self, layout: ElementLayout) {
        self.layout = layout;
    }

    /// Minimum elapsed presentation time between UPS refreshes, in seconds.
    pub const REFRESH_SECONDS: f32 = 0.1;
    const PIXEL: f32 = 3.0;

    /// Creates an enabled-by-default counter with the built-in UPS layout.
    pub fn new() -> Self {
        Self {
            layout: HudLayout::default_for(layout::UPS),
            shown: 0,
            since_refresh: Self::REFRESH_SECONDS,
            text: String::with_capacity(8),
        }
    }

    /// Returns the most recently refreshed rounded horizontal speed.
    pub fn shown(&self) -> u32 {
        self.shown
    }
}

impl Default for UpsCounter {
    fn default() -> Self {
        Self::new()
    }
}

impl HudElement for UpsCounter {
    fn update(&mut self, state: &HudState) {
        self.since_refresh += state.frame_seconds;
        if self.since_refresh < Self::REFRESH_SECONDS {
            return;
        }
        self.since_refresh = 0.0;
        self.shown = horizontal_speed(state.velocity).round() as u32;
        self.text.clear();
        let _ = write!(self.text, "{}", self.shown);
    }

    fn draw(&self, screen: &Screen, canvas: &mut Canvas) {
        if !self.layout.enabled {
            return;
        }
        let pixel = Self::PIXEL * self.layout.scale * screen.scale;
        let number = text_size(self.text.chars().count(), pixel);
        let label = text_size(3, pixel * 0.5);
        let gap = pixel;
        let size = [number[0].max(label[0]), number[1] + gap + label[1]];
        let [x, y] = self.layout.anchor.place(screen, size);
        let white = [1.0, 1.0, 1.0, 1.0];
        canvas.shadowed_text(
            &self.text,
            [x + (size[0] - number[0]) * 0.5, y],
            pixel,
            white,
        );
        canvas.shadowed_text(
            "UPS",
            [x + (size[0] - label[0]) * 0.5, y + number[1] + gap],
            pixel * 0.5,
            [0.8, 0.8, 0.8, 1.0],
        );
    }
}

/// Frames-per-second counter in the top-right corner. The shown value is the average over
/// [`FpsCounter::WINDOW_SECONDS`] so it stays readable, drawn like [`UpsCounter`].
pub struct FpsCounter {
    layout: ElementLayout,
    shown: u32,
    frames: u32,
    elapsed: f32,
    text: String,
}

impl FpsCounter {
    /// Applies an element layout, including enabled state, anchor, scale, and color.
    pub fn set_layout(&mut self, layout: ElementLayout) {
        self.layout = layout;
    }

    /// Length of the elapsed-frame averaging window, in seconds.
    pub const WINDOW_SECONDS: f32 = 0.5;
    const PIXEL: f32 = 3.0;

    /// Creates an FPS counter with the built-in top-right layout and a starting value of `0`.
    pub fn new() -> Self {
        Self {
            layout: HudLayout::default_for(layout::FPS),
            shown: 0,
            frames: 0,
            elapsed: 0.0,
            text: String::from("0"),
        }
    }

    /// Returns the most recent rounded frame rate computed for the averaging window.
    pub fn shown(&self) -> u32 {
        self.shown
    }
}

impl Default for FpsCounter {
    fn default() -> Self {
        Self::new()
    }
}

impl HudElement for FpsCounter {
    fn update(&mut self, state: &HudState) {
        if state.frame_seconds <= 0.0 || state.frame_seconds.is_nan() {
            return;
        }
        self.frames += 1;
        self.elapsed += state.frame_seconds;
        if self.elapsed < Self::WINDOW_SECONDS {
            return;
        }
        self.shown = (self.frames as f32 / self.elapsed).round() as u32;
        self.frames = 0;
        self.elapsed = 0.0;
        self.text.clear();
        let _ = write!(self.text, "{}", self.shown);
    }

    fn draw(&self, screen: &Screen, canvas: &mut Canvas) {
        if !self.layout.enabled {
            return;
        }
        let pixel = Self::PIXEL * self.layout.scale * screen.scale;
        let number = text_size(self.text.chars().count(), pixel);
        let label = text_size(3, pixel * 0.5);
        let gap = pixel;
        let size = [number[0].max(label[0]), number[1] + gap + label[1]];
        let [x, y] = self.layout.anchor.place(screen, size);
        canvas.shadowed_text(
            &self.text,
            [x + (size[0] - number[0]) * 0.5, y],
            pixel,
            [1.0, 1.0, 1.0, 1.0],
        );
        canvas.shadowed_text(
            "FPS",
            [x + (size[0] - label[0]) * 0.5, y + number[1] + gap],
            pixel * 0.5,
            [0.8, 0.8, 0.8, 1.0],
        );
    }
}

/// What the recording indicator currently shows.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum RecordStatus {
    /// No recording is active and no status message is visible.
    Idle,
    /// Movement recording is active and `ticks` is the current captured tick count.
    Recording {
        /// Number of movement-recording ticks captured so far.
        ticks: usize,
    },
    /// A status message (for example "REC SAVED") shown for a few seconds.
    Message(&'static str),
}

/// Movement-recording indicator in the top-left corner: a red dot with the tick count while
/// recording, then a short status message when a recording is saved or refused.
pub struct RecordIndicator {
    layout: ElementLayout,
    status: RecordStatus,
    message_left: f32,
    text: String,
}

impl RecordIndicator {
    /// Applies an element layout, including enabled state, anchor, scale, and color.
    pub fn set_layout(&mut self, layout: ElementLayout) {
        self.layout = layout;
    }

    /// Number of seconds a status message remains visible after [`Self::show_message`].
    pub const MESSAGE_SECONDS: f32 = 4.0;
    const PIXEL: f32 = 3.0;

    /// Creates an idle indicator with the built-in top-left layout.
    pub fn new() -> Self {
        Self {
            layout: HudLayout::default_for(layout::RECORD),
            status: RecordStatus::Idle,
            message_left: 0.0,
            text: String::with_capacity(16),
        }
    }

    /// Returns the indicator's current idle, recording, or timed-message state.
    pub fn status(&self) -> RecordStatus {
        self.status
    }

    /// Replaces the status with active recording text and the supplied tick count.
    ///
    /// Drawing renders `REC {ticks}` beside a red square. Recording is not started or stopped
    /// by this method; it only updates presentation state.
    pub fn set_recording(&mut self, ticks: usize) {
        self.status = RecordStatus::Recording { ticks };
        self.text.clear();
        let _ = write!(self.text, "REC {ticks}");
    }

    /// Shows a static status message for [`Self::MESSAGE_SECONDS`].
    ///
    /// The message is borrowed from a `'static` string and is copied into the indicator's text
    /// buffer. It returns to [`RecordStatus::Idle`] after elapsed presentation time expires.
    pub fn show_message(&mut self, message: &'static str) {
        self.status = RecordStatus::Message(message);
        self.message_left = Self::MESSAGE_SECONDS;
        self.text.clear();
        self.text.push_str(message);
    }
}

impl Default for RecordIndicator {
    fn default() -> Self {
        Self::new()
    }
}

impl HudElement for RecordIndicator {
    fn update(&mut self, state: &HudState) {
        if let RecordStatus::Message(_) = self.status {
            self.message_left -= state.frame_seconds;
            if self.message_left <= 0.0 {
                self.status = RecordStatus::Idle;
                self.text.clear();
            }
        }
    }

    fn draw(&self, screen: &Screen, canvas: &mut Canvas) {
        if !self.layout.enabled {
            return;
        }
        let pixel = Self::PIXEL * self.layout.scale * screen.scale;
        let (dot, color) = match self.status {
            RecordStatus::Idle => return,
            RecordStatus::Recording { .. } => (true, [1.0, 0.2, 0.2, 1.0]),
            RecordStatus::Message(_) => (false, [1.0, 1.0, 1.0, 1.0]),
        };
        let text = text_size(self.text.chars().count(), pixel);
        let dot_size = if dot { text[1] + pixel * 2.0 } else { 0.0 };
        let [x, y] = self
            .layout
            .anchor
            .place(screen, [dot_size + text[0], text[1]]);
        if dot {
            canvas.rects.push(Rect {
                x,
                y,
                w: text[1],
                h: text[1],
                color,
            });
        }
        canvas.shadowed_text(&self.text, [x + dot_size, y], pixel, color);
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

    fn frame(seconds: f32) -> HudState {
        HudState {
            frame_seconds: seconds,
            ..HudState::default()
        }
    }

    #[test]
    fn fps_averages_over_window_and_rounds() {
        let mut fps = FpsCounter::new();
        // 60 Hz frames: 0.5 s window is not complete until 30 frames have passed.
        for _ in 0..29 {
            fps.update(&frame(1.0 / 60.0));
        }
        assert_eq!(fps.shown(), 0, "not refreshed before the window ends");
        fps.update(&frame(1.0 / 60.0));
        assert_eq!(fps.shown(), 60);
        // Uneven frame times average to 4 frames in 0.5 s = 8 fps.
        for s in [0.1, 0.2, 0.1, 0.1] {
            fps.update(&frame(s));
        }
        assert_eq!(fps.shown(), 8);
        // Zero or negative frame times are ignored.
        fps.update(&frame(0.0));
        fps.update(&frame(-1.0));
        assert_eq!(fps.shown(), 8);
    }

    #[test]
    fn fps_draws_top_right_without_overlapping_record_indicator() {
        let mut fps = FpsCounter::new();
        fps.update(&frame(1.0));
        let mut rec = RecordIndicator::new();
        rec.set_recording(12345);
        for screen in [
            SCREEN,
            Screen {
                width: 1920.0,
                height: 1080.0,
                scale: 2.0,
            },
        ] {
            let (mut a, mut b) = (Canvas::default(), Canvas::default());
            fps.draw(&screen, &mut a);
            rec.draw(&screen, &mut b);
            let max_x = a.rects.iter().map(|r| r.x + r.w).fold(0.0, f32::max);
            let min_x = a.rects.iter().map(|r| r.x).fold(f32::MAX, f32::min);
            let min_y = a.rects.iter().map(|r| r.y).fold(f32::MAX, f32::min);
            assert!(max_x <= screen.width, "inside the screen");
            assert!(
                max_x > screen.width - 24.0 * screen.scale,
                "hugs the right edge"
            );
            assert!(min_y >= 0.0 && min_y < 24.0 * screen.scale, "at the top");
            let rec_max_x = b.rects.iter().map(|r| r.x + r.w).fold(0.0, f32::max);
            assert!(rec_max_x < min_x, "clear of the top-left indicator");
        }
    }

    #[test]
    fn speed_is_horizontal_only() {
        assert_eq!(horizontal_speed(Vec3::new(3.0, 4.0, 1000.0)), 5.0);
        assert_eq!(horizontal_speed(Vec3::new(0.0, 0.0, -500.0)), 0.0);
    }

    #[test]
    fn text_size_counts_spacing() {
        assert_eq!(text_size(0, 2.0), [0.0, 14.0]);
        assert_eq!(text_size(3, 2.0), [34.0, 14.0]);
    }

    #[test]
    fn counter_refreshes_at_fixed_rate_with_rounding() {
        let mut ups = UpsCounter::new();
        let state = |speed: f32, dt: f32| HudState {
            velocity: Vec3::new(speed, 0.0, 0.0),
            frame_seconds: dt,
        };
        ups.update(&state(320.4, 0.001));
        assert_eq!(ups.shown(), 320);
        ups.update(&state(500.0, 0.05));
        assert_eq!(ups.shown(), 320, "not refreshed before the interval");
        ups.update(&state(500.6, 0.06));
        assert_eq!(ups.shown(), 501);
    }

    #[test]
    fn counter_draws_centered_near_bottom() {
        let mut ups = UpsCounter::new();
        ups.update(&HudState {
            velocity: Vec3::new(320.0, 0.0, 0.0),
            frame_seconds: 1.0,
        });
        let mut canvas = Canvas::default();
        ups.draw(&SCREEN, &mut canvas);
        assert!(!canvas.rects.is_empty());
        let min_x = canvas.rects.iter().map(|r| r.x).fold(f32::MAX, f32::min);
        let max_x = canvas.rects.iter().map(|r| r.x + r.w).fold(0.0, f32::max);
        assert!(((min_x + max_x) * 0.5 - 500.0).abs() < 4.0, "centered");
        let max_y = canvas.rects.iter().map(|r| r.y + r.h).fold(0.0, f32::max);
        assert!(max_y < 600.0 && max_y > 500.0, "bottom area, got {max_y}");
    }

    #[test]
    fn indicator_is_hidden_until_recording() {
        let mut rec = RecordIndicator::new();
        let mut canvas = Canvas::default();
        rec.draw(&SCREEN, &mut canvas);
        assert!(canvas.rects.is_empty());
        rec.set_recording(42);
        assert_eq!(rec.status(), RecordStatus::Recording { ticks: 42 });
        rec.draw(&SCREEN, &mut canvas);
        assert!(!canvas.rects.is_empty());
        assert!(
            canvas.rects.iter().all(|r| r.x < 200.0 && r.y < 100.0),
            "top-left"
        );
    }

    #[test]
    fn status_message_expires() {
        let mut rec = RecordIndicator::new();
        rec.show_message("REC SAVED");
        let tick = |dt| HudState {
            velocity: Vec3::ZERO,
            frame_seconds: dt,
        };
        rec.update(&tick(1.0));
        assert_eq!(rec.status(), RecordStatus::Message("REC SAVED"));
        rec.update(&tick(RecordIndicator::MESSAGE_SECONDS));
        assert_eq!(rec.status(), RecordStatus::Idle);
    }

    #[test]
    fn status_message_letters_all_have_glyphs() {
        for word in ["REC SAVED", "REC FAILED", "REC NEED WALK", "REC STOPPED"] {
            for ch in word.chars().filter(|c| *c != ' ') {
                assert!(qf_render::canvas::glyph(ch).is_some(), "missing glyph {ch}");
            }
        }
    }
}
