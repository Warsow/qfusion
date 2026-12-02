//! Consolidated client look and gameplay input state.
//!
//! [`crate::input::state::InputState`] is frame-local client state: it owns held physical keys, mouse grab and cursor
//! state, accumulated mouse motion, the camera angles, and pending weapon input.  Its
//! [`crate::input::state::InputState::step_frame_input`] method creates a [`qf_sim::movement::walk::WalkCommand`] for
//! simulation catch-up while preserving mouse/arrow look between simulation ticks.
//!
//! # Example
//!
//! ```
//! use qf_client::input::InputState;
//! use std::time::Duration;
//! use winit::event::ElementState;
//! use winit::keyboard::KeyCode;
//!
//! let mut state = InputState::new([0.0; 3], 3.0, 100.0);
//! state.update_physical_key(KeyCode::KeyW, ElementState::Pressed);
//! let command = state.step_frame_input(Duration::ZERO, 0, true, true);
//! assert_eq!(command.forward, 1.0);
//! ```

use std::collections::HashSet;
use std::time::Duration;

use qf_sim::movement::walk::WalkCommand;
use winit::event::ElementState;
use winit::keyboard::KeyCode;

use super::weapon::WeaponInput;

/// Mouse-count conversion to yaw/pitch degrees.
pub const DEGREES_PER_COUNT: f32 = 0.022;

/// Sensitivity adjustment made by `+`/`=` and `-`/`_`.
pub const SENSITIVITY_STEP: f32 = 0.5;

/// Lowest supported mouse-look sensitivity.
pub const MIN_SENSITIVITY: f32 = 0.5;

/// Default sensitivity used when construction callers do not provide another value.
pub const DEFAULT_SENSITIVITY: f32 = 3.0;

/// Maximum absolute pitch angle, in degrees.
pub const MAX_PITCH: f32 = 89.0;

/// Held keyboard and mouse state plus current look and camera settings.
#[derive(Debug)]
pub struct InputState {
    /// Current pitch, yaw, roll in degrees; mouse and arrow updates accumulate here.
    pub view_angles: [f32; 3],
    /// Physical Winit key codes currently held.
    pub pressed_keys: HashSet<KeyCode>,
    /// Whether the right mouse button is currently held.
    pub right_mouse_down: bool,
    /// Held fire and pending one-shot weapon selection/cycle state.
    pub weapon_input: WeaponInput,
    /// Positive mouse-look sensitivity multiplier.
    pub sensitivity: f32,
    /// Horizontal camera field of view in degrees.
    pub fov: f32,
    /// Whether mouse grab was successfully installed.
    pub mouse_grabbed: bool,
    /// Latest cursor position in screen coordinates.
    pub cursor: [f32; 2],
    /// Discard the next mouse-motion delta, used after grab changes.
    pub skip_next_motion: bool,
    /// Accumulated mouse motion `(x, y)` awaiting the next frame step.
    pub mouse_delta: [f64; 2],
}

impl InputState {
    /// Create input state with initial view angles, sensitivity, and horizontal FOV.
    ///
    /// All held keys, weapon input, mouse grab, cursor, and pending mouse motion start in the
    /// released/zero state.
    pub fn new(view_angles: [f32; 3], sensitivity: f32, fov: f32) -> Self {
        Self {
            view_angles,
            pressed_keys: HashSet::new(),
            right_mouse_down: false,
            weapon_input: WeaponInput::default(),
            sensitivity,
            fov,
            mouse_grabbed: false,
            cursor: [0.0; 2],
            skip_next_motion: false,
            mouse_delta: [0.0; 2],
        }
    }

    /// Insert or remove a physical key code from [`Self::pressed_keys`].
    pub fn update_physical_key(&mut self, code: KeyCode, element_state: ElementState) {
        if element_state == ElementState::Pressed {
            self.pressed_keys.insert(code);
        } else {
            self.pressed_keys.remove(&code);
        }
    }

    /// Return `-1`, `0`, or `1` for a positive/negative physical-key axis pair.
    ///
    /// The positive key contributes `1` and the negative key contributes `-1`.
    pub fn key_axis(&self, positive: KeyCode, negative: KeyCode) -> f32 {
        let positive = f32::from(self.pressed_keys.contains(&positive));
        let negative = f32::from(self.pressed_keys.contains(&negative));
        positive - negative
    }

    /// Return whether either left or right Alt is held.
    pub fn alt_held(&self) -> bool {
        self.pressed_keys.contains(&KeyCode::AltLeft)
            || self.pressed_keys.contains(&KeyCode::AltRight)
    }

    /// Return whether either left or right Shift is held.
    pub fn shift_held(&self) -> bool {
        self.pressed_keys.contains(&KeyCode::ShiftLeft)
            || self.pressed_keys.contains(&KeyCode::ShiftRight)
    }

    /// Return whether Tab is held and the scoreboard should be shown.
    pub fn scoreboard_held(&self) -> bool {
        self.pressed_keys.contains(&KeyCode::Tab)
    }

    /// Accumulate a Winit mouse-motion delta when mouse grab is active.
    ///
    /// Motion is ignored while ungrabbed or when [`Self::skip_next_motion`] is set.  The
    /// accumulated values are consumed by [`Self::step_frame_input`].
    pub fn on_mouse_motion(&mut self, delta: (f64, f64)) {
        if !self.mouse_grabbed {
            return;
        }
        if std::mem::take(&mut self.skip_next_motion) {
            return;
        }
        self.mouse_delta[0] += delta.0;
        self.mouse_delta[1] += delta.1;
    }

    /// Change grab state and reset gameplay-sensitive pending input.
    ///
    /// Releasing the grab clears weapon fire/selection/cycle and pending mouse motion.  Every
    /// grab-state change sets [`Self::skip_next_motion`] to the new grabbed value, avoiding
    /// large cursor jumps after the host acquires or releases grab.
    pub fn set_grab_state(&mut self, grabbed: bool) {
        self.mouse_grabbed = grabbed;
        if !grabbed {
            self.weapon_input.clear();
        }
        self.skip_next_motion = grabbed;
        self.mouse_delta = [0.0; 2];
    }

    /// Clear held gameplay keys, right mouse, weapon input, and mouse delta.
    pub fn clear_gameplay_inputs(&mut self) {
        self.pressed_keys.clear();
        self.right_mouse_down = false;
        self.weapon_input.clear();
        self.mouse_delta = [0.0; 2];
    }

    /// Clear gameplay inputs and release mouse grab after a window focus loss.
    pub fn on_focus_lost(&mut self) {
        self.clear_gameplay_inputs();
        self.set_grab_state(false);
    }

    /// Adjust sensitivity by `delta`, enforcing [`MIN_SENSITIVITY`] as the lower bound.
    ///
    /// The method returns the effective sensitivity.  There is no upper clamp.
    pub fn adjust_sensitivity(&mut self, delta: f32) -> f32 {
        self.sensitivity = (self.sensitivity + delta).max(MIN_SENSITIVITY);
        self.sensitivity
    }

    /// Produce one simulation [`WalkCommand`] and advance client view state for a frame.
    ///
    /// Arrow-key look uses 90 degrees per second; mouse look converts accumulated counts using
    /// [`DEGREES_PER_COUNT`], [`Self::sensitivity`], and the zoomed-FOV sensitivity scale while
    /// `zoom_time` is positive.  Pitch is clamped to [`MAX_PITCH`].  Walking vertical input is
    /// limited to Space/Crouch, while free-fly vertical input combines Space/C and R/F and is
    /// clamped to `-1..=1`.
    ///
    /// Forward/right movement is zero when `in_game` is false, and vertical movement is also
    /// zero in that mode.  Accumulated mouse motion is consumed on this call; held-key movement
    /// axes are recomputed from `pressed_keys` when the next call is made.
    ///
    /// `elapsed` should be the real elapsed frame duration.  `zoom_time` is positive during
    /// the zoom transition and uses the zoomed FOV ratio for mouse sensitivity.
    pub fn step_frame_input(
        &mut self,
        elapsed: Duration,
        zoom_time: i32,
        is_walking: bool,
        in_game: bool,
    ) -> WalkCommand {
        let look_speed = 90.0 * elapsed.as_secs_f32();
        let mut view_angles = self.view_angles;
        view_angles[0] += self.key_axis(KeyCode::ArrowUp, KeyCode::ArrowDown) * look_speed;
        view_angles[1] += self.key_axis(KeyCode::ArrowRight, KeyCode::ArrowLeft) * look_speed;

        let [dx, dy] = std::mem::take(&mut self.mouse_delta);
        let sensitivity_scale = if zoom_time > 0 {
            qf_render::camera::zoomed_fov(self.fov, qf_sim::movement::pmove::ZOOM_TIME) / self.fov
        } else {
            1.0
        };
        let degrees = DEGREES_PER_COUNT * self.sensitivity * sensitivity_scale;
        view_angles[1] -= dx as f32 * degrees;
        view_angles[0] = (view_angles[0] - dy as f32 * degrees).clamp(-MAX_PITCH, MAX_PITCH);

        let up = if is_walking {
            self.key_axis(KeyCode::Space, KeyCode::KeyC)
        } else {
            (self.key_axis(KeyCode::Space, KeyCode::KeyC)
                + self.key_axis(KeyCode::KeyR, KeyCode::KeyF))
            .clamp(-1.0, 1.0)
        };
        let command = WalkCommand {
            forward: if in_game {
                self.key_axis(KeyCode::KeyW, KeyCode::KeyS)
            } else {
                0.0
            },
            right: if in_game {
                self.key_axis(KeyCode::KeyD, KeyCode::KeyA)
            } else {
                0.0
            },
            up: if in_game { up } else { 0.0 },
            special: in_game && self.right_mouse_down,
            zoom: in_game && self.shift_held(),
            view_angles: qf_math::ViewAngles::from_array(view_angles),
        };
        self.view_angles = view_angles;
        command
    }

    /// Merge a simulation view with client look state after a simulation step.
    ///
    /// Explicit teleports or gametype respawns (`rewritten`) replace the client view with
    /// `sim_angles`; otherwise normal frame/tick catch-up keeps the client-owned view.
    pub fn sync_view_after_step(&mut self, sim_angles: [f32; 3], rewritten: bool) {
        self.view_angles = view_after_frame(self.view_angles, sim_angles, rewritten);
    }
}

/// The simulation only owns a view during ticks.  Client-owned mouse and arrow deltas survive
/// frames without ticks; teleports and gametype respawns explicitly rewrite the client view.
///
/// Returns `simulation` only when `rewritten` is true; otherwise it returns `client`.
pub fn view_after_frame(client: [f32; 3], simulation: [f32; 3], rewritten: bool) -> [f32; 3] {
    if rewritten { simulation } else { client }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn frame_view_delta_survives_frames_without_ticks() {
        let mut state = InputState::new([0.0, 10.0, 0.0], 3.0, 100.0);
        state.set_grab_state(true);
        for _ in 0..100 {
            state.on_mouse_motion((0.5, 0.0));
            let stale = [0.0, 10.0, 0.0];
            let command = state.step_frame_input(Duration::ZERO, 0, true, true);
            state.sync_view_after_step(stale, false);
            assert_eq!(command.view_angles.to_array()[1], state.view_angles[1]);
        }
        assert!((state.view_angles[1] - (10.0 - 99.0 * 0.033)).abs() < 0.001);
    }

    #[test]
    fn free_fly_vertical_axes_support_space_c_and_r_f() {
        let mut state = InputState::new([0.0; 3], 3.0, 100.0);
        state.pressed_keys.insert(KeyCode::Space);
        let command = state.step_frame_input(Duration::ZERO, 0, false, true);
        assert_eq!(command.up, 1.0);
        state.pressed_keys.clear();
        state.pressed_keys.insert(KeyCode::KeyC);
        let command = state.step_frame_input(Duration::ZERO, 0, false, true);
        assert_eq!(command.up, -1.0);
        state.pressed_keys.clear();
        state.pressed_keys.insert(KeyCode::KeyR);
        let command = state.step_frame_input(Duration::ZERO, 0, false, true);
        assert_eq!(command.up, 1.0);
        state.pressed_keys.clear();
        state.pressed_keys.insert(KeyCode::KeyF);
        let command = state.step_frame_input(Duration::ZERO, 0, false, true);
        assert_eq!(command.up, -1.0);
    }

    #[test]
    fn teleport_or_spawn_overrides_client_view() {
        let mut state = InputState::new([0.0, 1.0, 0.0], 3.0, 100.0);
        state.sync_view_after_step([0.0, 90.0, 0.0], true);
        assert_eq!(state.view_angles, [0.0, 90.0, 0.0]);
        assert_eq!(
            view_after_frame([0.0, 1.0, 0.0], [0.0, 90.0, 0.0], true),
            [0.0, 90.0, 0.0]
        );
    }

    #[test]
    fn grab_loss_clears_input_and_focus_loss_resets_state() {
        let mut state = InputState::new([0.0; 3], 3.0, 100.0);
        state.set_grab_state(true);
        state.weapon_input.set_fire(true);
        state.right_mouse_down = true;
        state.set_grab_state(false);
        assert!(!state.weapon_input.take().fire);
        assert!(!state.mouse_grabbed);
        state.on_focus_lost();
        assert!(state.pressed_keys.is_empty());
        assert!(!state.right_mouse_down);
    }

    #[test]
    fn partial_zoom_time_uses_full_zoom_sensitivity_scale() {
        let mut state = InputState::new([0.0; 3], 3.0, 100.0);
        state.mouse_delta = [1.0, 0.0];
        let command = state.step_frame_input(Duration::ZERO, 1, true, true);
        let scale = qf_render::camera::zoomed_fov(state.fov, qf_sim::movement::pmove::ZOOM_TIME)
            / state.fov;
        let expected_delta = -DEGREES_PER_COUNT * state.sensitivity * scale;
        assert!((command.view_angles.to_array()[1] - expected_delta).abs() < 0.0001);
    }
    #[test]
    fn sensitivity_and_movement_axes_match_main() {
        let mut state = InputState::new([0.0; 3], 3.0, 100.0);
        state.pressed_keys.insert(KeyCode::KeyW);
        state.pressed_keys.insert(KeyCode::KeyA);
        let command = state.step_frame_input(Duration::from_millis(10), 0, true, true);
        assert_eq!(command.forward, 1.0);
        assert_eq!(command.right, -1.0);
        assert_eq!(state.adjust_sensitivity(-5.0), MIN_SENSITIVITY);
    }
}
