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

use crate::command::InputContext;

use super::weapon::WeaponInput;

/// Mouse-count conversion to yaw/pitch degrees.
pub const DEGREES_PER_COUNT: f32 = 0.022;

/// Sensitivity adjustment made by `+`/`=` and `-`/`_`.
pub const SENSITIVITY_STEP: f32 = 0.5;

/// Lowest supported mouse-look sensitivity.
pub const MIN_SENSITIVITY: f32 = 0.5;

/// Default sensitivity used when construction callers do not provide another value.
pub const DEFAULT_SENSITIVITY: f32 = 3.0;

/// Maximum elapsed frame time applied to held-arrow look.
pub const MAX_ARROW_LOOK_ELAPSED_MILLIS: u64 = 64;

/// Maximum held-arrow look elapsed time, in seconds.
pub const MAX_ARROW_LOOK_ELAPSED_SECONDS: f32 = MAX_ARROW_LOOK_ELAPSED_MILLIS as f32 / 1000.0;

/// Maximum post-stall arrow-look elapsed duration.
pub const MAX_ARROW_LOOK_ELAPSED: Duration = Duration::from_millis(64);

/// Alias for the maximum post-stall arrow-look interval in seconds.
pub const MAX_POST_STALL_ARROW_LOOK_SECONDS: f32 = 0.064;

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
    pending_jump_edge: bool,
    pending_special_edge: bool,
    observed_jump_held: bool,
    observed_special_held: bool,
    input_context: InputContext,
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
            pending_jump_edge: false,
            pending_special_edge: false,
            observed_jump_held: false,
            observed_special_held: false,
            input_context: InputContext::Game,
        }
    }

    /// Insert or remove a physical key code and retain only one fresh tap edge per press.
    ///
    /// Repeated Winit `Pressed` events are ignored once the code is already held. Releasing a
    /// tapped key preserves its one-shot edge until the session owner explicitly commits it;
    /// subsequent catch-up ticks use the actual held state instead.
    pub fn update_physical_key(&mut self, code: KeyCode, element_state: ElementState) {
        if self.input_context != InputContext::Game {
            if element_state == ElementState::Released {
                self.pressed_keys.remove(&code);
            }
            self.sync_tap_edges();
            return;
        }

        if element_state == ElementState::Pressed {
            let newly_pressed = self.pressed_keys.insert(code);
            if newly_pressed && code == KeyCode::Space {
                self.pending_jump_edge = true;
            }
        } else {
            self.pressed_keys.remove(&code);
        }
        self.sync_tap_edges();
    }
    fn sync_tap_edges(&mut self) {
        let jump_held = self.pressed_keys.contains(&KeyCode::Space);
        if jump_held && !self.observed_jump_held {
            self.pending_jump_edge = true;
        }
        self.observed_jump_held = jump_held;

        if self.right_mouse_down && !self.observed_special_held {
            self.pending_special_edge = true;
        }
        self.observed_special_held = self.right_mouse_down;
    }

    /// Set the physical right-mouse/special held state and latch one fresh tap edge.
    pub fn set_special_held(&mut self, held: bool) {
        if self.input_context != InputContext::Game {
            self.right_mouse_down = false;
            self.pending_special_edge = false;
            self.observed_special_held = false;
            return;
        }
        self.right_mouse_down = held;
        self.sync_tap_edges();
    }

    /// Non-consumingly peek whether a fresh jump tap should be released once.
    pub fn peek_jump_edge(&mut self) -> bool {
        self.sync_tap_edges();
        self.pending_jump_edge
    }

    /// Non-consumingly peek whether a fresh special/dash tap should be released once.
    pub fn peek_special_edge(&mut self) -> bool {
        self.sync_tap_edges();
        self.pending_special_edge
    }

    /// Peek both fresh tap edges without consuming either one.
    pub fn peek_action_edges(&mut self) -> (bool, bool) {
        self.sync_tap_edges();
        (self.pending_jump_edge, self.pending_special_edge)
    }

    /// Commit a jump tap only after the later session owner accepts the command.
    pub fn commit_jump_edge(&mut self) {
        self.pending_jump_edge = false;
    }

    /// Commit a special/dash tap only after the later session owner accepts the command.
    pub fn commit_special_edge(&mut self) {
        self.pending_special_edge = false;
    }

    /// Commit either accepted fresh tap edge after an accepted command handoff.
    pub fn commit_action_edges(&mut self, jump: bool, special: bool) {
        if jump {
            self.pending_jump_edge = false;
        }
        if special {
            self.pending_special_edge = false;
        }
    }

    /// Clear both retained tap edges without changing actual held state.
    pub fn clear_tap_edges(&mut self) {
        self.pending_jump_edge = false;
        self.pending_special_edge = false;
    }

    pub fn peek_jump_tap_edge(&mut self) -> bool {
        self.peek_jump_edge()
    }
    pub fn commit_jump_tap_edge(&mut self) {
        self.commit_jump_edge();
    }
    pub fn take_jump_tap_edge(&mut self) -> bool {
        self.take_jump_edge()
    }
    pub fn peek_special_tap_edge(&mut self) -> bool {
        self.peek_special_edge()
    }
    pub fn commit_special_tap_edge(&mut self) {
        self.commit_special_edge();
    }
    pub fn take_special_tap_edge(&mut self) -> bool {
        self.take_special_edge()
    }
    pub fn commit_accepted_jump_edge(&mut self) {
        self.commit_jump_edge();
    }
    pub fn commit_accepted_special_edge(&mut self) {
        self.commit_special_edge();
    }
    /// Commit both fresh edges after a successful command handoff.
    pub fn commit_accepted_action_edges(&mut self, jump: bool, special: bool) {
        self.commit_action_edges(jump, special);
    }

    /// Consume and return a retained jump tap edge explicitly.
    pub fn take_jump_tap(&mut self) -> bool {
        self.take_jump_edge()
    }

    /// Consume and return a retained special/dash tap edge explicitly.
    pub fn take_special_tap(&mut self) -> bool {
        self.take_special_edge()
    }
    /// Consume and return a jump tap edge explicitly.
    pub fn take_jump_edge(&mut self) -> bool {
        self.sync_tap_edges();
        std::mem::take(&mut self.pending_jump_edge)
    }

    /// Consume and return a special/dash tap edge explicitly.
    pub fn take_special_edge(&mut self) -> bool {
        self.sync_tap_edges();
        std::mem::take(&mut self.pending_special_edge)
    }

    /// Return the current jump edge without consumption.
    pub fn jump_edge_pending(&self) -> bool {
        self.pending_jump_edge
    }

    /// Return the current special/dash edge without consumption.
    pub fn special_edge_pending(&self) -> bool {
        self.pending_special_edge
    }

    /// Short aliases for explicit jump-edge peek/commit.
    pub fn peek_jump_tap(&mut self) -> bool {
        self.peek_jump_edge()
    }
    pub fn commit_jump_tap(&mut self) {
        self.commit_jump_edge();
    }
    pub fn consume_jump_edge(&mut self) -> bool {
        self.take_jump_edge()
    }

    /// Short aliases for explicit special-edge peek/commit.
    pub fn peek_special_tap(&mut self) -> bool {
        self.peek_special_edge()
    }
    pub fn commit_special_tap(&mut self) {
        self.commit_special_edge();
    }
    pub fn consume_special_edge(&mut self) -> bool {
        self.take_special_edge()
    }

    /// Alternate plain-name aliases for owner-side edge coordination.
    pub fn peek_jump(&mut self) -> bool {
        self.peek_jump_edge()
    }
    pub fn commit_jump(&mut self) {
        self.commit_jump_edge()
    }
    pub fn peek_special(&mut self) -> bool {
        self.peek_special_edge()
    }
    pub fn commit_special(&mut self) {
        self.commit_special_edge()
    }

    /// Set the active input context and fully neutralize gameplay state on UI/editor transitions.
    pub fn set_input_context(&mut self, context: InputContext) {
        if context != InputContext::Game || self.input_context != context {
            self.clear_gameplay_inputs();
        }
        self.input_context = context;
    }

    /// Enable or disable gameplay input for UI modes.
    pub fn set_gameplay_context(&mut self, enabled: bool) {
        if enabled {
            self.set_input_context(InputContext::Game);
        } else {
            self.set_input_context(InputContext::Menu);
        }
    }

    /// Fully clear gameplay input when entering a menu.
    pub fn on_menu_transition(&mut self) {
        self.set_input_context(InputContext::Menu);
    }

    /// Fully clear gameplay input when entering the HUD editor or console.
    pub fn on_editor_transition(&mut self) {
        self.set_input_context(InputContext::HudEditor);
    }

    /// Fully clear gameplay input for a UI-active transition.
    pub fn on_ui_transition(&mut self, ui_active: bool) {
        if ui_active {
            self.on_menu_transition();
        } else {
            self.set_input_context(InputContext::Game);
        }
    }

    /// Fully clear gameplay input when entering a generation/respawn/round transition.
    pub fn on_generation_transition(&mut self) {
        self.clear_gameplay_inputs();
        self.set_grab_state(false);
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

    /// Change grab state and fully reset gameplay-sensitive pending input on transitions.
    ///
    /// Every grab-state change discards held gameplay keys, both tap edges, weapon state, mouse
    /// motion, and cursor jumps.  A repeated same-state call retains the already-neutral state.
    pub fn set_grab_state(&mut self, grabbed: bool) {
        if self.mouse_grabbed != grabbed || !grabbed {
            self.clear_gameplay_inputs();
        }
        self.mouse_grabbed = grabbed;
        self.skip_next_motion = grabbed;
        self.mouse_delta = [0.0; 2];
    }

    /// Clear held gameplay keys, right mouse, weapon input, both tap edges, and mouse delta.
    pub fn clear_gameplay_inputs(&mut self) {
        self.pressed_keys.clear();
        self.right_mouse_down = false;
        self.weapon_input.clear();
        self.mouse_delta = [0.0; 2];
        self.pending_jump_edge = false;
        self.pending_special_edge = false;
        self.observed_jump_held = false;
        self.observed_special_held = false;
        self.skip_next_motion = true;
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
        let gameplay_allowed = in_game && self.input_context == InputContext::Game;
        if !gameplay_allowed {
            self.clear_gameplay_inputs();
        } else {
            self.sync_tap_edges();
        }

        let mut view_angles = self.view_angles;
        let [dx, dy] = std::mem::take(&mut self.mouse_delta);

        if gameplay_allowed {
            let elapsed_seconds = elapsed.as_secs_f32().min(MAX_ARROW_LOOK_ELAPSED_SECONDS);
            let look_speed = 90.0 * elapsed_seconds;
            view_angles[0] += self.key_axis(KeyCode::ArrowUp, KeyCode::ArrowDown) * look_speed;
            view_angles[1] += self.key_axis(KeyCode::ArrowRight, KeyCode::ArrowLeft) * look_speed;

            let sensitivity_scale = if zoom_time > 0 {
                qf_render::camera::zoomed_fov(self.fov, qf_sim::movement::pmove::ZOOM_TIME)
                    / self.fov
            } else {
                1.0
            };
            let degrees = DEGREES_PER_COUNT * self.sensitivity * sensitivity_scale;
            view_angles[1] -= dx as f32 * degrees;
            view_angles[0] = (view_angles[0] - dy as f32 * degrees).clamp(-MAX_PITCH, MAX_PITCH);
        }

        let crouch_held = self.pressed_keys.contains(&KeyCode::KeyC);
        let jump_axis = self.key_axis(KeyCode::Space, KeyCode::KeyC);
        let fresh_jump_edge =
            gameplay_allowed && self.pending_jump_edge && !crouch_held && jump_axis >= 0.0;

        let up = if gameplay_allowed {
            if is_walking {
                if fresh_jump_edge { 1.0 } else { jump_axis }
            } else {
                let held_vertical = jump_axis + self.key_axis(KeyCode::KeyR, KeyCode::KeyF);
                (held_vertical + if fresh_jump_edge { 1.0 } else { 0.0 }).clamp(-1.0, 1.0)
            }
        } else {
            0.0
        };

        let command = WalkCommand {
            forward: if gameplay_allowed {
                self.key_axis(KeyCode::KeyW, KeyCode::KeyS)
            } else {
                0.0
            },
            right: if gameplay_allowed {
                self.key_axis(KeyCode::KeyD, KeyCode::KeyA)
            } else {
                0.0
            },
            up,
            special: gameplay_allowed && (self.pending_special_edge || self.right_mouse_down),
            zoom: gameplay_allowed && self.shift_held(),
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
        state.commit_jump_edge();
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
    #[test]
    fn jump_tap_survives_between_frames_until_commit() {
        let mut state = InputState::new([0.0; 3], 3.0, 100.0);
        state.update_physical_key(KeyCode::Space, ElementState::Pressed);
        assert!(state.peek_jump_edge());

        let first = state.step_frame_input(Duration::from_millis(16), 0, true, true);
        assert_eq!(first.up, 1.0);

        state.update_physical_key(KeyCode::Space, ElementState::Released);
        let released = state.step_frame_input(Duration::ZERO, 0, true, true);
        assert_eq!(released.up, 1.0);

        state.commit_jump_edge();
        let consumed = state.step_frame_input(Duration::ZERO, 0, true, true);
        assert_eq!(consumed.up, 0.0);
        assert!(!state.jump_edge_pending());
    }

    #[test]
    fn zero_tick_failed_handoff_keeps_one_fresh_edge() {
        let mut state = InputState::new([0.0; 3], 3.0, 100.0);
        state.update_physical_key(KeyCode::Space, ElementState::Pressed);

        let attempted = state.step_frame_input(Duration::ZERO, 0, true, true);
        assert_eq!(attempted.up, 1.0);
        assert!(state.peek_jump_edge());

        let retried = state.step_frame_input(Duration::ZERO, 0, true, true);
        assert_eq!(retried.up, 1.0);
        assert!(state.peek_jump_edge());

        state.commit_jump_edge();
        state.update_physical_key(KeyCode::Space, ElementState::Released);
        assert_eq!(
            state.step_frame_input(Duration::ZERO, 0, true, true).up,
            0.0
        );
    }

    #[test]
    fn held_jump_and_special_remain_true_over_multiple_catchup_ticks() {
        let mut state = InputState::new([0.0; 3], 3.0, 100.0);
        state.update_physical_key(KeyCode::Space, ElementState::Pressed);
        state.set_special_held(true);

        assert_eq!(
            state.step_frame_input(Duration::ZERO, 0, true, true).up,
            1.0
        );
        assert!(
            state
                .step_frame_input(Duration::ZERO, 0, true, true)
                .special
        );
        state.commit_action_edges(true, true);

        for _ in 0..3 {
            let catchup = state.step_frame_input(Duration::ZERO, 0, true, true);
            assert_eq!(catchup.up, 1.0);
            assert!(catchup.special);
        }

        state.update_physical_key(KeyCode::Space, ElementState::Released);
        state.set_special_held(false);
        let released = state.step_frame_input(Duration::ZERO, 0, true, true);
        assert_eq!(released.up, 0.0);
        assert!(!released.special);
    }

    #[test]
    fn key_repeat_does_not_create_new_jump_or_special_edges() {
        let mut state = InputState::new([0.0; 3], 3.0, 100.0);
        state.update_physical_key(KeyCode::Space, ElementState::Pressed);
        state.update_physical_key(KeyCode::Space, ElementState::Pressed);
        state.set_special_held(true);

        assert!(state.peek_jump_edge());
        assert!(state.peek_special_edge());
        state.commit_action_edges(true, true);

        state.update_physical_key(KeyCode::Space, ElementState::Pressed);
        state.set_special_held(true);
        assert!(!state.peek_jump_edge());
        assert!(!state.peek_special_edge());
    }

    #[test]
    fn special_tap_is_one_shot_across_release() {
        let mut state = InputState::new([0.0; 3], 3.0, 100.0);
        state.set_special_held(true);
        assert!(state.peek_special_edge());

        let first = state.step_frame_input(Duration::ZERO, 0, true, true);
        assert!(first.special);

        state.set_special_held(false);
        let released = state.step_frame_input(Duration::ZERO, 0, true, true);
        assert!(released.special);

        state.commit_special_edge();
        assert!(
            !state
                .step_frame_input(Duration::ZERO, 0, true, true)
                .special
        );
    }

    #[test]
    fn focus_menu_editor_and_generation_clear_pending_and_held_input() {
        let mut state = InputState::new([0.0; 3], 3.0, 100.0);
        state.update_physical_key(KeyCode::Space, ElementState::Pressed);
        state.update_physical_key(KeyCode::KeyW, ElementState::Pressed);
        state.set_special_held(true);
        state.on_focus_lost();
        assert!(state.pressed_keys.is_empty());
        assert!(!state.right_mouse_down);
        assert!(!state.jump_edge_pending());
        assert!(!state.special_edge_pending());

        state.update_physical_key(KeyCode::KeyW, ElementState::Pressed);
        state.on_menu_transition();
        assert!(state.pressed_keys.is_empty());
        let menu = state.step_frame_input(Duration::from_millis(10), 0, true, true);
        assert_eq!((menu.forward, menu.right, menu.up), (0.0, 0.0, 0.0));
        assert!(!menu.special);
        assert!(!menu.zoom);

        state.on_editor_transition();
        state.update_physical_key(KeyCode::KeyD, ElementState::Pressed);
        let editor = state.step_frame_input(Duration::ZERO, 0, false, false);
        assert_eq!((editor.forward, editor.right, editor.up), (0.0, 0.0, 0.0));

        state.on_generation_transition();
        assert!(state.pressed_keys.is_empty());
        assert!(!state.mouse_grabbed);
        assert!(!state.jump_edge_pending());
        assert!(!state.special_edge_pending());
    }

    #[test]
    fn held_movement_zoom_noclip_and_look_are_preserved() {
        let mut state = InputState::new([0.0; 3], 3.0, 100.0);
        state.update_physical_key(KeyCode::KeyW, ElementState::Pressed);
        state.update_physical_key(KeyCode::KeyD, ElementState::Pressed);
        state.update_physical_key(KeyCode::ShiftLeft, ElementState::Pressed);
        state.update_physical_key(KeyCode::KeyR, ElementState::Pressed);
        state.update_physical_key(KeyCode::ArrowRight, ElementState::Pressed);

        let walking = state.step_frame_input(Duration::from_millis(10), 1, true, true);
        assert_eq!(walking.forward, 1.0);
        assert_eq!(walking.right, 1.0);
        assert!(walking.zoom);
        assert!((walking.view_angles.to_array()[1] - 0.9).abs() < 0.0001);

        let noclip = state.step_frame_input(Duration::ZERO, 0, false, true);
        assert_eq!(noclip.up, 1.0);
    }

    #[test]
    fn long_stall_caps_arrow_look_but_mouse_and_pitch_rules_remain_bounded() {
        let mut state = InputState::new([80.0, 0.0, 0.0], 3.0, 100.0);
        state.update_physical_key(KeyCode::ArrowUp, ElementState::Pressed);
        let command = state.step_frame_input(Duration::from_secs(10), 0, true, true);
        assert!((command.view_angles.to_array()[0] - 85.76).abs() < 0.001);

        state.pressed_keys.clear();
        state.view_angles = [80.0, 0.0, 0.0];
        state.mouse_delta = [0.0, 3000.0];
        let mouse = state.step_frame_input(Duration::ZERO, 0, true, true);
        assert_eq!(mouse.view_angles.to_array()[0], -89.0);
    }
}
