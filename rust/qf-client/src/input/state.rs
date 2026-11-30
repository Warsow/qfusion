//! Consolidated client look and gameplay input state.

use std::collections::HashSet;
use std::time::Duration;

use qf_sim::movement::walk::WalkCommand;
use winit::event::ElementState;
use winit::keyboard::KeyCode;

use super::weapon::WeaponInput;

pub const DEGREES_PER_COUNT: f32 = 0.022;
pub const SENSITIVITY_STEP: f32 = 0.5;
pub const MIN_SENSITIVITY: f32 = 0.5;
pub const DEFAULT_SENSITIVITY: f32 = 3.0;
pub const MAX_PITCH: f32 = 89.0;

#[derive(Debug)]
pub struct InputState {
    pub view_angles: [f32; 3],
    pub pressed_keys: HashSet<KeyCode>,
    pub right_mouse_down: bool,
    pub weapon_input: WeaponInput,
    pub sensitivity: f32,
    pub fov: f32,
    pub mouse_grabbed: bool,
    pub cursor: [f32; 2],
    pub skip_next_motion: bool,
    pub mouse_delta: [f64; 2],
}

impl InputState {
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

    pub fn update_physical_key(&mut self, code: KeyCode, element_state: ElementState) {
        if element_state == ElementState::Pressed {
            self.pressed_keys.insert(code);
        } else {
            self.pressed_keys.remove(&code);
        }
    }

    pub fn key_axis(&self, positive: KeyCode, negative: KeyCode) -> f32 {
        let positive = f32::from(self.pressed_keys.contains(&positive));
        let negative = f32::from(self.pressed_keys.contains(&negative));
        positive - negative
    }

    pub fn alt_held(&self) -> bool {
        self.pressed_keys.contains(&KeyCode::AltLeft)
            || self.pressed_keys.contains(&KeyCode::AltRight)
    }

    pub fn shift_held(&self) -> bool {
        self.pressed_keys.contains(&KeyCode::ShiftLeft)
            || self.pressed_keys.contains(&KeyCode::ShiftRight)
    }

    pub fn scoreboard_held(&self) -> bool {
        self.pressed_keys.contains(&KeyCode::Tab)
    }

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

    pub fn set_grab_state(&mut self, grabbed: bool) {
        self.mouse_grabbed = grabbed;
        if !grabbed {
            self.weapon_input.clear();
        }
        self.skip_next_motion = grabbed;
        self.mouse_delta = [0.0; 2];
    }

    pub fn clear_gameplay_inputs(&mut self) {
        self.pressed_keys.clear();
        self.right_mouse_down = false;
        self.weapon_input.clear();
        self.mouse_delta = [0.0; 2];
    }

    pub fn on_focus_lost(&mut self) {
        self.clear_gameplay_inputs();
        self.set_grab_state(false);
    }

    pub fn adjust_sensitivity(&mut self, delta: f32) -> f32 {
        self.sensitivity = (self.sensitivity + delta).max(MIN_SENSITIVITY);
        self.sensitivity
    }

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

    pub fn sync_view_after_step(&mut self, sim_angles: [f32; 3], rewritten: bool) {
        self.view_angles = view_after_frame(self.view_angles, sim_angles, rewritten);
    }
}

/// The simulation only owns a view during ticks.  Client-owned mouse and arrow deltas survive
/// frames without ticks; teleports and gametype respawns explicitly rewrite the client view.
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
