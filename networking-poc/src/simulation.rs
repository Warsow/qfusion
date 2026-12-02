//! Minimal integer simulation advanced by [`crate::simulation::step`].
//!
//! This module has no networking or timing behavior. Callers decide when to advance it,
//! then place the resulting [`crate::simulation::AuthoritativeState`] into protocol snapshots. Each step
//! increments the tick counter, adds the two movement components to their corresponding
//! coordinates, and uses saturating coordinate arithmetic. Tick wrapping and coordinate
//! saturation both match the implementation rather than defining floating-point
//! interpolation or collision behavior.

/// One axis-aligned movement input applied for one authoritative simulation step.
///
/// Values are direct position deltas, not normalized speed or pixel displacement. The
/// networking protocol restricts both fields to `-1000..=1000`, while this type itself
/// permits any `i16` value when used directly.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct InputFrame {
    /// Horizontal movement delta in position units for the next tick.
    ///
    /// Datagrams accept only `-1000..=1000`; library callers may construct larger values,
    /// and [`crate::simulation::step`] will add them directly.
    pub move_x: i16,
    /// Vertical movement delta in position units for the next tick.
    ///
    /// Datagrams accept only `-1000..=1000`; library callers may construct larger values,
    /// and [`crate::simulation::step`] will add them directly.
    pub move_y: i16,
}

/// Current tick and planar position of the proof-of-concept authoritative simulation.
///
/// Coordinates are integer position units with no defined pixels-per-unit or world
/// scale. `tick` counts simulation steps and wraps at `u32::MAX`; coordinates saturate
/// at `i32::MIN` and `i32::MAX` instead of overflowing.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct AuthoritativeState {
    /// Number of simulation steps performed, with wrapping at `u32::MAX`.
    pub tick: u32,
    /// Horizontal position in position units, saturating at `i32::MIN`/`i32::MAX`.
    pub x: i32,
    /// Vertical position in position units, saturating at `i32::MIN`/`i32::MAX`.
    pub y: i32,
}

/// Advance `state` by exactly one simulation tick.
///
/// The implementation wraps `tick`, and it adds `move_x` and `move_y` with saturating
/// `i32` coordinate arithmetic. No validation or scaling is performed here; validation
/// of network input ranges belongs to [`crate::protocol::encode`] and
/// [`crate::protocol::decode`].
///
/// # Example
///
/// ```
/// use qfusion_networking_poc::simulation::{step, AuthoritativeState, InputFrame};
///
/// let mut state = AuthoritativeState::default();
/// step(&mut state, InputFrame { move_x: 10, move_y: -3 });
/// assert_eq!(state.tick, 1);
/// assert_eq!((state.x, state.y), (10, -3));
/// ```
pub fn step(state: &mut AuthoritativeState, input: InputFrame) {
    state.tick = state.tick.wrapping_add(1);
    state.x = state.x.saturating_add(i32::from(input.move_x));
    state.y = state.y.saturating_add(i32::from(input.move_y));
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn advances_one_authoritative_state_step_per_tick() {
        let mut state = AuthoritativeState::default();
        step(
            &mut state,
            InputFrame {
                move_x: 1000,
                move_y: -25,
            },
        );
        assert_eq!(
            state,
            AuthoritativeState {
                tick: 1,
                x: 1000,
                y: -25
            }
        );
    }

    #[test]
    fn saturates_position_instead_of_overflowing() {
        let mut state = AuthoritativeState {
            tick: u32::MAX,
            x: i32::MAX,
            y: i32::MIN,
        };
        step(
            &mut state,
            InputFrame {
                move_x: 1,
                move_y: -1,
            },
        );
        assert_eq!(state.tick, 0);
        assert_eq!(state.x, i32::MAX);
        assert_eq!(state.y, i32::MIN);
    }
}
