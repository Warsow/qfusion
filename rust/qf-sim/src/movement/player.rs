use std::fmt;
use std::time::Duration;

use qf_math::{Vec3, ViewAngles};

use qf_content::bsp::entities::Entity;

/// Fixed movement update rate used by noclip and walking APIs.
///
/// Each complete tick represents 8 milliseconds; the complement of
/// [`TICK_DURATION`] in a full second is 125 updates.
pub const TICK_RATE_HZ: u32 = 125;

/// Duration of one fixed movement tick.
///
/// Frame accumulators consume whole multiples of this 8 ms duration and retain
/// the remainder for the next call. Equal total elapsed time produces the same
/// tick count regardless of frame grouping; matching state also requires the
/// same per-tick inputs.
pub const TICK_DURATION: Duration = Duration::from_millis(8);

/// Horizontal and full 3D noclip travel speed, in world units per second.
pub const NOCLIP_SPEED: f32 = 320.0;

/// Collision-free player pose used by noclip mode.
///
/// The position is in engine world units and view angles are public API degrees.
/// Switching into noclip mode converts a walking pose to this representation;
/// noclip itself performs no BSP or entity collision.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct NoclipPlayer {
    /// Current collision-free origin in engine world units.
    pub position: Vec3,
    /// Pitch, yaw, and roll in public view degrees.
    pub view_angles: ViewAngles,
}

impl NoclipPlayer {
    /// Selects a map spawn entity and constructs a noclip player at that pose.
    ///
    /// Spawn classes are tried in this order: `info_player_deathmatch`,
    /// `info_player_start`, `team_CTF_alphaspawn`, then
    /// `team_CTF_betaspawn`. Within each class, the first entity with a finite
    /// parsable `origin` and valid angle fields is used. An `angles` key takes
    /// precedence; otherwise `angle` supplies yaw and the other angles are zero.
    ///
    /// Returns [`SpawnError::NoSpawnPoint`] when no usable entity exists.
    pub fn spawn(entities: &[Entity]) -> Result<Self, SpawnError> {
        let spawn = [
            "info_player_deathmatch",
            "info_player_start",
            "team_CTF_alphaspawn",
            "team_CTF_betaspawn",
        ]
        .into_iter()
        .find_map(|classname| {
            entities.iter().find_map(|entity| {
                if !entity
                    .get("classname")
                    .is_some_and(|value| value.eq_ignore_ascii_case(classname))
                {
                    return None;
                }

                let position = Vec3::parse(entity.get("origin")?)?;
                let view_angles = parse_angles(entity)?;
                Some((position, view_angles))
            })
        })
        .ok_or(SpawnError::NoSpawnPoint)?;

        Ok(Self {
            position: spawn.0,
            view_angles: ViewAngles::from_array(spawn.1).normalize(),
        })
    }

    /// Advances the noclip pose by exactly one [`TICK_DURATION`] (8 ms).
    ///
    /// Forward, right, and up inputs are clamped to `[-1, 1]` and combined in
    /// the view basis. If the combined vector exceeds unit length, it is
    /// normalized so the tick travels at [`NOCLIP_SPEED`] for 8 ms; partial
    /// inputs (`length <= 1`) retain their fraction of that tick distance.
    /// A stationary or cancelled wish vector leaves position unchanged.
    /// The angle is normalized and stored even if no movement occurs. The method
    /// validates command components and angles before mutating the player,
    /// returning [`StepError::NonFiniteInput`] when any are non-finite.
    pub fn step(&mut self, command: PlayerCommand) -> Result<(), StepError> {
        command.validate()?;

        let view_angles = command.view_angles.normalize();
        let basis = view_angles.to_vectors();
        let wish = basis.forward * command.forward.clamp(-1.0, 1.0)
            + basis.right * command.right.clamp(-1.0, 1.0)
            + basis.up * command.up.clamp(-1.0, 1.0);
        let length = wish.length();
        if length > 0.0 {
            let distance = NOCLIP_SPEED * TICK_DURATION.as_secs_f32() / length.max(1.0);
            self.position += wish * distance;
        }
        self.view_angles = view_angles;
        Ok(())
    }
}

/// One fixed-tick noclip movement command.
///
/// The three axes are normalized command magnitudes rather than world-space
/// distances. Values outside `[-1, 1]` are clamped by [`NoclipPlayer::step`].
/// Angles are public view degrees and are normalized each tick.
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct PlayerCommand {
    /// Forward axis, clamped to `[-1, 1]`; positive follows the view forward basis.
    pub forward: f32,
    /// Right axis, clamped to `[-1, 1]`; positive follows the view right basis.
    pub right: f32,
    /// Up axis, clamped to `[-1, 1]`; positive follows the view up basis.
    pub up: f32,
    /// Pitch, yaw, and roll used for both the movement basis and the next pose.
    pub view_angles: ViewAngles,
}

impl PlayerCommand {
    fn validate(self) -> Result<(), StepError> {
        if [self.forward, self.right, self.up]
            .into_iter()
            .chain(self.view_angles.to_array())
            .all(f32::is_finite)
        {
            Ok(())
        } else {
            Err(StepError::NonFiniteInput)
        }
    }
}

/// Error selecting a spawn point for [`NoclipPlayer::spawn`].
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum SpawnError {
    /// No supported player-spawn entity with a valid origin and angles exists.
    NoSpawnPoint,
}

impl fmt::Display for SpawnError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::NoSpawnPoint => write!(f, "map has no valid player spawn point"),
        }
    }
}

impl std::error::Error for SpawnError {}

/// Error from one noclip step or fixed-frame accumulation.
///
/// Validation happens before state mutation where possible. `ElapsedTimeOverflow`
/// and `TooManyTicks` are frame-accumulator failures; `NonFiniteInput` is also
/// reported for direct [`NoclipPlayer::step`] calls.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum StepError {
    /// A command axis or view-angle component is NaN or infinite.
    NonFiniteInput,
    /// Adding elapsed frame time to the accumulated remainder overflowed `Duration`.
    ElapsedTimeOverflow,
    /// The elapsed duration contains more 8 ms ticks than `usize` can represent.
    TooManyTicks,
}

impl fmt::Display for StepError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::NonFiniteInput => write!(f, "player command contains a non-finite value"),
            Self::ElapsedTimeOverflow => write!(f, "elapsed frame time overflowed"),
            Self::TooManyTicks => write!(f, "frame time exceeds the supported tick count"),
        }
    }
}

impl std::error::Error for StepError {}

/// Fixed 125 Hz accumulator for a collision-free [`NoclipPlayer`].
///
/// Elapsed durations are partitioned into complete 8 ms ticks. Remainder time
/// is retained between calls, and no wall-clock sleep or rendering frame cadence
/// is used. The stored player is mutated only for successfully processed ticks.
#[derive(Clone, Debug, PartialEq)]
pub struct FixedStepSimulation {
    player: NoclipPlayer,
    remainder: Duration,
}

impl FixedStepSimulation {
    /// Starts fixed-step simulation with `player` and an empty elapsed remainder.
    pub fn new(player: NoclipPlayer) -> Self {
        Self {
            player,
            remainder: Duration::ZERO,
        }
    }

    /// Returns the player currently owned by this fixed-step simulation.
    pub fn player(&self) -> &NoclipPlayer {
        &self.player
    }

    /// Accumulates `elapsed` and advances exactly one 8 ms tick for each complete interval.
    ///
    /// The command is the same for every complete tick in this call. Its axes and
    /// angles are validated once before accumulation or mutation. The retained
    /// remainder is updated after all ticks complete. Returns the number of
    /// ticks consumed, which is zero when `elapsed` is shorter than 8 ms.
    ///
    /// # Errors
    ///
    /// [`StepError::NonFiniteInput`] is returned for a non-finite command.
    /// [`StepError::ElapsedTimeOverflow`] is returned when the remainder plus
    /// elapsed cannot be represented, and [`StepError::TooManyTicks`] is returned
    /// when the resulting tick count cannot fit in `usize`.
    ///
    /// # Example
    ///
    /// Sixteen milliseconds consume two fixed ticks and leave no remainder.
    ///
    /// ```
    /// use std::time::Duration;
    /// use qf_math::{Vec3, ViewAngles};
    /// use qf_sim::movement::player::{
    ///     FixedStepSimulation, NoclipPlayer, PlayerCommand,
    /// };
    ///
    /// let player = NoclipPlayer {
    ///     position: Vec3::ZERO,
    ///     view_angles: ViewAngles::ZERO,
    /// };
    /// let mut fixed = FixedStepSimulation::new(player);
    /// let ticks = fixed
    ///     .advance_frame(
    ///         Duration::from_millis(16),
    ///         PlayerCommand {
    ///             forward: 1.0,
    ///             ..PlayerCommand::default()
    ///         },
    ///     )
    ///     .expect("valid command");
    ///
    /// assert_eq!(ticks, 2);
    /// assert!(fixed.player().position[0] > 0.0);
    /// ```
    pub fn advance_frame(
        &mut self,
        elapsed: Duration,
        command: PlayerCommand,
    ) -> Result<usize, StepError> {
        command.validate()?;
        let accumulated = self
            .remainder
            .checked_add(elapsed)
            .ok_or(StepError::ElapsedTimeOverflow)?;
        let ticks = accumulated.as_nanos() / TICK_DURATION.as_nanos();
        let tick_count = usize::try_from(ticks).map_err(|_| StepError::TooManyTicks)?;

        for _ in 0..tick_count {
            self.player.step(command)?;
        }
        self.remainder =
            Duration::from_nanos((accumulated.as_nanos() % TICK_DURATION.as_nanos()) as u64);
        Ok(tick_count)
    }
}

fn parse_angles(entity: &Entity) -> Option<[f32; 3]> {
    if let Some(angles) = entity.get("angles") {
        return Vec3::parse(angles).map(Vec3::to_array);
    }
    let yaw = entity.get("angle").unwrap_or("0").parse::<f32>().ok()?;
    yaw.is_finite().then_some([0.0, yaw, 0.0])
}

#[cfg(test)]
mod tests {
    use super::*;

    fn entity(classname: &str, origin: &str, angles: Option<(&str, &str)>) -> Entity {
        let mut properties = vec![
            ("classname".into(), classname.into()),
            ("origin".into(), origin.into()),
        ];
        if let Some((key, value)) = angles {
            properties.push((key.into(), value.into()));
        }
        Entity { properties }
    }

    fn test_player() -> NoclipPlayer {
        NoclipPlayer {
            position: Vec3::ZERO,
            view_angles: ViewAngles::ZERO,
        }
    }

    #[test]
    fn selects_deathmatch_spawn_before_start_and_reads_angles() {
        let entities = [
            entity("info_player_start", "1 2 3", Some(("angle", "90"))),
            entity(
                "info_player_deathmatch",
                "10 20 30",
                Some(("angles", "15 450 20")),
            ),
        ];
        let player = NoclipPlayer::spawn(&entities).unwrap();
        assert_eq!(player.position, Vec3::new(10.0, 20.0, 30.0));
        assert_eq!(player.view_angles, ViewAngles::new(15.0, 90.0, 0.0));
    }

    #[test]
    fn falls_back_to_start_and_single_angle_is_yaw() {
        let entities = [entity(
            "info_player_start",
            "-5 4 9",
            Some(("angle", "-90")),
        )];
        let player = NoclipPlayer::spawn(&entities).unwrap();
        assert_eq!(player.position, Vec3::new(-5.0, 4.0, 9.0));
        assert_eq!(player.view_angles, ViewAngles::new(0.0, 270.0, 0.0));
    }

    #[test]
    fn falls_back_to_team_spawns_for_bomb_only_maps() {
        let entities = [entity(
            "team_CTF_alphaspawn",
            "12 34 56",
            Some(("angle", "180")),
        )];
        let player = NoclipPlayer::spawn(&entities).unwrap();
        assert_eq!(player.position, Vec3::new(12.0, 34.0, 56.0));
        assert_eq!(player.view_angles, ViewAngles::new(0.0, 180.0, 0.0));
    }

    #[test]
    fn ignores_invalid_spawn_entities_and_reports_missing_spawn() {
        let entities = [
            entity("worldspawn", "0 0 0", None),
            entity("info_player_deathmatch", "bad origin", None),
        ];
        assert_eq!(
            NoclipPlayer::spawn(&entities),
            Err(SpawnError::NoSpawnPoint)
        );
    }

    #[test]
    fn noclip_moves_forward_at_fixed_speed_without_collision() {
        let mut player = test_player();
        let command = PlayerCommand {
            forward: 1.0,
            ..Default::default()
        };
        for _ in 0..TICK_RATE_HZ {
            player.step(command).unwrap();
        }
        assert!((player.position[0] - NOCLIP_SPEED).abs() < 0.001);
        assert!(player.position[1].abs() < 0.001);
        assert!(player.position[2].abs() < 0.001);
        player
            .step(PlayerCommand {
                up: 1.0,
                ..Default::default()
            })
            .unwrap();
        assert!((player.position[2] - NOCLIP_SPEED / TICK_RATE_HZ as f32).abs() < 1e-5);
    }

    #[test]
    fn view_angles_direct_movement_and_diagonal_speed() {
        let mut player = test_player();
        player
            .step(PlayerCommand {
                forward: 1.0,
                view_angles: ViewAngles::new(0.0, 90.0, 0.0),
                ..Default::default()
            })
            .unwrap();
        assert!(player.position[0].abs() < 1e-5);
        assert!((player.position[1] - NOCLIP_SPEED / TICK_RATE_HZ as f32).abs() < 1e-5);
        assert_eq!(player.view_angles, ViewAngles::new(0.0, 90.0, 0.0));

        let mut diagonal = test_player();
        diagonal
            .step(PlayerCommand {
                forward: 1.0,
                right: 1.0,
                ..Default::default()
            })
            .unwrap();
        assert!((diagonal.position.length() - NOCLIP_SPEED / TICK_RATE_HZ as f32).abs() < 1e-5);
    }

    #[test]
    fn fixed_ticks_are_independent_of_render_frame_grouping() {
        let player = test_player();
        let command = PlayerCommand {
            forward: 1.0,
            right: 0.25,
            view_angles: ViewAngles::new(5.0, 30.0, 0.0),
            ..Default::default()
        };
        let mut thirty_hz = FixedStepSimulation::new(player);
        let mut one_forty_four_hz = FixedStepSimulation::new(player);
        for _ in 0..29 {
            thirty_hz
                .advance_frame(Duration::from_nanos(33_333_333), command)
                .unwrap();
        }
        thirty_hz
            .advance_frame(Duration::from_nanos(33_333_343), command)
            .unwrap();
        for _ in 0..143 {
            one_forty_four_hz
                .advance_frame(Duration::from_nanos(6_944_444), command)
                .unwrap();
        }
        one_forty_four_hz
            .advance_frame(Duration::from_nanos(6_944_508), command)
            .unwrap();

        assert_eq!(thirty_hz, one_forty_four_hz);
        assert!((thirty_hz.player.position.length() - 320.0).abs() < 0.01);
    }

    #[test]
    fn rejects_non_finite_commands_without_changing_player() {
        let mut player = test_player();
        let before = player;
        assert_eq!(
            player.step(PlayerCommand {
                forward: f32::NAN,
                ..Default::default()
            }),
            Err(StepError::NonFiniteInput)
        );
        assert_eq!(player, before);
    }
}
