//! Movement recording lifecycle, independent of HUD types.

use std::path::PathBuf;

use qf_protocol::SpawnCount;
use qf_sim::movement::pmove::PmoveState;
use qf_sim::movement::walk::TickLogEntry;
use qf_sim::recording::{MapIdentity, Recorder};

/// Outcome of a movement-recording operation.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum RecorderEvent {
    /// A movement recorder was created and is ready to accept ticks.
    Started,
    /// Starting was attempted without an initial Pmove state or walk mode.
    NeedWalkMode,
    /// The recorder currently contains `0` or more accepted ticks.
    TickCount(usize),
    /// The finished `.qfrec` text was written successfully.
    Saved,
    /// There was no active recording and destination, or the file write failed.
    SaveFailed,
}

/// Lifecycle wrapper for a `.qfrec` movement recorder.
///
/// A recorder stores an initial Pmove state and accepts [`qf_sim::movement::walk::TickLogEntry`] values
/// collected from the local walk session. It is independent of HUD state and
/// writes the finished text recording only when [`Self::stop`] succeeds.
#[derive(Default)]
pub struct MovementRecorder {
    recorder: Option<Recorder>,
    path: Option<PathBuf>,
    spawn_count: Option<SpawnCount>,
}

impl MovementRecorder {
    /// Starts a 125 Hz movement recorder with an optional initial Pmove state.
    ///
    /// Without `initial`, this returns [`crate::session::RecorderEvent::NeedWalkMode`] and leaves
    /// the recorder state unchanged. With it, the recorder is replaced by a new
    /// recording identified as `"qf-client <package-version>"`; `path` is used
    /// verbatim or [`crate::session::recorder::default_recording_path`] supplies a timestamped `.qfrec`
    /// name in the current directory.
    ///
    /// # Example
    ///
    /// ```rust
    /// use std::path::PathBuf;
    ///
    /// use qf_client::session::{MovementRecorder, RecorderEvent};
    /// use qf_math::Vec3;
    /// use qf_sim::movement::pmove::PmoveState;
    /// use qf_sim::recording::MapIdentity;
    ///
    /// let mut recorder = MovementRecorder::default();
    /// let state = PmoveState::new(Vec3::ZERO);
    /// assert_eq!(
    ///     recorder.start(
    ///         MapIdentity::default(),
    ///         Some(state),
    ///         Some(PathBuf::from("example.qfrec")),
    ///     ),
    ///     RecorderEvent::Started,
    /// );
    /// assert!(recorder.is_recording());
    /// assert_eq!(recorder.tick_count(), 0);
    /// ```
    pub fn start(
        &mut self,
        map: MapIdentity,
        initial: Option<PmoveState>,
        path: Option<PathBuf>,
    ) -> RecorderEvent {
        self.start_with_generation(map, initial, path, None)
    }

    /// Starts a recording associated with the active server generation.
    pub fn start_for_generation(
        &mut self,
        map: MapIdentity,
        initial: Option<PmoveState>,
        path: Option<PathBuf>,
        spawn_count: SpawnCount,
    ) -> RecorderEvent {
        self.start_with_generation(map, initial, path, Some(spawn_count))
    }

    fn start_with_generation(
        &mut self,
        map: MapIdentity,
        initial: Option<PmoveState>,
        path: Option<PathBuf>,
        spawn_count: Option<SpawnCount>,
    ) -> RecorderEvent {
        let Some(initial) = initial else {
            return RecorderEvent::NeedWalkMode;
        };
        self.recorder = Some(Recorder::start(
            map,
            concat!("qf-client ", env!("CARGO_PKG_VERSION")),
            125,
            true,
            &initial,
        ));
        self.path = Some(path.unwrap_or_else(default_recording_path));
        self.spawn_count = spawn_count;
        RecorderEvent::Started
    }

    /// Reports whether an underlying movement recorder is active.
    pub fn is_recording(&self) -> bool {
        self.recorder.is_some()
    }

    /// Returns the number of ticks accepted by the active recorder.
    ///
    /// An inactive recorder reports `0`.
    pub fn tick_count(&self) -> usize {
        self.recorder
            .as_ref()
            .map(Recorder::tick_count)
            .unwrap_or(0)
    }

    /// Returns the server generation captured when this recording started.
    pub fn spawn_count(&self) -> Option<SpawnCount> {
        self.spawn_count
    }

    /// Starts a recording with a required initial Pmove state.
    ///
    /// This is the convenience form of [`Self::start`] for callers that already
    /// know they are in walking mode.
    pub fn start_recording(
        &mut self,
        map: MapIdentity,
        initial: PmoveState,
        path: Option<PathBuf>,
    ) -> RecorderEvent {
        self.start(map, Some(initial), path)
    }

    /// Appends a slice of already collected tick-log entries.
    ///
    /// This is an alias for [`Self::push_ticks`].
    pub fn collect_recorded_ticks(&mut self, entries: &[TickLogEntry]) -> RecorderEvent {
        self.push_ticks(entries)
    }

    /// Stops and saves the active recording.
    ///
    /// This is an alias for [`Self::stop`].
    pub fn stop_recording(&mut self) -> RecorderEvent {
        self.stop()
    }

    /// Appends tick-log entries and reports the resulting tick count.
    ///
    /// When inactive, entries are ignored and [`crate::session::RecorderEvent::TickCount`]
    /// is returned.
    pub fn push_ticks(&mut self, entries: &[TickLogEntry]) -> RecorderEvent {
        if let Some(recorder) = &mut self.recorder {
            for entry in entries {
                recorder.push(entry);
            }
        }
        RecorderEvent::TickCount(self.tick_count())
    }

    /// Appends one tick-log entry.
    ///
    /// This is a convenience form of [`Self::push_ticks`].
    pub fn push_tick(&mut self, entry: &TickLogEntry) -> RecorderEvent {
        self.push_ticks(std::slice::from_ref(entry))
    }

    /// Finishes the active recorder and writes its text to the configured path.
    ///
    /// Both the recorder and pending path are consumed before writing. Missing
    /// recording state or a filesystem write failure returns
    /// [`crate::session::RecorderEvent::SaveFailed`]; a successful write returns
    /// [`crate::session::RecorderEvent::Saved`]. A second stop attempt therefore fails as saved
    /// state was consumed.
    pub fn stop(&mut self) -> RecorderEvent {
        self.spawn_count = None;
        let (Some(recorder), Some(path)) = (self.recorder.take(), self.path.take()) else {
            return RecorderEvent::SaveFailed;
        };
        let recording = recorder.finish();
        match std::fs::write(&path, recording.to_text()) {
            Ok(()) => RecorderEvent::Saved,
            Err(_) => RecorderEvent::SaveFailed,
        }
    }

    /// Returns the configured destination while a recording is pending.
    ///
    /// The path is cleared after [`Self::stop`] consumes the recording.
    pub fn path(&self) -> Option<&PathBuf> {
        self.path.as_ref()
    }
}

/// Creates a timestamped default recording path in the current directory.
///
/// The name has the form `qf-recording-<UNIX-seconds>.qfrec`. Multiple calls
/// within the same second can return the same name.
pub fn default_recording_path() -> PathBuf {
    let seconds = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(0, |duration| duration.as_secs());
    PathBuf::from(format!("qf-recording-{seconds}.qfrec"))
}

#[cfg(test)]
mod tests {
    use super::*;
    use qf_sim::recording::Recording;

    #[test]
    fn needs_walk_state_before_starting() {
        let mut recorder = MovementRecorder::default();
        assert_eq!(
            recorder.start(qf_sim::recording::MapIdentity::default(), None, None),
            RecorderEvent::NeedWalkMode
        );
        assert!(!recorder.is_recording());
    }

    #[test]
    fn starts_and_reports_tick_count() {
        let mut recorder = MovementRecorder::default();
        let state = PmoveState::new(qf_math::Vec3::ZERO);
        assert_eq!(
            recorder.start(
                qf_sim::recording::MapIdentity::default(),
                Some(state),
                Some(PathBuf::from("test.qfrec"))
            ),
            RecorderEvent::Started
        );
        assert_eq!(recorder.push_ticks(&[]), RecorderEvent::TickCount(0));
    }

    #[test]
    fn default_path_is_a_qfrec_file() {
        let path = default_recording_path();
        assert_eq!(
            path.extension().and_then(|extension| extension.to_str()),
            Some("qfrec")
        );
    }

    #[test]
    fn started_recording_round_trips_the_complete_initial_pmove_state() {
        use std::sync::atomic::{AtomicU64, Ordering};

        struct RecordingFile(PathBuf);

        impl Drop for RecordingFile {
            fn drop(&mut self) {
                let _ = std::fs::remove_file(&self.0);
            }
        }

        static NEXT_FILE_ID: AtomicU64 = AtomicU64::new(0);
        let path = std::env::temp_dir().join(format!(
            "qf-client-recording-test-{}-{}.qfrec",
            std::process::id(),
            NEXT_FILE_ID.fetch_add(1, Ordering::Relaxed)
        ));
        let _file = RecordingFile(path.clone());

        let mut initial = PmoveState::new(qf_math::Vec3::new(1.25, -2.5, 64.75));
        initial.velocity = qf_math::Vec3::new(321.5, -98.25, 17.75);
        initial.flags =
            qf_sim::movement::pmove::PMF_ON_GROUND | qf_sim::movement::pmove::PMF_DASHING;
        initial.pm_time = 17;
        initial.gravity = 925;
        initial.delta_angles = [128, -256, 512];
        initial.view_angles = qf_math::Vec3::new(-8.5, 147.25, 2.0);
        initial.stats.features = 0x1234;
        initial.stats.no_user_control = 2;
        initial.stats.knockback = 3;
        initial.stats.crouch_time = 4;
        initial.stats.zoom_time = 5;
        initial.stats.dash_time = 6;
        initial.stats.wall_jump_time = 7;
        initial.stats.no_auto_attack = 8;
        initial.stats.stun = 9;
        initial.stats.max_speed = 320;
        initial.stats.jump_speed = 270;
        initial.stats.dash_speed = 500;
        initial.stats.forward_time = 11;
        initial.stats.crouch_slide_time = 12;

        let mut recorder = MovementRecorder::default();
        assert_eq!(
            recorder.start(
                qf_sim::recording::MapIdentity::default(),
                Some(initial),
                Some(path.clone()),
            ),
            RecorderEvent::Started,
        );
        assert_eq!(recorder.path(), Some(&path));
        assert_eq!(recorder.stop_recording(), RecorderEvent::Saved);

        let text = std::fs::read_to_string(path).unwrap();
        let recording = Recording::from_text(&text).unwrap();
        assert_eq!(recording.initial.state, initial);
    }

    #[test]
    fn generation_is_cleared_when_recording_stops() {
        struct RecordingFile(PathBuf);
        impl Drop for RecordingFile {
            fn drop(&mut self) {
                let _ = std::fs::remove_file(&self.0);
            }
        }

        static NEXT_FILE_ID: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
        let mut recorder = MovementRecorder::default();
        let generation = SpawnCount(std::num::NonZeroU32::new(1).unwrap());
        let path = std::env::temp_dir().join(format!(
            "qf-client-generation-recording-{}-{}.qfrec",
            std::process::id(),
            NEXT_FILE_ID.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
        ));
        let _file = RecordingFile(path.clone());
        assert_eq!(
            recorder.start_for_generation(
                MapIdentity::default(),
                Some(PmoveState::new(qf_math::Vec3::new(1.0, 2.0, 3.0))),
                Some(path),
                generation,
            ),
            RecorderEvent::Started
        );
        assert_eq!(recorder.spawn_count(), Some(generation));
        let _ = recorder.stop();
        assert_eq!(recorder.spawn_count(), None);
    }
}
