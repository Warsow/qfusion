//! Movement recording lifecycle, independent of HUD types.

use std::path::PathBuf;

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
}
