//! Movement recording lifecycle, independent of HUD types.

use std::path::PathBuf;

use qf_sim::movement::pmove::PmoveState;
use qf_sim::movement::walk::TickLogEntry;
use qf_sim::recording::{MapIdentity, Recorder};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum RecorderEvent {
    Started,
    NeedWalkMode,
    TickCount(usize),
    Saved,
    SaveFailed,
}

#[derive(Default)]
pub struct MovementRecorder {
    recorder: Option<Recorder>,
    path: Option<PathBuf>,
}

impl MovementRecorder {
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

    pub fn is_recording(&self) -> bool {
        self.recorder.is_some()
    }

    pub fn tick_count(&self) -> usize {
        self.recorder
            .as_ref()
            .map(Recorder::tick_count)
            .unwrap_or(0)
    }

    pub fn start_recording(
        &mut self,
        map: MapIdentity,
        initial: PmoveState,
        path: Option<PathBuf>,
    ) -> RecorderEvent {
        self.start(map, Some(initial), path)
    }

    pub fn collect_recorded_ticks(&mut self, entries: &[TickLogEntry]) -> RecorderEvent {
        self.push_ticks(entries)
    }

    pub fn stop_recording(&mut self) -> RecorderEvent {
        self.stop()
    }

    pub fn push_ticks(&mut self, entries: &[TickLogEntry]) -> RecorderEvent {
        if let Some(recorder) = &mut self.recorder {
            for entry in entries {
                recorder.push(entry);
            }
        }
        RecorderEvent::TickCount(self.tick_count())
    }

    pub fn push_tick(&mut self, entry: &TickLogEntry) -> RecorderEvent {
        self.push_ticks(std::slice::from_ref(entry))
    }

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

    pub fn path(&self) -> Option<&PathBuf> {
        self.path.as_ref()
    }
}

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
