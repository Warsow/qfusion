use std::fmt::Write as _;

use crate::recording::{Recording, TickResult};

use super::{Cause, Comparison, Tolerances};

/// Everything the report writers need.
pub struct Report<'a> {
    pub recording: &'a Recording,
    pub recording_name: &'a str,
    pub legacy_description: &'a str,
    pub rust: &'a [TickResult],
    pub legacy: &'a [TickResult],
    pub comparison: &'a Comparison,
    pub tolerances: &'a Tolerances,
    pub cause: Option<&'a Cause>,
    /// First tick where the Rust replay differs from the Rust results stored in the file.
    pub replay_mismatch: Option<usize>,
    pub trigger_ticks: usize,
    pub window: usize,
}

impl Report<'_> {
    pub fn passed(&self) -> bool {
        self.comparison.passed() && self.replay_mismatch.is_none()
    }

    pub fn to_markdown(&self) -> String {
        let c = self.comparison;
        let t = self.tolerances;
        let mut out = String::new();
        let _ = writeln!(out, "# Movement comparison: {}\n", self.recording_name);
        let _ = writeln!(
            out,
            "**Result: {}**\n",
            if self.passed() { "PASS" } else { "FAIL" }
        );
        let _ = writeln!(out, "| | |\n|---|---|");
        let _ = writeln!(
            out,
            "| Map | {} (`{}`) |",
            self.recording.map.name, self.recording.map.entry
        );
        let _ = writeln!(
            out,
            "| Map FNV-1a64 | `{:016x}` |",
            self.recording.map.fnv1a64
        );
        let _ = writeln!(out, "| Recorded by | {} |", self.recording.generator);
        let _ = writeln!(
            out,
            "| Ticks | {} at {} Hz |",
            self.recording.ticks.len(),
            self.recording.tick_rate_hz
        );
        let _ = writeln!(out, "| Reference | {} |", self.legacy_description);
        let _ = writeln!(
            out,
            "| Tolerances | position {} / velocity {} / view height {} / step {} units; flags, timers, grounded, events and touches exact |",
            t.position, t.velocity, t.view_height, t.step
        );
        let _ = writeln!(
            out,
            "| Trigger ticks resynced to the recording | {} |\n",
            self.trigger_ticks
        );

        let _ = writeln!(out, "## Rust replay determinism\n");
        match self.replay_mismatch {
            None => {
                let _ = writeln!(
                    out,
                    "The headless Rust replay reproduces the recorded per-tick state bit for bit.\n"
                );
            }
            Some(tick) => {
                let _ = writeln!(
                    out,
                    "**The Rust replay differs from the recorded Rust state at tick {tick}.** The recording was made by a different engine build or is corrupt; the legacy comparison below is against the replay.\n"
                );
            }
        }

        let _ = writeln!(out, "## Rust vs legacy\n");
        if let Some((rust, legacy)) = c.length_mismatch {
            let _ = writeln!(
                out,
                "**Tick count mismatch:** rust {rust}, legacy {legacy}.\n"
            );
        }
        match c.first_divergence() {
            None => {
                let _ = writeln!(
                    out,
                    "No divergence over {} ticks. Largest position error {:.6}, largest velocity error {:.6}.\n",
                    c.diffs.len(),
                    c.max_position_error(),
                    c.max_velocity_error()
                );
            }
            Some(first) => {
                let names: Vec<_> = first.fields.iter().map(|f| f.name()).collect();
                let i = first.tick;
                let _ = writeln!(
                    out,
                    "**First divergence at tick {i}** ({}): {}.\n",
                    self.recording_tick_time(i),
                    names.join(", ")
                );
                let _ = writeln!(out, "| | Rust | Legacy |\n|---|---|---|");
                let _ = writeln!(
                    out,
                    "| position | {:?} | {:?} |",
                    self.rust[i].origin, self.legacy[i].origin
                );
                let _ = writeln!(
                    out,
                    "| velocity | {:?} | {:?} |",
                    self.rust[i].velocity, self.legacy[i].velocity
                );
                let _ = writeln!(
                    out,
                    "| grounded | {} | {} |",
                    self.rust[i].grounded, self.legacy[i].grounded
                );
                let _ = writeln!(
                    out,
                    "| flags | {:#x} | {:#x} |",
                    self.rust[i].flags, self.legacy[i].flags
                );
                let _ = writeln!(
                    out,
                    "| events | {:?} | {:?} |\n",
                    self.rust[i].events, self.legacy[i].events
                );
                let _ = writeln!(
                    out,
                    "Ticks outside tolerance: {} of {}. Largest position error {:.4}, velocity error {:.4}.\n",
                    c.diverged_ticks(),
                    c.diffs.len(),
                    c.max_position_error(),
                    c.max_velocity_error()
                );
                let _ = writeln!(out, "### Cause\n");
                match self.cause {
                    Some(cause) => {
                        let _ = writeln!(out, "**{}**: {cause}\n", cause.kind());
                    }
                    None => {
                        let _ = writeln!(
                            out,
                            "Not classified (the legacy tool did not supply a trace log).\n"
                        );
                    }
                }
                let _ = writeln!(out, "### Error over time\n");
                let _ = writeln!(
                    out,
                    "| ticks | max position error | max velocity error | ticks out of tolerance |\n|---|---|---|---|"
                );
                for (index, chunk) in c.diffs.chunks(self.window.max(1)).enumerate() {
                    let from = index * self.window.max(1);
                    let to = from + chunk.len() - 1;
                    let pos = chunk.iter().map(|d| d.position_error).fold(0.0, f32::max);
                    let vel = chunk.iter().map(|d| d.velocity_error).fold(0.0, f32::max);
                    let bad = chunk.iter().filter(|d| !d.fields.is_empty()).count();
                    let _ = writeln!(out, "| {from}-{to} | {pos:.4} | {vel:.4} | {bad} |");
                }
                out.push('\n');
            }
        }
        out
    }

    fn recording_tick_time(&self, tick: usize) -> String {
        let hz = self.recording.tick_rate_hz.max(1) as f32;
        format!("t = {:.3} s", (tick + 1) as f32 / hz)
    }

    pub fn to_csv(&self) -> String {
        let mut out = String::from(
            "tick,rust_x,rust_y,rust_z,legacy_x,legacy_y,legacy_z,rust_vx,rust_vy,rust_vz,legacy_vx,legacy_vy,legacy_vz,position_error,velocity_error,rust_grounded,legacy_grounded,mismatch\n",
        );
        for diff in &self.comparison.diffs {
            let (r, l) = (&self.rust[diff.tick], &self.legacy[diff.tick]);
            let names: Vec<_> = diff.fields.iter().map(|f| f.name()).collect();
            let _ = writeln!(
                out,
                "{},{},{},{},{},{},{},{},{},{},{},{},{},{},{},{},{},{}",
                diff.tick,
                r.origin[0],
                r.origin[1],
                r.origin[2],
                l.origin[0],
                l.origin[1],
                l.origin[2],
                r.velocity[0],
                r.velocity[1],
                r.velocity[2],
                l.velocity[0],
                l.velocity[1],
                l.velocity[2],
                diff.position_error,
                diff.velocity_error,
                u8::from(r.grounded),
                u8::from(l.grounded),
                names.join(";"),
            );
        }
        out
    }
}
