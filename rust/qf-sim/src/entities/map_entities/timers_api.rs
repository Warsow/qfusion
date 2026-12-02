use super::MapEntities;
use crate::entities::{FiredSimTimer, SimTimerSpec, TimerId};

impl MapEntities {
    /// Schedules a timer relative to the current level time. Negative delays become zero;
    /// repeat intervals must be positive. Scheduling panics if the timer ID or initial due time
    /// overflows; a repeating timer is removed after its last firing if its next due time
    /// would overflow.
    pub fn schedule_sim_timer(&mut self, spec: SimTimerSpec) -> TimerId {
        super::super::timers::schedule(&mut self.world, spec)
    }
    pub fn cancel_sim_timer(&mut self, id: TimerId) -> bool {
        super::super::timers::cancel(&mut self.world, id)
    }
    pub fn clear_sim_timers(&mut self) {
        super::super::timers::clear(&mut self.world)
    }
    pub fn drain_due_timers(&mut self) -> Vec<FiredSimTimer> {
        super::super::timers::drain(&mut self.world)
    }
}
