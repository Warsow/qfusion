use super::{BrushModels, MapEntities};
use crate::movement::pmove::{PmoveState, PmoveTouch, PredictedEvent, TouchContext};

/// [`PmoveTouch`] adapter for one movement tick.
pub struct PlayerTouch<'a, M: BrushModels> {
    pub(super) entities: &'a mut MapEntities,
    pub(super) models: &'a M,
    pub(super) time_ms: i64,
}

impl<M: BrushModels> PmoveTouch for PlayerTouch<'_, M> {
    fn touch_triggers(
        &mut self,
        state: &mut PmoveState,
        context: &TouchContext,
        events: &mut Vec<PredictedEvent>,
    ) {
        self.entities
            .touch(self.models, self.time_ms, state, context, events);
    }
}
