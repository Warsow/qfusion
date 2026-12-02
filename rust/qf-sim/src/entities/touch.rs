use super::{BrushModels, MapEntities};
use crate::movement::pmove::{PmoveState, PmoveTouch, PredictedEvent, TouchContext};

/// [`PmoveTouch`] adapter for applying map-trigger touches in a movement tick.
///
/// The adapter binds a mutable [`MapEntities`] world and brush-model provider
/// to the supplied level time. It is created by
/// [`MapEntities::player_touch`] and is intended for one ongoing `pmove` call.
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
