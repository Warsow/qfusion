use qf_math::{Bounds, Vec3};

use crate::movement::pmove::{CONTENTS_SOLID, PmoveWorld};

use super::super::objectives::{
    ActiveTimerCount, BombObjective, BombObjectiveState, BombSiteComp, BombSiteSpec, DueTimer,
    DueTimers, ScheduledTimerComp, ScheduledTimerSpec, SiteIndex, TimerId, TimerIds,
};
use super::MapEntities;
use crate::entities::{BrushModels, MoverWorld, movers};

impl MapEntities {
    /// Returns the current bomb objective state, or `None` if no objective exists.
    pub fn bomb_objective(&self) -> Option<&BombObjectiveState> {
        self.world.resource::<BombObjective>().0.as_ref()
    }

    /// Resets the bomb objective to a default bomb state.
    ///
    /// The public bomb presentation model is synchronized immediately.
    pub fn reset_bomb(&mut self) {
        self.world.resource_mut::<BombObjective>().0 = Some(BombObjectiveState::default());
        super::super::objectives::sync_bomb_world_model_immediate(&mut self.world);
    }

    /// Removes the bomb objective and any public dynamic bomb model.
    pub fn clear_bomb_objective(&mut self) {
        self.world.resource_mut::<BombObjective>().0 = None;
        super::super::objectives::sync_bomb_world_model_immediate(&mut self.world);
    }

    /// Replaces the complete bomb objective state and synchronizes its model.
    pub fn set_bomb_objective(&mut self, bomb: BombObjectiveState) {
        self.world.resource_mut::<BombObjective>().0 = Some(bomb);
        super::super::objectives::sync_bomb_world_model_immediate(&mut self.world);
    }

    /// Mutates the bomb state in place and returns the closure's result.
    ///
    /// If no objective exists, the closure receives a default state and creates
    /// the objective resource. The dynamic presentation model is synchronized
    /// after the closure, even if it makes no change.
    pub fn update_bomb_objective<R>(&mut self, f: impl FnOnce(&mut BombObjectiveState) -> R) -> R {
        let result = {
            let mut resource = self.world.resource_mut::<BombObjective>();
            let state = resource.0.get_or_insert_with(BombObjectiveState::default);
            f(state)
        };
        super::super::objectives::sync_bomb_world_model_immediate(&mut self.world);
        result
    }

    /// Removes every registered bomb-plant site.
    pub fn clear_bomb_sites(&mut self) {
        let sites: Vec<_> = self
            .world
            .query::<(bevy_ecs::prelude::Entity, &SiteIndex)>()
            .iter(&self.world)
            .map(|(entity, _)| entity)
            .collect();
        for entity in sites {
            self.world.despawn(entity);
        }
    }

    /// Registers a bomb site and returns its lowest available `u8` index.
    ///
    /// Existing indices are not reused until the entity is removed. `None` is
    /// returned if all 256 index values are already occupied.
    pub fn add_bomb_site(&mut self, spec: BombSiteSpec) -> Option<u8> {
        let existing: Vec<_> = self
            .world
            .query::<&SiteIndex>()
            .iter(&self.world)
            .map(|index| index.0)
            .collect();
        let index = (0..=u8::MAX).find(|candidate| !existing.contains(candidate))?;
        self.world.spawn((SiteIndex(index), BombSiteComp(spec)));
        Some(index)
    }

    /// Returns all registered bomb-site specifications in ascending index order.
    pub fn bomb_sites(&self) -> Vec<BombSiteSpec> {
        let Some(mut query) = self.world.try_query::<(&SiteIndex, &BombSiteComp)>() else {
            return Vec::new();
        };
        let mut sites: Vec<_> = query
            .iter(&self.world)
            .map(|(index, site)| (index.0, site.0.clone()))
            .collect();
        sites.sort_unstable_by_key(|(index, _)| *index);
        sites.into_iter().map(|(_, site)| site).collect()
    }

    /// Returns the specification for a registered bomb-site index.
    pub fn bomb_site(&self, index: u8) -> Option<BombSiteSpec> {
        let mut query = self.world.try_query::<(&SiteIndex, &BombSiteComp)>()?;
        query
            .iter(&self.world)
            .find(|(site_index, _)| site_index.0 == index)
            .map(|(_, site)| site.0.clone())
    }

    /// Returns the number of registered bomb sites.
    pub fn bomb_site_count(&self) -> usize {
        self.world
            .try_query::<&SiteIndex>()
            .map_or(0, |mut query| query.iter(&self.world).count())
    }

    /// Returns the display letter for a registered bomb-site index.
    pub fn bomb_site_letter(&self, index: u8) -> Option<&str> {
        let mut query = self.world.try_query::<(&SiteIndex, &BombSiteComp)>()?;
        query
            .iter(&self.world)
            .find(|(site_index, _)| site_index.0 == index)
            .map(|(_, site)| site.0.letter.as_str())
    }

    /// Finds the lowest-index plant site overlapping `player_origin`.
    ///
    /// A site with trigger bounds uses player-AABB overlap. A site without
    /// explicit bounds uses a 400-unit indicator radius and a trace from above
    /// the indicator to the player; movers are included in the collision world.
    /// The result is an index suitable for [`Self::bomb_site`].
    pub fn find_plant_site(
        &self,
        collision: &dyn PmoveWorld,
        models: &dyn BrushModels,
        player_origin: Vec3,
    ) -> Option<usize> {
        let mut sites = self.world.try_query::<(&SiteIndex, &BombSiteComp)>()?;
        let poses = &self.world.resource::<movers::MoverPoseCache>().poses;
        let world = MoverWorld::new(collision, models, poses);
        let player_bounds = Bounds::at(
            player_origin,
            Vec3::new(-16.0, -16.0, -24.0),
            Vec3::new(16.0, 16.0, 40.0),
        );
        let mut previous = None;
        loop {
            let (index, site) = sites
                .iter(&self.world)
                .filter(|(site_index, _)| previous.is_none_or(|previous| site_index.0 > previous))
                .min_by_key(|(site_index, _)| site_index.0)?;
            previous = Some(index.0);
            let spec = &site.0;
            let overlaps = if spec.triggers.is_empty() {
                spec.indicator.distance(player_origin) <= 400.0
                    && world
                        .trace(
                            spec.indicator + Vec3::new(0.0, 0.0, 96.0),
                            Vec3::ZERO,
                            Vec3::ZERO,
                            player_origin,
                            CONTENTS_SOLID,
                        )
                        .fraction
                        >= 1.0
            } else {
                spec.triggers
                    .iter()
                    .any(|trigger| trigger.intersects(&player_bounds))
            };
            if overlaps {
                return Some(usize::from(index.0));
            }
        }
    }

    /// Removes all scheduled objective timers and resets their ID and due queues.
    pub fn clear_timers(&mut self) {
        let timers: Vec<_> = self
            .world
            .query::<(bevy_ecs::prelude::Entity, &TimerId)>()
            .iter(&self.world)
            .map(|(entity, _)| entity)
            .collect();
        for entity in timers {
            self.world.despawn(entity);
        }
        self.world.resource_mut::<TimerIds>().0 = 0;
        self.world.resource_mut::<DueTimers>().0.clear();
        self.world.resource_mut::<ActiveTimerCount>().0 = 0;
    }

    /// Schedules an objective timer and returns its stable monotonically
    /// increasing ID.
    ///
    /// The supplied timer's `id` field is overwritten. IDs overflow as a
    /// panic rather than wrapping; timers with due times become due in
    /// ascending due-time and ID order.
    ///
    /// # Panics
    ///
    /// Panics if assigning the next timer ID would exceed `u32::MAX`.
    pub fn schedule_timer(&mut self, mut spec: ScheduledTimerSpec) -> u32 {
        let id = self.world.resource::<TimerIds>().0;
        self.world.resource_mut::<TimerIds>().0 = id.checked_add(1).expect("timer id overflow");
        spec.id = id;
        self.world.spawn((TimerId(id), ScheduledTimerComp(spec)));
        self.world.resource_mut::<ActiveTimerCount>().0 += 1;
        id
    }

    /// Removes and returns timers whose due processing has already completed.
    pub fn take_due_timers(&mut self) -> Vec<DueTimer> {
        std::mem::take(&mut self.world.resource_mut::<DueTimers>().0)
    }

    /// Schedules a synthetic `"explosion"` timer and returns its timer ID.
    ///
    /// The origin, radius and damage are copied into the timer. When due,
    /// callers can drain it with [`Self::take_due_timers`] and apply the
    /// optional mover-lump destruction themselves.
    pub fn schedule_explosion_timer(
        &mut self,
        due_ms: i64,
        origin: Vec3,
        radius: f64,
        damage: f64,
        mover_lump: Option<usize>,
    ) -> u32 {
        self.schedule_timer(ScheduledTimerSpec {
            id: 0,
            due_ms,
            kind: "explosion".into(),
            origin,
            radius,
            damage,
            mover_lump,
        })
    }
}
