use qf_math::Vec3;

use super::super::objectives::{
    BombObjective, BombObjectiveState, BombSiteComp, BombSiteSpec, DueTimer, DueTimers,
    ScheduledTimerComp, ScheduledTimerSpec, SiteIndex, TimerId, TimerIds,
};
use super::MapEntities;

impl MapEntities {
    pub fn bomb_objective(&self) -> Option<&BombObjectiveState> {
        self.world.resource::<BombObjective>().0.as_ref()
    }

    pub fn reset_bomb(&mut self) {
        self.world.resource_mut::<BombObjective>().0 = Some(BombObjectiveState::default());
        super::super::objectives::sync_bomb_world_model_immediate(&mut self.world);
    }

    pub fn clear_bomb_objective(&mut self) {
        self.world.resource_mut::<BombObjective>().0 = None;
        super::super::objectives::sync_bomb_world_model_immediate(&mut self.world);
    }

    pub fn set_bomb_objective(&mut self, bomb: BombObjectiveState) {
        self.world.resource_mut::<BombObjective>().0 = Some(bomb);
        super::super::objectives::sync_bomb_world_model_immediate(&mut self.world);
    }

    pub fn update_bomb_objective<R>(&mut self, f: impl FnOnce(&mut BombObjectiveState) -> R) -> R {
        let result = {
            let mut resource = self.world.resource_mut::<BombObjective>();
            let state = resource.0.get_or_insert_with(BombObjectiveState::default);
            f(state)
        };
        super::super::objectives::sync_bomb_world_model_immediate(&mut self.world);
        result
    }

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

    pub fn bomb_site(&self, index: u8) -> Option<BombSiteSpec> {
        let mut query = self.world.try_query::<(&SiteIndex, &BombSiteComp)>()?;
        query
            .iter(&self.world)
            .find(|(site_index, _)| site_index.0 == index)
            .map(|(_, site)| site.0.clone())
    }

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
    }

    pub fn schedule_timer(&mut self, mut spec: ScheduledTimerSpec) -> u32 {
        let id = self.world.resource::<TimerIds>().0;
        self.world.resource_mut::<TimerIds>().0 = id.checked_add(1).expect("timer id overflow");
        spec.id = id;
        self.world.spawn((TimerId(id), ScheduledTimerComp(spec)));
        id
    }

    pub fn take_due_timers(&mut self) -> Vec<DueTimer> {
        std::mem::take(&mut self.world.resource_mut::<DueTimers>().0)
    }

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
