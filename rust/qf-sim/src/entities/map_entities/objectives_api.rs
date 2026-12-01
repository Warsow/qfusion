use qf_math::{Bounds, Vec3};

use crate::movement::pmove::{CONTENTS_SOLID, PmoveWorld};

use super::super::objectives::{
    ActiveTimerCount, BombObjective, BombObjectiveState, BombSiteComp, BombSiteSpec, DueTimer,
    DueTimers, ScheduledTimerComp, ScheduledTimerSpec, SiteIndex, TimerId, TimerIds,
};
use super::MapEntities;
use crate::entities::{BrushModels, MoverWorld, movers};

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

    pub fn bomb_site_count(&self) -> usize {
        self.world
            .try_query::<&SiteIndex>()
            .map_or(0, |mut query| query.iter(&self.world).count())
    }

    pub fn bomb_site_letter(&self, index: u8) -> Option<&str> {
        let mut query = self.world.try_query::<(&SiteIndex, &BombSiteComp)>()?;
        query
            .iter(&self.world)
            .find(|(site_index, _)| site_index.0 == index)
            .map(|(_, site)| site.0.letter.as_str())
    }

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

    pub fn schedule_timer(&mut self, mut spec: ScheduledTimerSpec) -> u32 {
        let id = self.world.resource::<TimerIds>().0;
        self.world.resource_mut::<TimerIds>().0 = id.checked_add(1).expect("timer id overflow");
        spec.id = id;
        self.world.spawn((TimerId(id), ScheduledTimerComp(spec)));
        self.world.resource_mut::<ActiveTimerCount>().0 += 1;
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
