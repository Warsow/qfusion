use qf_math::{Bounds, Vec3};

use super::MapEntities;
use crate::entities::{BombObjectiveState, BombSiteSpec, DueTimer, ScheduledTimerSpec};
use crate::entities::{BrushModels, MoverWorld, movers};
use crate::movement::pmove::{CONTENTS_SOLID, PmoveWorld};

impl MapEntities {
    #[doc(hidden)]
    pub fn bomb_objective(&self) -> Option<&BombObjectiveState> {
        self.bomb_objective.as_ref()
    }
    #[doc(hidden)]
    pub fn reset_bomb(&mut self) {
        self.bomb_objective = Some(BombObjectiveState::default());
    }
    #[doc(hidden)]
    pub fn clear_bomb_objective(&mut self) {
        self.bomb_objective = None;
    }
    #[doc(hidden)]
    pub fn set_bomb_objective(&mut self, bomb: BombObjectiveState) {
        self.bomb_objective = Some(bomb);
    }
    #[doc(hidden)]
    pub fn update_bomb_objective<R>(&mut self, f: impl FnOnce(&mut BombObjectiveState) -> R) -> R {
        f(self
            .bomb_objective
            .get_or_insert_with(BombObjectiveState::default))
    }

    #[doc(hidden)]
    pub fn clear_bomb_sites(&mut self) {
        self.bomb_sites.clear();
    }
    #[doc(hidden)]
    pub fn add_bomb_site(&mut self, spec: BombSiteSpec) -> Option<u8> {
        let index = (0..=u8::MAX).find(|index| !self.bomb_sites.contains_key(index))?;
        self.bomb_sites.insert(index, spec);
        Some(index)
    }
    #[doc(hidden)]
    pub fn bomb_sites(&self) -> Vec<BombSiteSpec> {
        self.bomb_sites.values().cloned().collect()
    }
    #[doc(hidden)]
    pub fn bomb_site(&self, index: u8) -> Option<BombSiteSpec> {
        self.bomb_sites.get(&index).cloned()
    }
    #[doc(hidden)]
    pub fn bomb_site_count(&self) -> usize {
        self.bomb_sites.len()
    }
    #[doc(hidden)]
    pub fn bomb_site_letter(&self, index: u8) -> Option<&str> {
        self.bomb_sites.get(&index).map(|site| site.letter.as_str())
    }
    #[doc(hidden)]
    pub fn find_plant_site(
        &self,
        collision: &dyn PmoveWorld,
        models: &dyn BrushModels,
        player_origin: Vec3,
    ) -> Option<usize> {
        let world = MoverWorld::new(
            collision,
            models,
            &self.world.resource::<movers::MoverPoseCache>().poses,
        );
        let player_bounds = Bounds::at(
            player_origin,
            Vec3::new(-16.0, -16.0, -24.0),
            Vec3::new(16.0, 16.0, 40.0),
        );
        self.bomb_sites.iter().find_map(|(&index, site)| {
            let overlaps = if site.triggers.is_empty() {
                site.indicator.distance(player_origin) <= 400.0
                    && world
                        .trace(
                            site.indicator + Vec3::new(0.0, 0.0, 96.0),
                            Vec3::ZERO,
                            Vec3::ZERO,
                            player_origin,
                            CONTENTS_SOLID,
                        )
                        .fraction
                        >= 1.0
            } else {
                site.triggers
                    .iter()
                    .any(|trigger| trigger.intersects(&player_bounds))
            };
            overlaps.then_some(usize::from(index))
        })
    }
    /// Legacy-only compatibility no-op; generic timers and simulation state are untouched.
    #[doc(hidden)]
    pub fn clear_timers(&mut self) {}
    /// Legacy-only compile stub; objective timers are no longer ECS state.
    #[doc(hidden)]
    pub fn schedule_timer(&mut self, mut spec: ScheduledTimerSpec) -> u32 {
        let id = self.legacy_timer_id;
        self.legacy_timer_id = self
            .legacy_timer_id
            .checked_add(1)
            .expect("legacy timer id overflow");
        spec.id = id;
        id
    }
    /// Legacy-only compile stub. Generic timer events are drained separately.
    #[doc(hidden)]
    pub fn take_due_timers(&mut self) -> Vec<DueTimer> {
        Vec::new()
    }
    #[doc(hidden)]
    pub fn schedule_explosion_timer(
        &mut self,
        _due_ms: i64,
        _origin: Vec3,
        _radius: f64,
        _damage: f64,
        _mover_lump: Option<usize>,
    ) -> u32 {
        let id = self.legacy_timer_id;
        self.legacy_timer_id = self
            .legacy_timer_id
            .checked_add(1)
            .expect("legacy timer id overflow");
        id
    }
}
