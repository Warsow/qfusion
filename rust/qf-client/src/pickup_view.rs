#![allow(dead_code)]
//! Client-side pickup presentation shadow used by HUD queries.

use qf_content::bsp::entities::Entity;
use qf_math::Vec3;
use qf_sim::combat::pickups::{PickupEvent, PickupState, Pickups};
use qf_sim::combat::{Player, Team};
use qf_sim::sound::{SoundEvent, sound_for_pickup_event};
use std::time::Duration;

const EYE_HEIGHT: f32 = 30.0;

pub struct PickupView {
    pickups: Pickups,
    player: Player,
    now_ms: f64,
    sounds: Vec<SoundEvent>,
    picked_up_tags: Vec<i32>,
}

impl PickupView {
    pub fn new(lump: &[Entity]) -> Self {
        let (pickups, _) = Pickups::from_entities(lump);
        let mut player = Player::new(Team::Alpha);
        player.alive = true;
        player.give_inventory();
        Self {
            pickups,
            player,
            now_ms: 0.0,
            sounds: Vec::new(),
            picked_up_tags: Vec::new(),
        }
    }

    pub fn update(&mut self, eye: [f32; 3], elapsed: Duration) -> Vec<(usize, bool)> {
        self.now_ms += elapsed.as_secs_f64() * 1000.0;
        let now = self.now_ms as u64;
        self.player.origin = Vec3::new(eye[0], eye[1], eye[2] - EYE_HEIGHT);
        let mut events = self.pickups.update(now);
        events.extend(self.pickups.touch(now, 0, &mut self.player));
        let mut changes = Vec::with_capacity(events.len());
        for event in events {
            if let PickupEvent::PickedUp {
                item, player: 0, ..
            } = event
                && let Some(item) = qf_content::items::item_by_classname(item.def().classname)
            {
                self.picked_up_tags.push(item.tag);
            }
            let (index, visible) = match event {
                PickupEvent::PickedUp { pickup, .. } => (pickup, false),
                PickupEvent::Respawned { pickup, .. } => (pickup, true),
            };
            if let Some(pickup) = self.pickups.get(index) {
                self.sounds
                    .push(sound_for_pickup_event(&event, pickup.origin, 0));
                changes.push((pickup.entity, visible));
            }
        }
        changes
    }

    pub fn take_sounds(&mut self) -> Vec<SoundEvent> {
        std::mem::take(&mut self.sounds)
    }
    pub fn take_picked_up_tags(&mut self) -> Vec<i32> {
        std::mem::take(&mut self.picked_up_tags)
    }

    pub fn active_item_timers(&self) -> Vec<crate::hud_runtime::ItemTimer> {
        self.pickups
            .all()
            .iter()
            .filter_map(|pickup| {
                let PickupState::RespawnAt(at) = pickup.state else {
                    return None;
                };
                let remaining_secs = (at as f64 - self.now_ms).max(0.0) as f32 / 1000.0;
                let def = qf_content::items::item_by_classname(pickup.item.def().classname)?;
                (remaining_secs > 0.0).then_some(crate::hud_runtime::ItemTimer {
                    item_tag: def.tag,
                    remaining_secs,
                    location_id: pickup.entity as i32,
                    team: 0,
                })
            })
            .collect()
    }

    pub fn minimap_items(&self) -> Vec<crate::hud_runtime::HudMiniMapItem> {
        self.pickups
            .all()
            .iter()
            .filter_map(|pickup| {
                if pickup.state != PickupState::Available {
                    return None;
                }
                let def = qf_content::items::item_by_classname(pickup.item.def().classname)?;
                Some(crate::hud_runtime::HudMiniMapItem {
                    origin: pickup.origin,
                    item_tag: def.tag,
                })
            })
            .collect()
    }

    pub fn player_health_armor(&self) -> (i32, i32) {
        (
            self.player.health.round() as i32,
            self.player.armor.round() as i32,
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use qf_content::bsp::entities::parse_entities;

    #[test]
    fn exposes_pickup_hud_data() {
        let entities =
            parse_entities("{ \"classname\" \"item_health_small\" \"origin\" \"0 0 0\" }").unwrap();
        let mut view = PickupView::new(&entities);
        assert_eq!(view.minimap_items().len(), 1);
        view.update([0.0, 0.0, EYE_HEIGHT], Duration::ZERO);
        assert!(!view.take_picked_up_tags().is_empty());
        assert!(!view.active_item_timers().is_empty());
        assert_eq!(view.player_health_armor(), (105, 100));
    }
}
