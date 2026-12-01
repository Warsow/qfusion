use std::collections::BTreeMap;

use qf_content::assets::EntityModelReference;
use qf_math::Vec3;

use super::MapEntities;
use crate::entities::components::{
    Alive, Damageable, EnemyId, EntityAssets, EntitySkin, EntityVisible, Health, Hitbox, MaxHealth,
    Placement,
};
use crate::movement::pmove::{PLAYER_STAND_MAXS, PLAYER_STAND_MINS};

impl MapEntities {
    pub fn set_enemy(&mut self, id: u32, spec: impl Into<crate::entities::EnemySpec>) -> bool {
        let mut spec = spec.into();
        spec.model.model = spec.model.model.trim().to_owned();
        spec.skin = spec
            .skin
            .map(|skin| skin.trim().to_owned())
            .filter(|skin| !skin.is_empty());
        let model_path = spec.model.model.to_ascii_lowercase();
        let iqm = model_path.ends_with(".iqm");
        let md3 = model_path.ends_with(".md3");
        if !spec.origin[0].is_finite()
            || !spec.origin[1].is_finite()
            || !spec.origin[2].is_finite()
            || !spec.yaw_degrees.is_finite()
            || !spec.health.is_finite()
            || (!iqm && !md3)
            || (md3 && spec.skin.is_some())
            || spec
                .skin
                .as_deref()
                .is_some_and(|skin| !skin.to_ascii_lowercase().ends_with(".skin"))
        {
            return false;
        }

        let health = spec.health.max(0.0);
        let alive = health > 0.0;
        let existing = self
            .world
            .query::<(bevy_ecs::entity::Entity, &EnemyId)>()
            .iter(&self.world)
            .find_map(|(entity, enemy)| (enemy.0 == id).then_some(entity));
        let bundle = (
            EnemyId(id),
            Placement {
                origin: spec.origin,
                angles: Vec3::new(0.0, spec.yaw_degrees, 0.0),
            },
            Hitbox {
                origin: spec.origin,
                mins: PLAYER_STAND_MINS,
                maxs: PLAYER_STAND_MAXS,
            },
            Health(health),
            MaxHealth(health),
            Alive(alive),
            Damageable(alive),
            EntityVisible(true),
            EntityAssets {
                models: vec![spec.model],
                has_origin: true,
            },
            EntitySkin(spec.skin),
        );
        match existing {
            Some(entity) => {
                self.world.entity_mut(entity).insert(bundle);
            }
            None => {
                self.world.spawn(bundle);
            }
        }
        true
    }

    /// Convenience for the default Viciious model and skin.
    pub fn set_enemy_at(&mut self, id: u32, origin: Vec3, yaw_degrees: f32, health: f32) -> bool {
        self.set_enemy(
            id,
            crate::entities::EnemySpec::player(origin, yaw_degrees, health),
        )
    }

    /// Convenience for an explicit model and optional skin.
    pub fn set_enemy_with_model(
        &mut self,
        id: u32,
        origin: Vec3,
        yaw_degrees: f32,
        health: f32,
        model: EntityModelReference,
        skin: Option<String>,
    ) -> bool {
        self.set_enemy(
            id,
            crate::entities::EnemySpec::with_model(origin, yaw_degrees, health, model, skin),
        )
    }

    /// Removes an enemy by stable ID.
    pub fn clear_enemy(&mut self, id: u32) -> bool {
        let existing = self
            .world
            .query::<(bevy_ecs::entity::Entity, &EnemyId)>()
            .iter(&self.world)
            .find_map(|(entity, enemy)| (enemy.0 == id).then_some(entity));
        match existing {
            Some(entity) => {
                self.world.despawn(entity);
                true
            }
            None => false,
        }
    }

    /// Changes presentation visibility without changing combat damageability.
    pub fn set_enemy_visible(&mut self, id: u32, visible: bool) -> bool {
        let existing = self
            .world
            .query::<(bevy_ecs::entity::Entity, &EnemyId)>()
            .iter(&self.world)
            .find_map(|(entity, enemy)| (enemy.0 == id).then_some(entity));
        let Some(entity) = existing else {
            return false;
        };
        self.world.entity_mut(entity).insert(EntityVisible(visible));
        true
    }

    pub fn has_enemies(&self) -> bool {
        self.world
            .try_query::<&EnemyId>()
            .is_some_and(|mut query| query.iter(&self.world).next().is_some())
    }

    pub fn enemy_healths(&self) -> BTreeMap<u32, f32> {
        let Some(mut query) = self.world.try_query::<(&EnemyId, &Health)>() else {
            return BTreeMap::new();
        };
        query
            .iter(&self.world)
            .map(|(id, health)| (id.0, health.0))
            .collect()
    }

    pub fn enemy_health(&self, id: u32) -> Option<f32> {
        let mut query = self.world.try_query::<(&EnemyId, &Health)>()?;
        query
            .iter(&self.world)
            .find_map(|(enemy, combat)| (enemy.0 == id).then_some(combat.0))
    }

    pub fn enemy_alive(&self, id: u32) -> bool {
        let Some(mut query) = self.world.try_query::<(&EnemyId, &Alive)>() else {
            return false;
        };
        query
            .iter(&self.world)
            .find_map(|(enemy, alive)| (enemy.0 == id).then_some(alive.0))
            .unwrap_or(false)
    }

    /// Applies script-originated damage; unknown, dead, or inactive enemies are unchanged.
    pub fn apply_enemy_damage(&mut self, id: u32, amount: f32) -> Option<f32> {
        if !amount.is_finite() {
            return self.enemy_health(id);
        }
        let existing = self
            .world
            .query::<(bevy_ecs::entity::Entity, &EnemyId)>()
            .iter(&self.world)
            .find_map(|(entity, enemy)| (enemy.0 == id).then_some(entity));
        let entity = existing?;
        let damageable = self.world.get::<Damageable>(entity)?.0;
        let alive = self.world.get::<Alive>(entity)?.0;
        let health = self.world.get::<Health>(entity)?.0;
        if !damageable || !alive || health <= 0.0 || amount <= 0.0 {
            return Some(health);
        }
        let health = (health - amount).max(0.0);
        self.world.get_mut::<Health>(entity)?.0 = health;
        if health <= 0.0 {
            self.world.get_mut::<Alive>(entity)?.0 = false;
            self.world.get_mut::<Damageable>(entity)?.0 = false;
        }
        Some(health)
    }

    /// All static enemies in deterministic stable-ID order, including hidden/dead enemies.
    pub fn enemies(&self) -> Vec<crate::entities::EnemyView> {
        let Some(mut query) = self.world.try_query::<(
            &EnemyId,
            &Placement,
            &Health,
            &MaxHealth,
            &Alive,
            &EntityVisible,
            &EntityAssets,
            &EntitySkin,
        )>() else {
            return Vec::new();
        };
        let mut enemies: Vec<_> = query
            .iter(&self.world)
            .map(
                |(id, placement, health, max_health, alive, visible, assets, skin)| {
                    crate::entities::EnemyView {
                        id: id.0,
                        origin: placement.origin,
                        yaw_degrees: placement.angles[1],
                        health: health.0,
                        max_health: max_health.0,
                        alive: alive.0,
                        visible: visible.0,
                        model: assets.models[0].clone(),
                        skin: skin.0.clone(),
                    }
                },
            )
            .collect();
        enemies.sort_unstable_by_key(|enemy| enemy.id);
        enemies
    }
}
