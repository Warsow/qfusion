//! Pure, ordered ECS systems for weapon state, firing, and projectiles.

mod fire;
mod projectiles;
#[cfg(test)]
mod tests;

use bevy_ecs::prelude::*;
use qf_content::assets::paths::{models, sounds};

use crate::combat::firing::{PlayerInput, Projectile, WeaponEvent};
use crate::combat::weapons::WeaponId;

use super::components::{Alive, Damageable, EnemyId, Health, Hitbox, Knockback, Slot};

pub(super) use fire::step_weapon_state_and_fire;
pub(super) use projectiles::{apply_knockback, step_projectiles};

#[derive(Component, Clone, Copy, Debug, Default, PartialEq)]
pub(super) struct WeaponCmd(pub PlayerInput);

#[derive(Component, Clone, Debug, PartialEq)]
pub(super) struct Shot(pub Projectile);

#[derive(Component, Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct ShotAssets {
    pub model: &'static str,
    pub optional_model: bool,
    pub loop_sound: Option<&'static str>,
}

impl ShotAssets {
    pub(super) fn for_weapon(weapon: WeaponId) -> Option<Self> {
        let (model, optional_model, loop_sound) = match weapon {
            WeaponId::Gunblade => (models::PROJECTILE_GUNBLADE, false, None),
            WeaponId::GrenadeLauncher => (models::PROJECTILE_GRENADE, false, None),
            WeaponId::RocketLauncher => {
                (models::PROJECTILE_ROCKET, false, Some(sounds::ROCKET_FLY))
            }
            WeaponId::Plasmagun => (models::PROJECTILE_PLASMA, false, Some(sounds::PLASMA_FLY)),
            WeaponId::Shockwave => (models::PROJECTILE_SHOCKWAVE, true, None),
            _ => return None,
        };
        Some(Self {
            model,
            optional_model,
            loop_sound,
        })
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct ProjectileView {
    pub projectile: Projectile,
    pub model: &'static str,
    pub optional_model: bool,
    pub loop_sound: Option<&'static str>,
}

#[derive(Resource, Default)]
pub(super) struct ShotIds(pub u32);

#[derive(Resource, Default)]
pub(super) struct PendingShots(pub Vec<Projectile>);

pub(super) type TargetQueryData = (
    Entity,
    &'static Hitbox,
    Option<&'static Slot>,
    Option<&'static EnemyId>,
    &'static mut Health,
    &'static mut Alive,
    &'static mut Damageable,
    Option<&'static mut Knockback>,
);
pub(super) type TargetQueryFilter = Or<(With<Slot>, With<EnemyId>)>;
pub(super) type ShotQueryData = (Entity, &'static mut Shot);
pub(super) type ShotQueryFilter = (Without<Slot>, Without<EnemyId>);
pub(super) type ShotQuery<'w, 's> = Query<'w, 's, ShotQueryData, ShotQueryFilter>;
pub(super) type TargetQuery<'w, 's> = Query<'w, 's, TargetQueryData, TargetQueryFilter>;

pub(super) fn install(world: &mut World) {
    world.init_resource::<ShotIds>();
    world.init_resource::<PendingShots>();
}

pub(super) fn shots(world: &World) -> Vec<Projectile> {
    projectile_views(world)
        .into_iter()
        .map(|view| view.projectile)
        .collect()
}

pub(super) fn projectile_views(world: &World) -> Vec<ProjectileView> {
    let Some(mut query) = world.try_query::<(&Shot, &ShotAssets)>() else {
        return Vec::new();
    };
    let mut shots: Vec<_> = query
        .iter(world)
        .map(|(shot, assets)| ProjectileView {
            projectile: shot.0.clone(),
            model: assets.model,
            optional_model: assets.optional_model,
            loop_sound: assets.loop_sound,
        })
        .collect();
    shots.sort_unstable_by_key(|view| view.projectile.id);
    shots
}

#[allow(clippy::extend_with_drain)]
pub(super) fn take_events_into(world: &mut World, out: &mut Vec<WeaponEvent>) {
    out.extend(
        world
            .resource_mut::<super::components::Outbox>()
            .weapons
            .drain(..),
    );
}

pub(super) fn take_events(world: &mut World) -> Vec<WeaponEvent> {
    std::mem::take(&mut world.resource_mut::<super::components::Outbox>().weapons)
}
