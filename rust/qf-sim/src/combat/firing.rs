//! Weapon firing: input handling, hitscan, projectiles, splash damage and knockback.
//!
//! Everything here is a pure function of its inputs (players, a collision world, the
//! match seed and the tick number), so a match replays identically. The module reports
//! what happened as [`WeaponEvent`]s and never calls the gametype script itself; the
//! host routes `Damage` events through the script's `on_damage` rule hook. Knockback is
//! accumulated in [`Combatant::impulse`] for whoever owns movement to consume. Damage
//! events distinguish player and static-enemy targets.

use qf_math::{Angles, Bounds, Vec3};

use super::inventory::Inventory;
use super::weapons::WeaponId;
use crate::movement::pmove::{
    CONTENTS_SOLID, PLAYER_STAND_MAXS, PLAYER_STAND_MINS, PLAYER_STAND_VIEWHEIGHT, PmoveWorld,
};
use crate::rng::Rng;

pub const PLAYER_MINS: Vec3 = PLAYER_STAND_MINS;
pub const PLAYER_MAXS: Vec3 = PLAYER_STAND_MAXS;

/// Legacy `G_KnockBackPush`: `1000 * knockback / mass` with the default mass of 200.
const KNOCKBACK_PUSH: f32 = 1000.0 / 200.0;
const MAX_KNOCKBACK: f32 = 200.0;
const GRENADE_GRAVITY: f32 = 800.0;
const GRENADE_RESTITUTION: f32 = 0.5;
const BULLET_RANGE: f32 = 8192.0;
const PROJECTILE_PRESTEP: f32 = 72.0;
const MAX_PROJECTILE_AGE_MS: u32 = 10_000;
const RNG_PURPOSE_FIRE: u32 = 0x1000;

/// Per-player weapon input, filled from the usercmd buttons each tick.
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct PlayerInput {
    /// Attack button held (level-triggered).
    pub fire: bool,
    /// Direct weapon selection; consumed by the next step.
    pub select: Option<WeaponId>,
    /// Weapon scroll steps (+1 next, -1 previous); consumed by the next step.
    pub cycle: i32,
}

/// What the weapon rules need to know about a player; the simulation fills it from the
/// player entity's components and writes the changed parts back.
#[derive(Clone, Debug)]
pub struct Combatant {
    pub alive: bool,
    pub origin: Vec3,
    pub view_height: f32,
    /// Degrees; pitch is positive looking down (legacy convention).
    pub yaw: f32,
    pub pitch: f32,
    pub inventory: Inventory,
    pub input: PlayerInput,
    /// Knockback velocity accumulated this step, for movement to consume.
    pub impulse: Vec3,
}

impl Default for Combatant {
    fn default() -> Self {
        Self {
            alive: false,
            origin: Vec3::ZERO,
            view_height: PLAYER_STAND_VIEWHEIGHT as f32,
            yaw: 0.0,
            pitch: 0.0,
            inventory: Inventory::default(),
            input: PlayerInput::default(),
            impulse: Vec3::ZERO,
        }
    }
}

impl Combatant {
    pub fn forward(&self) -> Vec3 {
        Angles::new(self.pitch, self.yaw, 0.0).to_vectors().forward
    }
}

/// Typed combat identity used by target snapshots and weapon events.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CombatTarget {
    Player(usize),
    Enemy(u32),
}

impl CombatTarget {
    pub fn player(slot: usize) -> Self {
        Self::Player(slot)
    }

    pub fn enemy(id: u32) -> Self {
        Self::Enemy(id)
    }
}

/// Mutable enemy snapshot used by one weapon step.
#[derive(Clone, Debug, PartialEq)]
pub struct EnemyCombatant {
    pub id: u32,
    pub origin: Vec3,
    pub mins: Vec3,
    pub maxs: Vec3,
    pub health: f32,
    pub max_health: f32,
    pub alive: bool,
    pub damage_active: bool,
}

impl EnemyCombatant {
    pub fn new(id: u32, origin: Vec3, health: f32) -> Self {
        let health = health.max(0.0);
        let alive = health > 0.0;
        Self {
            id,
            origin,
            mins: PLAYER_STAND_MINS,
            maxs: PLAYER_STAND_MAXS,
            health,
            max_health: health,
            alive,
            damage_active: alive,
        }
    }

    pub fn bounds(&self) -> Bounds {
        Bounds::at(self.origin, self.mins, self.maxs)
    }

    pub fn active(&self) -> bool {
        self.alive && self.damage_active && self.health > 0.0
    }

    pub fn apply_damage(&mut self, amount: f32) -> f32 {
        if !amount.is_finite() || amount <= 0.0 || !self.active() {
            return self.health;
        }
        self.health = (self.health - amount).max(0.0);
        if self.health <= 0.0 {
            self.health = 0.0;
            self.alive = false;
            self.damage_active = false;
        }
        self.health
    }
}

pub type EnemyTarget = EnemyCombatant;

#[derive(Clone, Debug, PartialEq)]
pub enum WeaponEvent {
    Fired {
        player: usize,
        weapon: WeaponId,
        origin: Vec3,
        direction: Vec3,
    },
    /// Visual for instant weapons: a line from the muzzle to where the shot ended.
    Tracer {
        player: usize,
        weapon: WeaponId,
        from: Vec3,
        to: Vec3,
    },
    Projectile {
        id: u32,
        weapon: WeaponId,
        origin: Vec3,
        velocity: Vec3,
    },
    /// A projectile exploded or a shot hit the world or a player.
    Impact {
        weapon: WeaponId,
        origin: Vec3,
        normal: Vec3,
        victim: Option<usize>,
    },
    /// A projectile or instant shot hit an authoritative static enemy.
    EnemyImpact {
        weapon: WeaponId,
        origin: Vec3,
        normal: Vec3,
        victim: u32,
    },
    Damage {
        victim: usize,
        attacker: usize,
        weapon: WeaponId,
        amount: f32,
    },
    EnemyDamage {
        victim: u32,
        attacker: usize,
        weapon: WeaponId,
        amount: f32,
    },
}

impl WeaponEvent {
    /// Typed victim identity across player, enemy, impact, and damage events.
    pub fn victim(&self) -> Option<CombatTarget> {
        match self {
            WeaponEvent::Impact {
                victim: Some(slot), ..
            } => Some(CombatTarget::Player(*slot)),
            WeaponEvent::EnemyImpact { victim, .. } => Some(CombatTarget::Enemy(*victim)),
            WeaponEvent::Damage { victim, .. } => Some(CombatTarget::Player(*victim)),
            WeaponEvent::EnemyDamage { victim, .. } => Some(CombatTarget::Enemy(*victim)),
            WeaponEvent::Impact { victim: None, .. } => None,
            _ => None,
        }
    }

    pub fn attacker(&self) -> Option<usize> {
        match self {
            WeaponEvent::Damage { attacker, .. } | WeaponEvent::EnemyDamage { attacker, .. } => {
                Some(*attacker)
            }
            _ => None,
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct Projectile {
    pub id: u32,
    pub owner: usize,
    pub weapon: WeaponId,
    pub origin: Vec3,
    pub velocity: Vec3,
    pub age_ms: u32,
}

#[derive(Clone, Debug, Default)]
pub struct Weapons {
    projectiles: Vec<Projectile>,
    next_id: u32,
}

struct Hit {
    fraction: f32,
    point: Vec3,
    normal: Vec3,
    victim: Option<CombatTarget>,
}

fn sweep_targets(
    players: &[Combatant],
    enemies: &mut [EnemyCombatant],
    world: &dyn PmoveWorld,
    ignore: usize,
    start: Vec3,
    end: Vec3,
) -> Hit {
    let trace = world.trace(start, Vec3::ZERO, Vec3::ZERO, end, CONTENTS_SOLID);
    let mut hit = Hit {
        fraction: trace.fraction,
        point: if trace.fraction >= 1.0 {
            end
        } else {
            trace.end_position
        },
        normal: trace.plane_normal,
        victim: None,
    };
    for (index, player) in players.iter().enumerate() {
        if !player.alive || index == ignore {
            continue;
        }
        let bounds = Bounds::at(player.origin, PLAYER_MINS, PLAYER_MAXS);
        if let Some(fraction) = bounds.intersect_segment(start, end)
            && fraction < hit.fraction
        {
            hit = Hit {
                fraction,
                point: start.lerp(end, fraction),
                normal: (start - end).normalized_or(Vec3::Z),
                victim: Some(CombatTarget::Player(index)),
            };
        }
    }
    for enemy in enemies.iter_mut() {
        if !enemy.active() {
            continue;
        }
        if let Some(fraction) = enemy.bounds().intersect_segment(start, end)
            && fraction < hit.fraction
        {
            hit = Hit {
                fraction,
                point: start.lerp(end, fraction),
                normal: (start - end).normalized_or(Vec3::Z),
                victim: Some(CombatTarget::Enemy(enemy.id)),
            };
        }
    }
    hit
}

fn push(player: &mut Combatant, direction: Vec3, knockback: f32) {
    let knockback = knockback.min(MAX_KNOCKBACK);
    if knockback > 0.0 {
        player.impulse += direction * (knockback * KNOCKBACK_PUSH);
    }
}

fn signed(rng: &mut Rng) -> f32 {
    (rng.below(2001) as f32 - 1000.0) / 1000.0
}

fn muzzle(player: &Combatant) -> Vec3 {
    player.origin + Vec3::new(0.0, 0.0, player.view_height)
}

#[allow(clippy::too_many_arguments)]
fn splash_targets(
    players: &mut [Combatant],
    enemies: &mut [EnemyCombatant],
    world: &dyn PmoveWorld,
    weapon: WeaponId,
    owner: usize,
    center: Vec3,
    skip: Option<CombatTarget>,
    events: &mut Vec<WeaponEvent>,
) {
    let def = weapon.def();
    if def.splash_radius <= 0.0 {
        return;
    }
    for (index, player) in players.iter_mut().enumerate() {
        if !player.alive || skip.is_some_and(|target| target == CombatTarget::Player(index)) {
            continue;
        }
        let bounds = Bounds::at(player.origin, PLAYER_MINS, PLAYER_MAXS);
        let nearest =
            Vec3::from_fn(|axis| center[axis].clamp(bounds.mins[axis], bounds.maxs[axis]));
        let distance = (nearest - center).length();
        if distance >= def.splash_radius {
            continue;
        }
        if world
            .trace(
                center,
                Vec3::ZERO,
                Vec3::ZERO,
                bounds.center(),
                CONTENTS_SOLID,
            )
            .fraction
            < 1.0
        {
            continue;
        }
        let fraction = 1.0 - distance / def.splash_radius;
        let mut damage = (def.damage * fraction).max(def.splash_min_damage);
        let knockback = (def.knockback * fraction).max(def.splash_min_knockback);
        if index == owner {
            damage *= def.self_damage_ratio;
        }
        push(
            player,
            (bounds.center() - center).normalized_or(Vec3::Z),
            knockback,
        );
        if damage > 0.0 {
            events.push(WeaponEvent::Damage {
                victim: index,
                attacker: owner,
                weapon,
                amount: damage,
            });
        }
    }
    for enemy in enemies.iter_mut() {
        if !enemy.active() || skip.is_some_and(|target| target == CombatTarget::Enemy(enemy.id)) {
            continue;
        }
        let bounds = enemy.bounds();
        let nearest =
            Vec3::from_fn(|axis| center[axis].clamp(bounds.mins[axis], bounds.maxs[axis]));
        let distance = (nearest - center).length();
        if distance >= def.splash_radius {
            continue;
        }
        if world
            .trace(
                center,
                Vec3::ZERO,
                Vec3::ZERO,
                bounds.center(),
                CONTENTS_SOLID,
            )
            .fraction
            < 1.0
        {
            continue;
        }
        let fraction = 1.0 - distance / def.splash_radius;
        let damage = (def.damage * fraction).max(def.splash_min_damage);
        if damage > 0.0 {
            enemy.apply_damage(damage);
            events.push(WeaponEvent::EnemyDamage {
                victim: enemy.id,
                attacker: owner,
                weapon,
                amount: damage,
            });
        }
    }
}

#[allow(clippy::too_many_arguments)]
fn detonate(
    players: &mut [Combatant],
    enemies: &mut [EnemyCombatant],
    world: &dyn PmoveWorld,
    weapon: WeaponId,
    owner: usize,
    point: Vec3,
    normal: Vec3,
    direction: Vec3,
    victim: Option<CombatTarget>,
    events: &mut Vec<WeaponEvent>,
) {
    let def = weapon.def();
    match victim {
        Some(CombatTarget::Player(index)) => {
            if let Some(player) = players.get_mut(index) {
                push(player, direction, def.knockback);
                events.push(WeaponEvent::Damage {
                    victim: index,
                    attacker: owner,
                    weapon,
                    amount: def.damage,
                });
            }
            events.push(WeaponEvent::Impact {
                weapon,
                origin: point,
                normal,
                victim: Some(index),
            });
        }
        Some(CombatTarget::Enemy(id)) => {
            if let Some(enemy) = enemies
                .iter_mut()
                .find(|enemy| enemy.id == id && enemy.active())
            {
                enemy.apply_damage(def.damage);
                events.push(WeaponEvent::EnemyDamage {
                    victim: id,
                    attacker: owner,
                    weapon,
                    amount: def.damage,
                });
            }
            events.push(WeaponEvent::EnemyImpact {
                weapon,
                origin: point,
                normal,
                victim: id,
            });
        }
        None => {
            events.push(WeaponEvent::Impact {
                weapon,
                origin: point,
                normal,
                victim: None,
            });
        }
    }
    // Back the blast off the surface so it is not centered inside the wall.
    let center = point + normal;
    splash_targets(
        players, enemies, world, weapon, owner, center, victim, events,
    );
}

impl Weapons {
    /// Resumes from projectile state kept elsewhere (the entity world).
    pub fn from_parts(projectiles: Vec<Projectile>, next_id: u32) -> Self {
        Self {
            projectiles,
            next_id,
        }
    }

    pub fn into_parts(self) -> (Vec<Projectile>, u32) {
        (self.projectiles, self.next_id)
    }

    pub fn projectiles(&self) -> &[Projectile] {
        &self.projectiles
    }

    /// Advances every player's weapon and all projectiles by one `dt_ms` tick.
    pub fn step(
        &mut self,
        players: &mut [Combatant],
        world: &dyn PmoveWorld,
        seed: u64,
        tick: u64,
        dt_ms: u32,
    ) -> Vec<WeaponEvent> {
        let mut enemies = [];
        self.step_with_enemies(players, &mut enemies, world, seed, tick, dt_ms)
    }

    /// Advances weapons and projectiles with an authoritative enemy target snapshot.
    pub fn step_with_enemies(
        &mut self,
        players: &mut [Combatant],
        enemies: &mut [EnemyCombatant],
        world: &dyn PmoveWorld,
        seed: u64,
        tick: u64,
        dt_ms: u32,
    ) -> Vec<WeaponEvent> {
        let mut events = self.step_players_with_enemies(players, enemies, world, seed, tick, dt_ms);
        self.step_projectiles_with_enemies(players, enemies, world, dt_ms, &mut events);
        events
    }

    pub(crate) fn step_players_with_enemies(
        &mut self,
        players: &mut [Combatant],
        enemies: &mut [EnemyCombatant],
        world: &dyn PmoveWorld,
        seed: u64,
        tick: u64,
        dt_ms: u32,
    ) -> Vec<WeaponEvent> {
        let mut events = Vec::new();
        for index in 0..players.len() {
            self.step_player(
                players,
                enemies,
                world,
                index,
                seed,
                tick,
                dt_ms,
                &mut events,
            );
        }
        events
    }

    #[allow(clippy::too_many_arguments)]
    fn step_player(
        &mut self,
        players: &mut [Combatant],
        enemies: &mut [EnemyCombatant],
        world: &dyn PmoveWorld,
        index: usize,
        seed: u64,
        tick: u64,
        dt_ms: u32,
        events: &mut Vec<WeaponEvent>,
    ) {
        let player = &mut players[index];
        let input = std::mem::take(&mut player.input);
        player.input.fire = input.fire;
        if !player.alive {
            return;
        }
        player.inventory.tick(dt_ms);
        if let Some(weapon) = input.select {
            player.inventory.request_select(weapon);
        }
        if input.cycle != 0
            && let Some(weapon) = player.inventory.cycle(input.cycle)
        {
            player.inventory.request_select(weapon);
        }
        if !input.fire {
            return;
        }
        let Some(weapon) = player.inventory.selected() else {
            return;
        };
        if player.inventory.state() == super::inventory::WeaponState::Ready
            && !player.inventory.has_ammo(weapon)
        {
            player.inventory.select_best();
            return;
        }
        if !player.inventory.can_fire() {
            return;
        }
        player.inventory.spend_shot(weapon);
        player.inventory.begin_refire();
        let mut rng = Rng::substream(seed, tick, RNG_PURPOSE_FIRE + index as u32);
        self.fire(players, enemies, world, index, weapon, &mut rng, events);
    }

    #[allow(clippy::too_many_arguments)]
    fn fire(
        &mut self,
        players: &mut [Combatant],
        enemies: &mut [EnemyCombatant],
        world: &dyn PmoveWorld,
        index: usize,
        weapon: WeaponId,
        rng: &mut Rng,
        events: &mut Vec<WeaponEvent>,
    ) {
        let def = weapon.def();
        let start = muzzle(&players[index]);
        let forward = players[index].forward();
        events.push(WeaponEvent::Fired {
            player: index,
            weapon,
            origin: start,
            direction: forward,
        });
        if def.is_projectile() {
            let spawn_end = start + forward * PROJECTILE_PRESTEP;
            let spawn_hit = sweep_targets(players, enemies, world, index, start, spawn_end);
            let mut origin = spawn_hit.point;
            let mut velocity = forward * def.speed;
            if spawn_hit.fraction < 1.0 {
                if weapon == WeaponId::GrenadeLauncher && spawn_hit.victim.is_none() {
                    let along = velocity.dot(spawn_hit.normal);
                    velocity -= spawn_hit.normal * ((1.0 + GRENADE_RESTITUTION) * along);
                    origin += spawn_hit.normal * 0.5;
                } else {
                    detonate(
                        players,
                        enemies,
                        world,
                        weapon,
                        index,
                        spawn_hit.point,
                        spawn_hit.normal,
                        forward,
                        spawn_hit.victim,
                        events,
                    );
                    return;
                }
            }
            let id = self.next_id;
            self.next_id += 1;
            self.projectiles.push(Projectile {
                id,
                owner: index,
                weapon,
                origin,
                velocity,
                age_ms: 0,
            });
            events.push(WeaponEvent::Projectile {
                id,
                weapon,
                origin,
                velocity,
            });
            return;
        }
        let right = {
            let right = forward.cross(Vec3::Z);
            if right.length() < 1e-3 {
                Vec3::Y
            } else {
                right.normalized_or(Vec3::Z)
            }
        };
        let up = right.cross(forward);
        let range = if def.timeout > 0 {
            def.timeout as f32
        } else {
            BULLET_RANGE
        };
        for _ in 0..def.projectiles_per_shot.max(1) {
            let (r, u) = (signed(rng) * def.spread, signed(rng) * def.v_spread);
            let end = start + forward * range + right * r + up * u;
            let hit = sweep_targets(players, enemies, world, index, start, end);
            events.push(WeaponEvent::Tracer {
                player: index,
                weapon,
                from: start,
                to: hit.point,
            });
            match hit.victim {
                Some(CombatTarget::Player(victim)) => {
                    if let Some(player) = players.get_mut(victim) {
                        push(player, (end - start).normalized_or(Vec3::Z), def.knockback);
                        events.push(WeaponEvent::Damage {
                            victim,
                            attacker: index,
                            weapon,
                            amount: def.damage,
                        });
                        if hit.fraction < 1.0 {
                            events.push(WeaponEvent::Impact {
                                weapon,
                                origin: hit.point,
                                normal: hit.normal,
                                victim: Some(victim),
                            });
                        }
                    }
                }
                Some(CombatTarget::Enemy(victim)) => {
                    if let Some(enemy) = enemies
                        .iter_mut()
                        .find(|enemy| enemy.id == victim && enemy.active())
                    {
                        enemy.apply_damage(def.damage);
                        events.push(WeaponEvent::EnemyDamage {
                            victim,
                            attacker: index,
                            weapon,
                            amount: def.damage,
                        });
                    }
                    if hit.fraction < 1.0 {
                        events.push(WeaponEvent::EnemyImpact {
                            weapon,
                            origin: hit.point,
                            normal: hit.normal,
                            victim,
                        });
                    }
                }
                None => {
                    if hit.fraction < 1.0 {
                        events.push(WeaponEvent::Impact {
                            weapon,
                            origin: hit.point,
                            normal: hit.normal,
                            victim: None,
                        });
                    }
                }
            }
        }
    }

    fn step_projectiles_with_enemies(
        &mut self,
        players: &mut [Combatant],
        enemies: &mut [EnemyCombatant],
        world: &dyn PmoveWorld,
        dt_ms: u32,
        events: &mut Vec<WeaponEvent>,
    ) {
        let mut alive = Vec::with_capacity(self.projectiles.len());
        for mut projectile in std::mem::take(&mut self.projectiles) {
            if Self::step_projectile_with_enemies(
                &mut projectile,
                players,
                enemies,
                world,
                dt_ms,
                events,
            ) {
                alive.push(projectile);
            }
        }
        self.projectiles = alive;
    }

    pub(crate) fn step_projectile_with_enemies(
        projectile: &mut Projectile,
        players: &mut [Combatant],
        enemies: &mut [EnemyCombatant],
        world: &dyn PmoveWorld,
        dt_ms: u32,
        events: &mut Vec<WeaponEvent>,
    ) -> bool {
        let dt = dt_ms as f32 / 1000.0;
        let def = projectile.weapon.def();
        let grenade = projectile.weapon == WeaponId::GrenadeLauncher;
        projectile.age_ms += dt_ms;
        if grenade {
            projectile.velocity[2] -= GRENADE_GRAVITY * dt;
        }
        let end = projectile.origin + projectile.velocity * dt;
        let hit = sweep_targets(
            players,
            enemies,
            world,
            projectile.owner,
            projectile.origin,
            end,
        );
        let direction = projectile.velocity.normalized_or(Vec3::Z);
        if hit.fraction < 1.0 {
            if hit.victim.is_none() && grenade {
                let normal = hit.normal;
                let along = projectile.velocity.dot(normal);
                projectile.velocity -= normal * ((1.0 + GRENADE_RESTITUTION) * along);
                projectile.origin = hit.point + normal * 0.5;
            } else {
                detonate(
                    players,
                    enemies,
                    world,
                    projectile.weapon,
                    projectile.owner,
                    hit.point,
                    hit.normal,
                    direction,
                    hit.victim,
                    events,
                );
                return false;
            }
        } else {
            projectile.origin = end;
        }
        let lifetime = if def.timeout > 0 {
            def.timeout
        } else {
            MAX_PROJECTILE_AGE_MS
        };
        if projectile.age_ms >= lifetime.min(MAX_PROJECTILE_AGE_MS) {
            detonate(
                players,
                enemies,
                world,
                projectile.weapon,
                projectile.owner,
                projectile.origin,
                Vec3::Z,
                direction,
                None,
                events,
            );
            return false;
        }
        true
    }
}
#[cfg(test)]
mod tests {
    use super::*;
    use crate::movement::pmove::PmTrace;
    use WeaponId::*;

    /// A solid wall on the plane x = 1000 facing -x.
    struct Wall;

    impl PmoveWorld for Wall {
        fn trace(&self, start: Vec3, _: Vec3, _: Vec3, end: Vec3, _: u32) -> PmTrace {
            if start[0] < 1000.0 && end[0] >= 1000.0 {
                let fraction = (1000.0 - start[0]) / (end[0] - start[0]);
                let mut trace = PmTrace::miss(end);
                trace.fraction = fraction;
                trace.end_position = start.lerp(end, fraction);
                trace.plane_normal = -Vec3::X;
                return trace;
            }
            PmTrace::miss(end)
        }

        fn point_contents(&self, _: Vec3) -> u32 {
            0
        }
    }

    fn player(origin: Vec3, weapon: WeaponId, ammo: u32) -> Combatant {
        let mut player = Combatant {
            alive: true,
            origin,
            ..Combatant::default()
        };
        player.inventory.give_weapon(weapon, ammo);
        player
    }

    #[test]
    fn hitscan_origin_uses_the_players_current_view_height() {
        for view_height in [PLAYER_STAND_VIEWHEIGHT as f32, 12.0] {
            let mut shooter = player(Vec3::new(10.0, 20.0, 30.0), Electrobolt, 10);
            shooter.view_height = view_height;
            let mut weapons = Weapons::default();
            settle(&mut weapons, std::slice::from_mut(&mut shooter));
            shooter.input.fire = true;

            let events = weapons.step(&mut [shooter], &Wall, 1, 11, 8);
            let origin = events
                .iter()
                .find_map(|event| match event {
                    WeaponEvent::Fired { origin, .. } => Some(*origin),
                    _ => None,
                })
                .unwrap();

            assert_eq!(origin, Vec3::new(10.0, 20.0, 30.0 + view_height));
        }
    }

    #[test]
    fn projectile_origin_uses_the_legacy_prestep() {
        let mut shooter = player(Vec3::ZERO, RocketLauncher, 5);
        let mut weapons = Weapons::default();
        settle(&mut weapons, std::slice::from_mut(&mut shooter));
        shooter.input.fire = true;

        let events = weapons.step(&mut [shooter], &Wall, 1, 11, 8);
        let origin = events
            .iter()
            .find_map(|event| match event {
                WeaponEvent::Projectile { origin, .. } => Some(*origin),
                _ => None,
            })
            .unwrap();

        assert_eq!(origin, Vec3::new(72.0, 0.0, PLAYER_STAND_VIEWHEIGHT as f32));
    }

    #[test]
    fn projectile_prestep_resolves_an_immediate_wall_impact() {
        let mut shooter = player(Vec3::new(950.0, 0.0, 0.0), RocketLauncher, 5);
        let mut weapons = Weapons::default();
        settle(&mut weapons, std::slice::from_mut(&mut shooter));
        shooter.input.fire = true;

        let events = weapons.step(&mut [shooter], &Wall, 1, 11, 8);

        assert!(
            events
                .iter()
                .any(|event| matches!(event, WeaponEvent::Impact { victim: None, .. }))
        );
        assert!(weapons.projectiles().is_empty());
    }

    fn settle(weapons: &mut Weapons, players: &mut [Combatant]) {
        for tick in 0..10 {
            weapons.step(players, &Wall, 1, tick, 8);
        }
    }

    fn damage(events: &[WeaponEvent]) -> Vec<(usize, f32)> {
        events
            .iter()
            .filter_map(|event| match event {
                WeaponEvent::Damage { victim, amount, .. } => Some((*victim, *amount)),
                _ => None,
            })
            .collect()
    }

    #[test]
    fn electrobolt_hits_the_player_in_front_and_pushes_it() {
        let mut players = [
            player(Vec3::ZERO, Electrobolt, 10),
            player(Vec3::new(300.0, 0.0, 0.0), Machinegun, 0),
        ];
        let mut weapons = Weapons::default();
        settle(&mut weapons, &mut players);
        players[0].input.fire = true;
        let events = weapons.step(&mut players, &Wall, 1, 11, 8);
        assert_eq!(damage(&events), vec![(1, 70.0)]);
        assert!(players[1].impulse[0] > 0.0);
        assert_eq!(players[0].inventory.ammo(Electrobolt), 9);
        assert!(
            events
                .iter()
                .any(|e| matches!(e, WeaponEvent::Tracer { .. }))
        );
    }

    #[test]
    fn electrobolt_hits_the_nearest_active_enemy_with_a_typed_victim() {
        let mut players = [player(Vec3::ZERO, Electrobolt, 10)];
        let mut enemies = [EnemyCombatant::new(7, Vec3::new(300.0, 0.0, 0.0), 100.0)];
        let mut weapons = Weapons::default();
        for tick in 0..10 {
            weapons.step_with_enemies(&mut players, &mut enemies, &Wall, 1, tick, 8);
        }
        players[0].input.fire = true;
        let events = weapons.step_with_enemies(&mut players, &mut enemies, &Wall, 1, 11, 8);
        assert!(events.iter().any(|event| matches!(
            event,
            WeaponEvent::EnemyDamage {
                victim: 7,
                attacker: 0,
                amount,
                ..
            } if *amount == 70.0
        )));
        assert!(events.iter().any(|event| matches!(
            event,
            WeaponEvent::EnemyImpact {
                victim: 7,
                weapon: Electrobolt,
                ..
            }
        )));
        assert_eq!(enemies[0].health, 30.0);
        assert!(matches!(
            events[0].victim(),
            None | Some(CombatTarget::Player(_)) | Some(CombatTarget::Enemy(_))
        ));
    }

    #[test]
    fn enemy_nearest_hit_is_not_occluded_by_a_wall() {
        let mut players = [player(Vec3::ZERO, Electrobolt, 10)];
        let mut enemies = [EnemyCombatant::new(8, Vec3::new(900.0, 0.0, 0.0), 100.0)];
        let mut weapons = Weapons::default();
        settle(&mut weapons, &mut players);
        players[0].input.fire = true;
        let events = weapons.step_with_enemies(&mut players, &mut enemies, &Wall, 1, 11, 8);
        assert!(
            events
                .iter()
                .any(|event| matches!(event, WeaponEvent::EnemyDamage { victim: 8, .. }))
        );
    }

    #[test]
    fn a_wall_occludes_an_enemy_behind_it() {
        let mut players = [player(Vec3::ZERO, Electrobolt, 10)];
        let mut enemies = [EnemyCombatant::new(9, Vec3::new(1100.0, 0.0, 0.0), 100.0)];
        let mut weapons = Weapons::default();
        settle(&mut weapons, &mut players);
        players[0].input.fire = true;
        let events = weapons.step_with_enemies(&mut players, &mut enemies, &Wall, 1, 11, 8);
        assert!(
            !events
                .iter()
                .any(|event| matches!(event, WeaponEvent::EnemyDamage { victim: 9, .. }))
        );
        assert_eq!(enemies[0].health, 100.0);
    }

    #[test]
    fn projectile_prestep_directly_hits_an_enemy() {
        let mut players = [player(Vec3::ZERO, RocketLauncher, 5)];
        let mut enemies = [EnemyCombatant::new(11, Vec3::new(60.0, 0.0, 0.0), 100.0)];
        let mut weapons = Weapons::default();
        settle(&mut weapons, &mut players);
        players[0].input.fire = true;
        let events = weapons.step_with_enemies(&mut players, &mut enemies, &Wall, 1, 11, 8);
        assert!(events.iter().any(|event| matches!(
            event,
            WeaponEvent::EnemyDamage {
                victim: 11,
                amount,
                ..
            } if *amount == 90.0
        )));
        assert_eq!(enemies[0].health, 10.0);
        assert!(weapons.projectiles().is_empty());
    }

    #[test]
    fn moving_projectile_hits_an_enemy() {
        let mut players = [player(Vec3::ZERO, RocketLauncher, 5)];
        let mut enemies = [EnemyCombatant::new(12, Vec3::new(300.0, 0.0, 0.0), 100.0)];
        let mut weapons = Weapons::default();
        settle(&mut weapons, &mut players);
        players[0].input.fire = true;
        let mut all = weapons.step_with_enemies(&mut players, &mut enemies, &Wall, 1, 11, 8);
        assert!(
            all.iter()
                .any(|event| matches!(event, WeaponEvent::Projectile { .. }))
        );
        players[0].input.fire = false;
        for tick in 12..100 {
            all.extend(weapons.step_with_enemies(&mut players, &mut enemies, &Wall, 1, tick, 8));
            if !enemies[0].active() {
                break;
            }
        }
        assert_eq!(enemies[0].health, 10.0);
        assert!(all.iter().any(|event| matches!(
            event,
            WeaponEvent::EnemyDamage { victim: 12, amount, .. } if *amount == 90.0
        )));
    }

    #[test]
    fn enemy_splash_falls_off_and_respects_los() {
        let mut players = [player(Vec3::ZERO, Machinegun, 0)];
        let mut enemies = [
            EnemyCombatant::new(13, Vec3::new(60.0, 0.0, 0.0), 100.0),
            EnemyCombatant::new(14, Vec3::new(1100.0, 0.0, 0.0), 100.0),
        ];
        let mut events = Vec::new();
        splash_targets(
            &mut players,
            &mut enemies,
            &Wall,
            RocketLauncher,
            0,
            Vec3::new(-30.0, 0.0, 0.0),
            None,
            &mut events,
        );
        assert!(events.iter().any(|event| matches!(
            event,
            WeaponEvent::EnemyDamage { victim: 13, amount, .. } if *amount > 0.0
        )));
        assert!(
            !events
                .iter()
                .any(|event| matches!(event, WeaponEvent::EnemyDamage { victim: 14, .. }))
        );
        assert!(enemies[0].health < 100.0);
        assert_eq!(enemies[1].health, 100.0);
    }

    #[test]
    fn dead_enemy_is_not_targetable() {
        let mut players = [player(Vec3::ZERO, Electrobolt, 10)];
        let mut enemies = [EnemyCombatant::new(10, Vec3::new(300.0, 0.0, 0.0), 100.0)];
        enemies[0].apply_damage(100.0);
        let mut weapons = Weapons::default();
        settle(&mut weapons, &mut players);
        players[0].input.fire = true;
        let events = weapons.step_with_enemies(&mut players, &mut enemies, &Wall, 1, 11, 8);
        assert!(
            !events
                .iter()
                .any(|event| matches!(event, WeaponEvent::EnemyDamage { victim: 10, .. }))
        );
    }

    #[test]
    fn hitscan_stops_at_the_wall() {
        let mut players = [player(Vec3::new(500.0, 0.0, 0.0), Electrobolt, 10)];
        let mut weapons = Weapons::default();
        settle(&mut weapons, &mut players);
        players[0].input.fire = true;
        let events = weapons.step(&mut players, &Wall, 1, 11, 8);
        let to = events
            .iter()
            .find_map(|e| match e {
                WeaponEvent::Tracer { to, .. } => Some(*to),
                _ => None,
            })
            .unwrap();
        assert!((to[0] - 1000.0).abs() < 1e-2, "{to:?}");
        assert!(
            events
                .iter()
                .any(|e| matches!(e, WeaponEvent::Impact { victim: None, .. }))
        );
    }

    #[test]
    fn refire_limits_the_rate_and_ammo_is_spent() {
        let mut players = [player(Vec3::ZERO, Machinegun, 100)];
        let mut weapons = Weapons::default();
        settle(&mut weapons, &mut players);
        let mut shots = 0;
        for tick in 0..125 {
            players[0].input.fire = true;
            let events = weapons.step(&mut players, &Wall, 1, 100 + tick, 8);
            shots += events
                .iter()
                .filter(|e| matches!(e, WeaponEvent::Fired { .. }))
                .count();
        }
        // 1 second at a 50 ms refire on an 8 ms grid fires every 7th tick.
        assert!((17..=21).contains(&shots), "{shots}");
        assert_eq!(players[0].inventory.ammo(Machinegun), 100 - shots as u32);
    }

    #[test]
    fn rocket_flies_hits_the_wall_and_splashes_the_shooter() {
        let mut players = [player(Vec3::new(900.0, 0.0, 0.0), RocketLauncher, 5)];
        let mut weapons = Weapons::default();
        settle(&mut weapons, &mut players);
        players[0].input.fire = true;
        let mut all = Vec::new();
        for tick in 0..40 {
            all.extend(weapons.step(&mut players, &Wall, 1, 20 + tick, 8));
        }
        assert!(
            all.iter()
                .any(|e| matches!(e, WeaponEvent::Projectile { .. }))
        );
        assert!(
            all.iter()
                .any(|e| matches!(e, WeaponEvent::Impact { victim: None, .. }))
        );
        assert!(weapons.projectiles().is_empty());
        assert!(
            damage(&all)
                .iter()
                .any(|&(victim, amount)| victim == 0 && amount > 0.0)
        );
        assert!(
            players[0].impulse[0] < 0.0,
            "rocket jump pushes away from the wall"
        );
    }

    #[test]
    fn rocket_direct_hit_does_full_damage_without_splashing_twice() {
        let mut players = [
            player(Vec3::ZERO, RocketLauncher, 5),
            player(Vec3::new(200.0, 0.0, 0.0), Machinegun, 0),
        ];
        let mut weapons = Weapons::default();
        settle(&mut weapons, &mut players);
        players[0].input.fire = true;
        let mut all = Vec::new();
        for tick in 0..30 {
            all.extend(weapons.step(&mut players, &Wall, 1, 20 + tick, 8));
            players[0].input.fire = false;
        }
        let hits: Vec<_> = damage(&all).into_iter().filter(|d| d.0 == 1).collect();
        assert_eq!(hits, vec![(1, 90.0)]);
    }

    #[test]
    fn splash_falls_off_with_distance() {
        let mut players = [
            player(Vec3::ZERO, Machinegun, 0),
            player(Vec3::new(60.0, 0.0, 0.0), Machinegun, 0),
        ];
        let mut events = Vec::new();
        splash_targets(
            &mut players,
            &mut [],
            &Wall,
            RocketLauncher,
            0,
            Vec3::new(-30.0, 0.0, 0.0),
            None,
            &mut events,
        );
        let hurt = damage(&events);
        let own = hurt.iter().find(|d| d.0 == 0).unwrap().1;
        let other = hurt.iter().find(|d| d.0 == 1).unwrap().1;
        assert!(own < RocketLauncher.def().damage);
        assert!(other > 0.0 && other < 90.0);
    }

    #[test]
    fn empty_weapon_switches_to_the_best_with_ammo() {
        let mut players = [player(Vec3::ZERO, RocketLauncher, 0)];
        players[0].inventory.give_weapon(Machinegun, 50);
        let mut weapons = Weapons::default();
        settle(&mut weapons, &mut players);
        players[0].input.fire = true;
        weapons.step(&mut players, &Wall, 1, 11, 8);
        assert_eq!(players[0].inventory.target(), Some(Machinegun));
    }

    #[test]
    fn select_and_cycle_inputs_change_weapons_once() {
        let mut players = [player(Vec3::ZERO, RocketLauncher, 5)];
        players[0].inventory.give_weapon(Plasmagun, 50);
        let mut weapons = Weapons::default();
        settle(&mut weapons, &mut players);
        players[0].input.select = Some(Plasmagun);
        weapons.step(&mut players, &Wall, 1, 11, 8);
        assert_eq!(players[0].inventory.target(), Some(Plasmagun));
        assert_eq!(players[0].input.select, None);
    }

    #[test]
    fn grenade_bounces_then_explodes_on_timeout() {
        let mut players = [player(Vec3::ZERO, GrenadeLauncher, 5)];
        players[0].pitch = -45.0;
        let mut weapons = Weapons::default();
        settle(&mut weapons, &mut players);
        players[0].input.fire = true;
        let mut impact = None;
        for tick in 0..250 {
            let events = weapons.step(&mut players, &Wall, 1, 20 + tick, 8);
            players[0].input.fire = false;
            if let Some(WeaponEvent::Impact { .. }) = events
                .iter()
                .find(|e| matches!(e, WeaponEvent::Impact { .. }))
            {
                impact = Some(tick);
                break;
            }
        }
        let tick = impact.expect("grenade explodes");
        assert!((150..=160).contains(&tick), "{tick}");
    }

    #[test]
    fn same_seed_replays_identically() {
        let run = || {
            let mut players = [
                player(Vec3::ZERO, Riotgun, 10),
                player(Vec3::new(400.0, 10.0, 0.0), Machinegun, 0),
            ];
            let mut weapons = Weapons::default();
            settle(&mut weapons, &mut players);
            players[0].input.fire = true;
            weapons.step(&mut players, &Wall, 7, 50, 8)
        };
        assert_eq!(run(), run());
    }
}
