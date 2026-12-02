//! Stateful translation from weapon and projectile simulation state to
//! device-free sound events.
//!
//! The adapter accumulates loop and cooldown state only.  It never mutates an
//! inventory or projectile and emits [`crate::sound::SoundEvent`] values for
//! the caller to pass to an audio client.  Timers use simulation seconds.

use std::collections::{BTreeMap, BTreeSet};

use crate::combat::{Inventory, Projectile, WeaponEvent, WeaponId};
use qf_math::Vec3;

use super::types::*;

const LASERGUN_LOOP_TAG: u32 = 0x4000_0000;
const PROJECTILE_LOOP_TAG: u32 = 0x6000_0000;
const PROJECTILE_ID_MASK: u32 = 0x1FFF_FFFF;
const LASERGUN_IDLE_SECONDS: f32 = 0.085;
const LASERGUN_HIT_COOLDOWN: f32 = 0.09;
const NOAMMO_COOLDOWN: f32 = 0.40;
/// Stateful translator turning weapon events, in-flight projectiles, and local inventory
/// state into device-free [`crate::sound::SoundEvent`]s without mutating the deterministic simulation.
#[derive(Debug, Default)]
pub struct WeaponSounds {
    last_target: Option<WeaponId>,
    seen_inventory: bool,
    lasergun: BTreeMap<usize, (f32, Vec3)>,
    projectile_loops: BTreeSet<u32>,
    grenade_vel: BTreeMap<u32, Vec3>,
    laser_hit_cooldown: f32,
    noammo_cooldown: f32,
    serial: usize,
}

impl WeaponSounds {
    fn next_variant(&mut self, len: usize) -> usize {
        let v = self.serial % len;
        self.serial = self.serial.wrapping_add(1);
        v
    }

    fn shooter_pos(player: usize, local_player: usize, origin: Vec3) -> SoundPosition {
        if player == local_player {
            SoundPosition::Local
        } else {
            SoundPosition::World {
                origin,
                attenuation: ATTN_NORM,
            }
        }
    }

    fn update_impact(
        &mut self,
        weapon: WeaponId,
        origin: Vec3,
        hit_target: bool,
        riotgun_impact: &mut Option<Vec3>,
        out: &mut Vec<SoundEvent>,
    ) {
        match weapon {
            WeaponId::Riotgun => {
                riotgun_impact.get_or_insert(origin);
            }
            WeaponId::Machinegun => {
                if !hit_target {
                    let idx = self.next_variant(SOUND_BULLET_RICOCHET.len());
                    out.push(SoundEvent::Play {
                        sound: SoundName::Path(SOUND_BULLET_RICOCHET[idx].into()),
                        position: SoundPosition::World {
                            origin,
                            attenuation: ATTN_STATIC,
                        },
                        volume: 0.65,
                        channel: SoundChannel::Auto,
                    });
                }
            }
            WeaponId::Gunblade => {
                let idx = self.next_variant(SOUND_GUNBLADE_HIT.len());
                out.push(SoundEvent::Play {
                    sound: SoundName::Path(SOUND_GUNBLADE_HIT[idx].into()),
                    position: SoundPosition::World {
                        origin,
                        attenuation: ATTN_NORM,
                    },
                    volume: 1.0,
                    channel: SoundChannel::Auto,
                });
            }
            WeaponId::GrenadeLauncher => {
                let idx = self.next_variant(SOUND_GRENADE_EXPLOSION.len());
                out.push(SoundEvent::Play {
                    sound: SoundName::Path(SOUND_GRENADE_EXPLOSION[idx].into()),
                    position: SoundPosition::World {
                        origin,
                        attenuation: ATTN_NORM,
                    },
                    volume: 1.0,
                    channel: SoundChannel::Auto,
                });
            }
            WeaponId::RocketLauncher => {
                out.push(SoundEvent::Play {
                    sound: SoundName::Path(SOUND_ROCKET_EXPLOSION.into()),
                    position: SoundPosition::World {
                        origin,
                        attenuation: ATTN_NORM,
                    },
                    volume: 1.0,
                    channel: SoundChannel::Auto,
                });
            }
            WeaponId::Plasmagun => {
                out.push(SoundEvent::Play {
                    sound: SoundName::Path(SOUND_PLASMA_EXPLOSION.into()),
                    position: SoundPosition::World {
                        origin,
                        attenuation: ATTN_IDLE,
                    },
                    volume: 1.0,
                    channel: SoundChannel::Auto,
                });
            }
            WeaponId::Lasergun => {
                if self.laser_hit_cooldown <= 0.0 {
                    self.laser_hit_cooldown = LASERGUN_HIT_COOLDOWN;
                    let idx = self.next_variant(SOUND_LASERGUN_HIT.len());
                    out.push(SoundEvent::Play {
                        sound: SoundName::Path(SOUND_LASERGUN_HIT[idx].into()),
                        position: SoundPosition::World {
                            origin,
                            attenuation: ATTN_STATIC,
                        },
                        volume: 0.85,
                        channel: SoundChannel::Auto,
                    });
                }
            }
            WeaponId::Electrobolt | WeaponId::Instagun => {
                out.push(SoundEvent::Play {
                    sound: SoundName::Path(SOUND_ELECTROBOLT_HIT.into()),
                    position: SoundPosition::World {
                        origin,
                        attenuation: ATTN_NORM,
                    },
                    volume: 1.0,
                    channel: SoundChannel::Auto,
                });
            }
            WeaponId::Shockwave => {
                out.push(SoundEvent::Play {
                    sound: SoundName::Path(SOUND_ROCKET_EXPLOSION.into()),
                    position: SoundPosition::World {
                        origin,
                        attenuation: ATTN_NORM,
                    },
                    volume: 0.85,
                    channel: SoundChannel::Auto,
                });
                out.push(SoundEvent::Play {
                    sound: SoundName::Path(SOUND_ELECTROBOLT_HIT.into()),
                    position: SoundPosition::World {
                        origin,
                        attenuation: ATTN_NORM,
                    },
                    volume: 0.9,
                    channel: SoundChannel::Auto,
                });
            }
        }
    }

    /// Advances weapon sound timers and translates one simulation frame.
    ///
    /// `inventory` supplies local weapon-switch and no-ammo state; `fire_held`
    /// enables empty-click throttling for a selected empty weapon.
    /// `weapon_events` and `projectiles` are the frame's explicit simulation
    /// outputs.  `dt` is the frame duration in seconds.  The method mutates only
    /// its own loop/cooldown tracking and returns `SoundEvent` requests; it does
    /// not mutate the inventory or projectile values.
    ///
    /// The lasergun hum stops after 0.085 seconds without a sustained fire event,
    /// projectile loops stop when their IDs disappear, and grenade velocity
    /// changes are used to coalesce bounce effects.
    pub fn update(
        &mut self,
        local_player: usize,
        inventory: Option<&Inventory>,
        fire_held: bool,
        weapon_events: &[WeaponEvent],
        projectiles: &[Projectile],
        dt: f32,
    ) -> Vec<SoundEvent> {
        let mut out = Vec::new();
        self.laser_hit_cooldown = (self.laser_hit_cooldown - dt).max(0.0);
        self.noammo_cooldown = (self.noammo_cooldown - dt).max(0.0);

        // 1. Weapon switch & empty-click sounds for the local player.
        if let Some(inv) = inventory {
            let target = inv.target();
            if self.seen_inventory {
                if let (Some(prev), Some(next)) = (self.last_target, target)
                    && prev != next
                {
                    out.push(local(
                        SoundName::Path(SOUND_WEAPON_SWITCH.into()),
                        SoundChannel::Item,
                    ));
                }
            } else {
                self.seen_inventory = true;
            }
            self.last_target = target;

            if fire_held
                && self.noammo_cooldown <= 0.0
                && let Some(selected) = inv.selected()
                && !inv.has_ammo(selected)
            {
                self.noammo_cooldown = NOAMMO_COOLDOWN;
                out.push(local(
                    SoundName::Path(SOUND_WEAPON_NOAMMO.into()),
                    SoundChannel::Item,
                ));
            }
        }

        // 2. Weapon fire, impact, explosion, and hit-confirmation events.
        let mut riotgun_impact: Option<Vec3> = None;
        let mut hit_damage = 0.0f32;

        for event in weapon_events {
            match *event {
                WeaponEvent::Fired {
                    player,
                    weapon,
                    origin,
                    ..
                } => {
                    let position = Self::shooter_pos(player, local_player, origin);
                    if weapon == WeaponId::Lasergun {
                        let starting = !self.lasergun.contains_key(&player);
                        self.lasergun.insert(player, (0.0, origin));
                        if starting {
                            out.push(SoundEvent::Play {
                                sound: SoundName::Path(SOUND_LASERGUN_FIRE.into()),
                                position,
                                volume: 1.0,
                                channel: SoundChannel::Auto,
                            });
                        }
                        out.push(SoundEvent::LoopStart {
                            key: LASERGUN_LOOP_TAG | (player as u32 & PROJECTILE_ID_MASK),
                            sound: SoundName::Path(SOUND_LASERGUN_HUM.into()),
                            position,
                            volume: 1.0,
                        });
                        continue;
                    }
                    let path = match weapon {
                        WeaponId::Gunblade => SOUND_GUNBLADE_FIRE,
                        WeaponId::Machinegun => SOUND_MACHINEGUN_FIRE,
                        WeaponId::Riotgun => SOUND_RIOTGUN_FIRE,
                        WeaponId::GrenadeLauncher => SOUND_GRENADE_FIRE,
                        WeaponId::RocketLauncher => SOUND_ROCKET_FIRE,
                        WeaponId::Plasmagun => {
                            SOUND_PLASMA_FIRE[self.next_variant(SOUND_PLASMA_FIRE.len())]
                        }
                        WeaponId::Electrobolt | WeaponId::Shockwave => SOUND_ELECTROBOLT_FIRE,
                        WeaponId::Instagun => SOUND_INSTAGUN_FIRE,
                        WeaponId::Lasergun => unreachable!(),
                    };
                    out.push(SoundEvent::Play {
                        sound: SoundName::Path(path.into()),
                        position,
                        volume: 1.0,
                        channel: SoundChannel::Auto,
                    });
                }
                WeaponEvent::Impact {
                    weapon,
                    origin,
                    victim,
                    ..
                } => self.update_impact(
                    weapon,
                    origin,
                    victim.is_some(),
                    &mut riotgun_impact,
                    &mut out,
                ),
                WeaponEvent::Damage {
                    victim,
                    attacker,
                    amount,
                    ..
                } if attacker == local_player && victim != local_player && amount > 0.0 => {
                    hit_damage += amount;
                }
                _ => {}
            }
        }

        if let Some(origin) = riotgun_impact {
            out.push(SoundEvent::Play {
                sound: SoundName::Path(SOUND_RIOTGUN_HIT.into()),
                position: SoundPosition::World {
                    origin,
                    attenuation: ATTN_NORM,
                },
                volume: 1.0,
                channel: SoundChannel::Auto,
            });
        }

        if hit_damage > 0.0 {
            let tier = match hit_damage {
                d if d >= 70.0 => 3,
                d if d >= 35.0 => 2,
                d if d >= 15.0 => 1,
                _ => 0,
            };
            out.push(local(
                SoundName::Path(SOUND_WEAPON_HIT[tier].into()),
                SoundChannel::Auto,
            ));
        }

        // 3. Lasergun hum expiry & stop sound.
        let mut stopped_lg = Vec::new();
        for (&player, (idle, origin)) in &mut self.lasergun {
            *idle += dt;
            if *idle >= LASERGUN_IDLE_SECONDS {
                stopped_lg.push((player, *origin));
            }
        }
        for (player, origin) in stopped_lg {
            self.lasergun.remove(&player);
            out.push(SoundEvent::LoopStop {
                key: LASERGUN_LOOP_TAG | (player as u32 & PROJECTILE_ID_MASK),
            });
            out.push(SoundEvent::Play {
                sound: SoundName::Path(SOUND_LASERGUN_STOP.into()),
                position: Self::shooter_pos(player, local_player, origin),
                volume: 1.0,
                channel: SoundChannel::Auto,
            });
        }

        // 4. In-flight projectile loops & grenade bounces.
        let mut still_looping = BTreeSet::new();
        let mut live_grenades = BTreeSet::new();
        for p in projectiles {
            if p.weapon == WeaponId::GrenadeLauncher {
                live_grenades.insert(p.id);
                if let Some(&prev) = self.grenade_vel.get(&p.id) {
                    let bounced = (p.velocity.x - prev.x).abs() > 1.0
                        || (p.velocity.y - prev.y).abs() > 1.0
                        || p.velocity.z > prev.z + 1.0;
                    if bounced {
                        let idx = self.next_variant(SOUND_GRENADE_BOUNCE.len());
                        out.push(SoundEvent::Play {
                            sound: SoundName::Path(SOUND_GRENADE_BOUNCE[idx].into()),
                            position: SoundPosition::World {
                                origin: p.origin,
                                attenuation: ATTN_IDLE,
                            },
                            volume: 0.9,
                            channel: SoundChannel::Auto,
                        });
                    }
                }
                self.grenade_vel.insert(p.id, p.velocity);
                continue;
            }

            let loop_spec = match p.weapon {
                WeaponId::RocketLauncher => Some((SOUND_ROCKET_FLY, ATTN_NORM)),
                WeaponId::Plasmagun | WeaponId::Gunblade | WeaponId::Shockwave => {
                    Some((SOUND_PLASMA_FLY, ATTN_STATIC))
                }
                _ => None,
            };
            if let Some((sound, attenuation)) = loop_spec {
                still_looping.insert(p.id);
                out.push(SoundEvent::LoopStart {
                    key: PROJECTILE_LOOP_TAG | (p.id & PROJECTILE_ID_MASK),
                    sound: SoundName::Path(sound.into()),
                    position: SoundPosition::World {
                        origin: p.origin,
                        attenuation,
                    },
                    volume: 1.0,
                });
            }
        }

        for &ended in self.projectile_loops.difference(&still_looping) {
            out.push(SoundEvent::LoopStop {
                key: PROJECTILE_LOOP_TAG | (ended & PROJECTILE_ID_MASK),
            });
        }
        self.projectile_loops = still_looping;
        self.grenade_vel.retain(|id, _| live_grenades.contains(id));

        out
    }
}
