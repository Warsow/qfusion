use std::{collections::BTreeMap, sync::Arc};

use qf_content::bsp::Bsp;
use qf_math::Vec3;
use qf_protocol::{NetGameEvent, SlotId};
use qf_sim::{
    combat::{Team, WeaponId},
    entities::{FiredSimTimer, MoverWorld, SimTimerSpec, TimerId},
    movement::{
        bsp_world::BspWorld,
        pmove::{
            CONTENTS_SOLID, PMFEAT_DASH, PMFEAT_JUMP, PMFEAT_WALLJUMP, PmTrace, PmoveStats,
            PmoveWorld,
        },
        walk::WalkCommand,
    },
    rng::Rng,
    sim::Sim,
};

use super::{GameModels, GameWorld};
use crate::{
    ServerError, ServerResult,
    bot::{BotAccess, BotContext, BotDecision},
    gametype::{GametypeAccess, GametypeContext, ScriptValue},
};

const MAX_COORDINATE: f64 = 1.0e9;
const MAX_COMMANDS: usize = 8;

pub(crate) struct BspWorldAdapter(pub(crate) Arc<Bsp>);

impl PmoveWorld for BspWorldAdapter {
    fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3, mask: u32) -> PmTrace {
        BspWorld::new(&self.0).trace(start, mins, maxs, end, mask)
    }

    fn point_contents(&self, point: Vec3) -> u32 {
        BspWorld::new(&self.0).point_contents(point)
    }
}

#[derive(Clone, Copy, Debug)]
pub(crate) struct DamageAttribution {
    pub(crate) attacker: Option<u8>,
    pub(crate) weapon: WeaponId,
}

pub(crate) struct GameAccess<'a> {
    pub(crate) sim: &'a mut Sim,
    pub(crate) world: &'a dyn GameWorld,
    pub(crate) models: &'a dyn GameModels,
    pub(crate) catalog: &'a crate::gametype::EntityCatalog,
    pub(crate) rng: &'a mut Rng,
    pub(crate) cvars: &'a BTreeMap<String, String>,
    pub(crate) due_timers: &'a mut Vec<FiredSimTimer>,
    pub(crate) emitted: &'a mut Vec<NetGameEvent>,
    pub(crate) slot_revisions: &'a mut [u64; qf_protocol::types::MAX_SLOTS as usize],
    pub(crate) kill_candidates: &'a mut Vec<(u8, Option<u8>, WeaponId)>,
    pub(crate) attribution: Option<DamageAttribution>,
    pub(crate) movement_locked: &'a mut bool,
    pub(crate) read_only: bool,
    pub(crate) viewer_slot: Option<u8>,
    pub(crate) disallow_player_spatial: bool,
    pub(crate) team_based: bool,
    pub(crate) in_init: bool,
    pub(crate) objective_sites: &'a mut Vec<(String, Vec3)>,
}

impl<'a> GameAccess<'a> {
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn new(
        sim: &'a mut Sim,
        world: &'a dyn GameWorld,
        models: &'a dyn GameModels,
        catalog: &'a crate::gametype::EntityCatalog,
        rng: &'a mut Rng,
        cvars: &'a BTreeMap<String, String>,
        due_timers: &'a mut Vec<FiredSimTimer>,
        emitted: &'a mut Vec<NetGameEvent>,
        slot_revisions: &'a mut [u64; qf_protocol::types::MAX_SLOTS as usize],
        kill_candidates: &'a mut Vec<(u8, Option<u8>, WeaponId)>,
        attribution: Option<DamageAttribution>,
        movement_locked: &'a mut bool,
        read_only: bool,
        viewer_slot: Option<u8>,
        disallow_player_spatial: bool,
        team_based: bool,
        in_init: bool,
        objective_sites: &'a mut Vec<(String, Vec3)>,
    ) -> Self {
        Self {
            sim,
            world,
            models,
            catalog,
            rng,
            cvars,
            due_timers,
            emitted,
            slot_revisions,
            kill_candidates,
            attribution,
            movement_locked,
            read_only,
            viewer_slot,
            disallow_player_spatial,
            team_based,
            in_init,
            objective_sites,
        }
    }

    pub(crate) fn context(&mut self) -> GametypeContext<'_> {
        let viewer_slot = self.viewer_slot;
        let in_init = self.in_init;
        GametypeContext::with_viewer(self, viewer_slot, in_init)
    }

    fn set_movement_locked(&mut self, locked: bool) {
        if *self.movement_locked == locked {
            return;
        }
        *self.movement_locked = locked;
    }

    fn ensure_mutable(&self, name: &str) -> ServerResult<()> {
        if self.read_only && (name == "rand" || is_mutating(name)) {
            Err(ServerError::new(format!(
                "`g.{name}` is not available in a read-only hook"
            )))
        } else {
            Ok(())
        }
    }

    fn slot(&self, value: &ScriptValue, field: &str) -> ServerResult<u8> {
        let slot = expect_int(value, field)?;
        u8::try_from(slot)
            .ok()
            .filter(|slot| *slot < 64)
            .ok_or_else(|| ServerError::new(format!("{field} must be in 0..64")))
    }

    fn player(&self, slot: u8) -> Option<qf_sim::combat::player::Player> {
        self.sim.map().get_player(usize::from(slot))
    }

    fn player_position_visible(&self, target_slot: u8) -> bool {
        let Some(viewer_slot) = self.viewer_slot else {
            return true;
        };
        if viewer_slot == target_slot {
            return true;
        }
        let Some(viewer) = self.player(viewer_slot) else {
            return false;
        };
        if viewer.team.is_spectator() {
            return true;
        }
        let Some(target) = self.player(target_slot) else {
            return false;
        };
        if self.team_based && viewer.team == target.team && viewer.team.is_playing() {
            return true;
        }
        let Some(viewer_walk) = self.sim.map().player(viewer_slot) else {
            return false;
        };
        let Some(target_walk) = self.sim.map().player(target_slot) else {
            return false;
        };
        self.spatial_trace(
            viewer_walk.eye_position(),
            target_walk.eye_position(),
            Vec3::ZERO,
            Vec3::ZERO,
        )
        .fraction
            >= 1.0
    }

    fn viewer_can_observe_point(&self, viewer_slot: u8, origin: Vec3) -> bool {
        let Some(viewer) = self.player(viewer_slot) else {
            return false;
        };
        if viewer.team.is_spectator() {
            return true;
        }
        let Some(viewer_walk) = self.sim.map().player(viewer_slot) else {
            return false;
        };
        self.spatial_trace(viewer_walk.eye_position(), origin, Vec3::ZERO, Vec3::ZERO)
            .fraction
            >= 1.0
            || self
                .objective_sites
                .iter()
                .any(|(_, site)| (*site - origin).length_squared() <= 1.0)
            || self
                .sim
                .dynamic_models()
                .iter()
                .any(|model| (model.origin - origin).length_squared() <= 1.0)
            || self
                .sim
                .map()
                .player_slots()
                .into_iter()
                .filter(|&slot| self.player_position_visible(slot))
                .filter_map(|slot| self.player(slot))
                .any(|player| (player.origin - origin).length_squared() <= 1.0)
    }

    fn time_ms(&self) -> i64 {
        self.sim.map().tick().saturating_mul(8).min(i64::MAX as u64) as i64
    }

    fn spatial_trace(&self, start: Vec3, end: Vec3, mins: Vec3, maxs: Vec3) -> PmTrace {
        let movers = self.sim.map().mover_poses();
        MoverWorld::new(self.world, self.models, movers).trace(
            start,
            mins,
            maxs,
            end,
            CONTENTS_SOLID,
        )
    }

    fn bump_slot_revision(&mut self, slot: u8) {
        let revision = &mut self.slot_revisions[usize::from(slot)];
        *revision = revision.wrapping_add(1);
    }

    fn set_team(&mut self, slot: u8, team: Team) {
        if self.player(slot).is_some_and(|player| player.team != team) {
            self.bump_slot_revision(slot);
        }
        let _ = self
            .sim
            .map_mut()
            .with_player_mut(usize::from(slot), |player| {
                player.team = team;
                if team.is_spectator() {
                    player.alive = false;
                }
            });
    }

    fn set_float(&mut self, slot: u8, value: f32, health: bool) {
        let before = self
            .player(slot)
            .map(|player| (player.health, player.armor));
        let _ = self
            .sim
            .map_mut()
            .with_player_mut(usize::from(slot), |player| {
                if health {
                    player.health = value.max(0.0);
                } else {
                    player.armor = value.max(0.0);
                }
            });
        if self.attribution.is_some()
            && let Some(((health_before, armor_before), (health_after, armor_after))) = before.zip(
                self.player(slot)
                    .map(|player| (player.health, player.armor)),
            )
        {
            let applied =
                (health_before - health_after).max(0.0) + (armor_before - armor_after).max(0.0);
            self.emit_damage_feedback(slot, applied);
        }
    }

    fn emit_damage_feedback(&mut self, victim: u8, applied_damage: f32) {
        if !applied_damage.is_finite() || applied_damage <= 0.0 {
            return;
        }
        let Ok(victim_id) = SlotId::new(victim) else {
            return;
        };
        if let Ok(event) = NetGameEvent::victim_damage_feedback(victim_id, applied_damage) {
            self.emitted.push(event);
        }
        if let Some(attacker) = self
            .attribution
            .and_then(|attribution| attribution.attacker)
            .filter(|attacker| *attacker != victim)
            && let Ok(attacker_id) = SlotId::new(attacker)
            && let Ok(event) =
                NetGameEvent::hit_confirmation(attacker_id, victim_id, applied_damage)
        {
            self.emitted.push(event);
        }
    }

    fn emit(&mut self, kind: &str, fields: &BTreeMap<String, ScriptValue>) -> ServerResult<()> {
        match kind {
            "explosion" => {
                let origin = fields
                    .get("origin")
                    .map(|v| expect_vec3(v, "origin"))
                    .transpose()?
                    .unwrap_or(Vec3::ZERO);
                self.emitted.push(NetGameEvent::Explosion { origin });
            }
            "killed" => {
                let victim = fields
                    .get("victim")
                    .map(|v| self.slot(v, "victim"))
                    .transpose()?
                    .ok_or_else(|| ServerError::new("killed event requires victim"))?;
                let attacker = fields
                    .get("attacker")
                    .map(|v| expect_int(v, "attacker"))
                    .transpose()?
                    .and_then(|value| u8::try_from(value).ok())
                    .filter(|slot| *slot < 64);
                let weapon = self
                    .attribution
                    .map(|attribution| attribution.weapon)
                    .or_else(|| {
                        attacker.and_then(|slot| {
                            self.player(slot)
                                .and_then(|player| player.inventory.selected())
                        })
                    })
                    .unwrap_or(WeaponId::Gunblade);
                if let Some(candidate) = self
                    .kill_candidates
                    .iter_mut()
                    .find(|candidate| candidate.0 == victim)
                {
                    *candidate = (victim, attacker, weapon);
                } else {
                    self.kill_candidates.push((victim, attacker, weapon));
                }
            }
            "announcement" => {
                let text = fields
                    .get("text")
                    .map(|v| expect_string(v, "text"))
                    .transpose()?
                    .unwrap_or_default();
                self.emitted.push(NetGameEvent::Announcement { text });
            }
            _ => self.emitted.push(NetGameEvent::Announcement {
                text: kind.to_owned(),
            }),
        }
        Ok(())
    }
}

pub(crate) fn set_player_movement_locked(
    sim: &mut Sim,
    unlocked_stats: &mut BTreeMap<u8, PmoveStats>,
    slot: u8,
    locked: bool,
) {
    let Some(mut player) = sim.map().player(slot).cloned() else {
        return;
    };
    if locked {
        if unlocked_stats.contains_key(&slot) {
            return;
        }
        unlocked_stats.insert(slot, player.state.stats);
        player.state.stats.features &= !(PMFEAT_JUMP | PMFEAT_DASH | PMFEAT_WALLJUMP);
        player.state.stats.max_speed = 100;
        player.state.stats.dash_speed = 0;
    } else {
        let Some(stats) = unlocked_stats.remove(&slot) else {
            return;
        };
        player.state.stats = stats;
    }
    sim.map_mut().set_player_preserving_teleport(slot, player);
}
impl GametypeAccess for GameAccess<'_> {
    fn set_in_init(&mut self, in_init: bool) {
        self.in_init = in_init;
    }

    fn call(&mut self, name: &str, args: &[ScriptValue]) -> ServerResult<ScriptValue> {
        validate_gametype_args(name, args)?;
        self.ensure_mutable(name)?;
        if self.disallow_player_spatial
            && matches!(
                name,
                "origin" | "velocity" | "forward" | "players_in_los_radius"
            )
        {
            return Err(ServerError::new(format!(
                "`g.{name}` is not available in a spatially restricted hook"
            )));
        }
        use ScriptValue::{Array, Bool, Float, Int, Map, String, Unit};
        let result = match name {
            "now" => Int(self.time_ms()),
            "rand" => {
                let count = usize::try_from(expect_int(&args[0], "count")?)
                    .map_err(|_| ServerError::new("rand count is too large"))?;
                Int(self.rng.below(count) as i64)
            }
            "cvar" => {
                let key = expect_string(&args[0], "key")?;
                String(self.cvars.get(&key).cloned().unwrap_or_default())
            }
            "entities_by_classname" | "entities_by_targetname" => {
                let key = expect_string(&args[0], "name")?;
                let indices = if name == "entities_by_classname" {
                    self.catalog.by_classname(&key)
                } else {
                    self.catalog.by_targetname(&key)
                };
                Array(
                    indices
                        .into_iter()
                        .filter_map(|index| {
                            self.catalog.get(index).map(|entry| entry.script_value())
                        })
                        .collect(),
                )
            }
            "explosives" => Array(self.catalog.explosives(&expect_string(&args[0], "target")?)),
            "trace" => {
                let start = expect_vec3(&args[0], "start")?;
                let end = expect_vec3(&args[1], "end")?;
                let mins = expect_vec3(&args[2], "mins")?;
                let maxs = expect_vec3(&args[3], "maxs")?;
                validate_bounds(mins, maxs)?;
                let trace = self.spatial_trace(start, end, mins, maxs);
                let mut fields = BTreeMap::new();
                fields.insert(
                    "fraction".into(),
                    Float(f64::from(trace.fraction.clamp(0.0, 1.0))),
                );
                fields.insert("end".into(), vec3_value(trace.end_position));
                fields.insert("normal".into(), vec3_value(trace.plane_normal));
                fields.insert("start_solid".into(), Bool(trace.start_solid));
                Map(fields)
            }
            "los" => {
                let start = expect_vec3(&args[0], "start")?;
                let end = expect_vec3(&args[1], "end")?;
                Bool(
                    self.spatial_trace(start, end, Vec3::ZERO, Vec3::ZERO)
                        .fraction
                        >= 1.0,
                )
            }
            "in_world" => Bool(self.in_world(expect_vec3(&args[0], "point")?)),
            "box_overlaps" => {
                let a_min = expect_vec3(&args[0], "a_mins")?;
                let a_max = expect_vec3(&args[1], "a_maxs")?;
                let b_min = expect_vec3(&args[2], "b_mins")?;
                let b_max = expect_vec3(&args[3], "b_maxs")?;
                validate_bounds(a_min, a_max)?;
                validate_bounds(b_min, b_max)?;
                Bool((0..3).all(|axis| a_min[axis] <= b_max[axis] && a_max[axis] >= b_min[axis]))
            }
            "players_in_los_radius" => {
                let origin = expect_vec3(&args[0], "origin")?;
                let radius = expect_number(&args[1], "radius")? as f32;
                let team_id = expect_int(&args[2], "team")?;
                let team = if team_id == -1 {
                    None
                } else {
                    Team::from_index(team_id)
                };
                if team_id != -1 && team.is_none() {
                    return Err(ServerError::new("team must be -1..=2"));
                }
                if self
                    .viewer_slot
                    .is_some_and(|viewer| !self.viewer_can_observe_point(viewer, origin))
                {
                    return Ok(Array(Vec::new()));
                }
                let slots = self
                    .sim
                    .players_in_los_radius(self.world, self.models, origin, radius, team)
                    .into_iter()
                    .filter(|&slot| self.player_position_visible(slot))
                    .collect::<Vec<_>>();
                Array(slots.into_iter().map(|slot| Int(i64::from(slot))).collect())
            }
            "players" => Array(
                self.sim
                    .map()
                    .player_slots()
                    .into_iter()
                    .map(|slot| {
                        let mut fields = BTreeMap::new();
                        fields.insert("id".into(), Int(i64::from(slot)));
                        Map(fields)
                    })
                    .collect(),
            ),
            "team" | "alive" | "is_spectator" | "origin" | "velocity" | "forward" | "health"
            | "armor" | "stat" => {
                let slot = self.slot(&args[0], "id")?;
                let player = self.player(slot);
                match name {
                    "team" => Int(player.map_or(2, |player| player.team.index() as i64)),
                    "alive" => Bool(player.is_some_and(|player| player.alive)),
                    "is_spectator" => Bool(player.is_none_or(|player| player.team.is_spectator())),
                    "origin" => vec3_value(if self.player_position_visible(slot) {
                        player.as_ref().map_or(Vec3::ZERO, |player| player.origin)
                    } else {
                        Vec3::ZERO
                    }),
                    "velocity" => vec3_value(if self.player_position_visible(slot) {
                        player.as_ref().map_or(Vec3::ZERO, |player| player.velocity)
                    } else {
                        Vec3::ZERO
                    }),
                    "forward" => vec3_value(if self.player_position_visible(slot) {
                        player
                            .as_ref()
                            .map_or(Vec3::ZERO, |player| player.forward())
                    } else {
                        Vec3::ZERO
                    }),
                    "health" => Float(f64::from(if self.player_position_visible(slot) {
                        player.map_or(0.0, |player| player.health)
                    } else {
                        0.0
                    })),
                    "armor" => Float(f64::from(if self.player_position_visible(slot) {
                        player.map_or(0.0, |player| player.armor)
                    } else {
                        0.0
                    })),
                    "stat" => {
                        let key = expect_string(&args[1], "key")?;
                        let visible = self.viewer_slot.is_none_or(|viewer| {
                            viewer == slot
                                || self
                                    .player(viewer)
                                    .is_some_and(|viewer_player| viewer_player.team.is_spectator())
                                || (self.team_based
                                    && self.player(viewer).zip(player.as_ref()).is_some_and(
                                        |(viewer_player, target_player)| {
                                            viewer_player.team.is_playing()
                                                && viewer_player.team == target_player.team
                                        },
                                    ))
                        });
                        Int(if visible {
                            player
                                .and_then(|player| player.stats.get(&key).copied())
                                .unwrap_or(0)
                        } else {
                            0
                        })
                    }
                    _ => unreachable!(),
                }
            }
            "register_objective_site" => {
                if !self.in_init {
                    return Err(ServerError::new(
                        "objective site registration is allowed only during gametype init",
                    ));
                }
                let label = expect_string(&args[0], "label")?;
                let origin = expect_vec3(&args[1], "origin")?;
                if !self.catalog.is_static_objective_origin(origin) {
                    return Err(ServerError::new(
                        "objective site origin is not derived from a static catalog entity",
                    ));
                }
                if label.is_empty() || label.len() > 64 {
                    return Err(ServerError::new(
                        "objective site label must contain 1..=64 bytes",
                    ));
                }
                if let Some((_, stored)) = self
                    .objective_sites
                    .iter_mut()
                    .find(|(stored_label, _)| *stored_label == label)
                {
                    *stored = origin;
                } else {
                    if self.objective_sites.len() >= 256 {
                        return Err(ServerError::new("objective site limit exceeded"));
                    }
                    self.objective_sites.push((label, origin));
                }
                Unit
            }
            "set_team" => {
                let slot = self.slot(&args[0], "id")?;
                let team = Team::from_index(expect_int(&args[1], "team")?)
                    .ok_or_else(|| ServerError::new("team must be 0..=2"))?;
                self.set_team(slot, team);
                Unit
            }
            "spawn_at" => {
                let slot = self.slot(&args[0], "id")?;
                let origin = expect_vec3(&args[1], "origin")?;
                let yaw = expect_number(&args[2], "yaw")? as f32;
                self.sim.set_alive(slot, true);
                if self.player(slot).is_some() {
                    self.bump_slot_revision(slot);
                }
                self.sim
                    .map_mut()
                    .set_player_motion(slot, origin, Vec3::ZERO, yaw, 0.0);
                Unit
            }
            "ghost" => {
                let slot = self.slot(&args[0], "id")?;
                if self.player(slot).is_some_and(|player| player.alive) {
                    self.bump_slot_revision(slot);
                }
                self.sim.set_alive(slot, false);
                Unit
            }
            "set_noclip" => {
                let slot = self.slot(&args[0], "id")?;
                let noclip = expect_bool(&args[1], "noclip")?;
                if self.sim.noclip(slot) != noclip {
                    self.bump_slot_revision(slot);
                }
                self.sim.set_noclip(slot, noclip);
                Unit
            }
            "set_health" | "set_armor" => {
                let slot = self.slot(&args[0], "id")?;
                let value = expect_number(&args[1], "amount")? as f32;
                self.set_float(slot, value, name == "set_health");
                Unit
            }
            "apply_damage" => {
                let slot = self.slot(&args[0], "id")?;
                let amount = expect_number(&args[1], "amount")? as f32;
                let before = self
                    .player(slot)
                    .map(|player| (player.health, player.armor));
                let killed = self
                    .sim
                    .apply_player_damage(usize::from(slot), amount)
                    .unwrap_or(false);
                let applied_damage = before
                    .zip(
                        self.player(slot)
                            .map(|player| (player.health, player.armor)),
                    )
                    .map(
                        |((health_before, armor_before), (health_after, armor_after))| {
                            (health_before - health_after).max(0.0)
                                + (armor_before - armor_after).max(0.0)
                        },
                    )
                    .unwrap_or(0.0);
                self.emit_damage_feedback(slot, applied_damage);
                if killed {
                    let attribution = self.attribution.unwrap_or(DamageAttribution {
                        attacker: None,
                        weapon: WeaponId::Gunblade,
                    });
                    self.kill_candidates
                        .push((slot, attribution.attacker, attribution.weapon));
                }
                Bool(killed)
            }
            "radius_damage" => {
                let origin = expect_vec3(&args[0], "origin")?;
                let radius = expect_number(&args[1], "radius")?;
                let damage = expect_number(&args[2], "damage")?;
                let falloff = expect_number(&args[3], "falloff")? != 0.0;
                let hits = self.sim.radius_damage(
                    self.world,
                    self.models,
                    origin,
                    radius,
                    damage,
                    falloff,
                );
                Array(
                    hits.into_iter()
                        .map(|(victim, amount)| {
                            let mut fields = BTreeMap::new();
                            fields.insert("victim".into(), Int(victim as i64));
                            fields.insert("amount".into(), Float(amount));
                            Map(fields)
                        })
                        .collect(),
                )
            }
            "give_weapon" => {
                let slot = self.slot(&args[0], "id")?;
                let name = expect_string(&args[1], "weapon")?;
                let weapon =
                    WeaponId::from_name(&name).ok_or_else(|| ServerError::new("unknown weapon"))?;
                let ammo = u32::try_from(expect_int(&args[2], "ammo")?)
                    .map_err(|_| ServerError::new("ammo must be non-negative"))?;
                if let Some(inventory) = self.sim.map_mut().inventory_mut(slot) {
                    inventory.give_weapon(weapon, ammo);
                }
                Unit
            }
            "clear_weapons" => {
                let slot = self.slot(&args[0], "id")?;
                if let Some(inventory) = self.sim.map_mut().inventory_mut(slot) {
                    inventory.clear();
                }
                Unit
            }
            "select_weapon" => {
                let slot = self.slot(&args[0], "id")?;
                let name = expect_string(&args[1], "weapon")?;
                let weapon =
                    WeaponId::from_name(&name).ok_or_else(|| ServerError::new("unknown weapon"))?;
                if let Some(inventory) = self.sim.map_mut().inventory_mut(slot) {
                    inventory.request_select(weapon);
                }
                Unit
            }
            "set_infinite_ammo" => {
                let slot = self.slot(&args[0], "id")?;
                let value = expect_bool(&args[1], "enabled")?;
                if let Some(inventory) = self.sim.map_mut().inventory_mut(slot) {
                    inventory.set_infinite_ammo(value);
                }
                Unit
            }
            "set_movement_locked" => {
                let locked = expect_bool(&args[0], "locked")?;
                self.set_movement_locked(locked);
                Unit
            }
            "set_stat" => {
                let slot = self.slot(&args[0], "id")?;
                let key = expect_string(&args[1], "key")?;
                let value = expect_int(&args[2], "value")?;
                let _ = self
                    .sim
                    .map_mut()
                    .with_player_mut(usize::from(slot), |player| {
                        player.stats.insert(key, value);
                    });
                Unit
            }
            "set_world_model" => {
                let id = u32::from(self.slot(&args[0], "id")?);
                let model = expect_string(&args[1], "model")?;
                let origin = expect_vec3(&args[2], "origin")?;
                let yaw = expect_number(&args[3], "yaw")? as f32;
                self.sim
                    .set_dynamic_model_with_skin(id, &model, None, origin, yaw);
                Unit
            }
            "clear_world_model" => {
                let id = u32::from(self.slot(&args[0], "id")?);
                self.sim.clear_dynamic_model(id);
                Unit
            }
            "schedule_timer" => {
                let delay = expect_int(&args[0], "delay_ms")?;
                let repeat = expect_int(&args[1], "repeat_ms")?;
                let tag = expect_string(&args[2], "tag")?;
                let payload = expect_int(&args[3], "payload")?;
                if delay < 0 || repeat < 0 || delay > 1_000_000_000 || repeat > 1_000_000_000 {
                    return Err(ServerError::new("timer intervals are out of range"));
                }
                let id = self.sim.schedule_sim_timer(SimTimerSpec {
                    delay_ms: delay,
                    repeat_ms: (repeat > 0).then_some(repeat),
                    tag,
                    payload,
                });
                Int(i64::from(id.0))
            }
            "cancel_timer" => {
                let id = u32::try_from(expect_int(&args[0], "timer id")?)
                    .map_err(|_| ServerError::new("timer id is out of range"))?;
                let cancelled = self.sim.cancel_sim_timer(TimerId(id));
                self.due_timers.retain(|timer| timer.id != TimerId(id));
                Bool(cancelled)
            }
            "clear_timers" => {
                self.sim.clear_sim_timers();
                self.due_timers.clear();
                Unit
            }
            "take_due_timers" => {
                self.due_timers
                    .sort_by_key(|timer| (timer.id, timer.due_ms));
                Array(
                    std::mem::take(self.due_timers)
                        .into_iter()
                        .map(|timer| {
                            let mut fields = BTreeMap::new();
                            fields.insert("id".into(), Int(i64::from(timer.id.0)));
                            fields.insert("tag".into(), String(timer.tag));
                            fields.insert("payload".into(), Int(timer.payload));
                            fields.insert("due_ms".into(), Int(timer.due_ms));
                            Map(fields)
                        })
                        .collect(),
                )
            }
            "destroy_mover" => {
                let lump = usize::try_from(expect_int(&args[0], "lump")?)
                    .map_err(|_| ServerError::new("lump is out of range"))?;
                Bool(self.sim.map_mut().destroy_explosive(lump))
            }
            "reset_movers" => {
                self.sim.map_mut().reset_explosives();
                Unit
            }
            "use_entity" => {
                let lump = usize::try_from(expect_int(&args[0], "lump")?)
                    .map_err(|_| ServerError::new("lump is out of range"))?;
                let now = self.time_ms();
                self.sim.map_mut().activate(lump, now);
                Unit
            }
            "emit" => {
                let kind = expect_string(&args[0], "kind")?;
                let ScriptValue::Map(fields) = &args[1] else {
                    return Err(ServerError::new("emit payload must be a map"));
                };
                self.emit(&kind, fields)?;
                Unit
            }
            _ => return Err(ServerError::new(format!("unknown gametype API `g.{name}`"))),
        };
        validate_gametype_result(name, &result)?;
        Ok(result)
    }
}

impl GameAccess<'_> {
    fn in_world(&self, point: Vec3) -> bool {
        if !point.to_array().into_iter().all(f32::is_finite) {
            return false;
        }
        self.models.model_bounds(0).is_none_or(|(mins, maxs)| {
            (0..3).all(|axis| point[axis] >= mins[axis] - 64.0 && point[axis] <= maxs[axis] + 64.0)
        })
    }
}

fn is_mutating(name: &str) -> bool {
    matches!(
        name,
        "register_objective_site"
            | "set_team"
            | "spawn_at"
            | "ghost"
            | "set_noclip"
            | "set_health"
            | "set_armor"
            | "apply_damage"
            | "give_weapon"
            | "clear_weapons"
            | "select_weapon"
            | "set_infinite_ammo"
            | "set_movement_locked"
            | "set_stat"
            | "set_world_model"
            | "clear_world_model"
            | "schedule_timer"
            | "cancel_timer"
            | "clear_timers"
            | "take_due_timers"
            | "destroy_mover"
            | "reset_movers"
            | "use_entity"
            | "emit"
    )
}

fn validate_gametype_args(name: &str, args: &[ScriptValue]) -> ServerResult<()> {
    use ScriptValue::{Bool, Int, Map, String};
    let valid = match (name, args) {
        ("now" | "players" | "clear_timers" | "take_due_timers" | "reset_movers", []) => true,
        ("rand", [Int(n)]) => *n > 0,
        (
            "cvar" | "entities_by_classname" | "entities_by_targetname" | "explosives",
            [String(_)],
        ) => true,
        ("trace", [_, _, _, _])
        | ("box_overlaps", [_, _, _, _])
        | ("radius_damage", [_, _, _, _])
        | ("set_world_model", [_, _, _, _])
        | ("schedule_timer", [Int(_), Int(_), String(_), Int(_)]) => true,
        ("los", [_, _])
        | ("stat", [_, String(_)])
        | ("set_team", [_, Int(_)])
        | ("set_noclip" | "set_infinite_ammo", [_, Bool(_)])
        | ("set_health" | "set_armor" | "apply_damage", [_, _])
        | ("select_weapon", [_, String(_)])
        | ("set_stat", [_, String(_), Int(_)])
        | ("cancel_timer" | "destroy_mover" | "use_entity", [Int(_)])
        | ("emit", [String(_), Map(_)]) => true,
        ("in_world", [_])
        | (
            "team" | "alive" | "is_spectator" | "origin" | "velocity" | "forward" | "health"
            | "armor" | "ghost" | "clear_weapons" | "clear_world_model",
            [_],
        ) => true,

        ("players_in_los_radius", [_, _, Int(team)]) => (-1..=2).contains(team),
        ("spawn_at", [_, _, _]) | ("give_weapon", [_, String(_), Int(_)]) => true,
        ("register_objective_site", [String(_), _]) => true,
        ("set_movement_locked", [Bool(_)]) => true,
        _ => false,
    };
    if !valid {
        return Err(ServerError::new(format!(
            "invalid arguments for `g.{name}`"
        )));
    }
    Ok(())
}

fn validate_gametype_result(name: &str, value: &ScriptValue) -> ServerResult<()> {
    use ScriptValue::{Array, Bool, Float, Int, Map, String, Unit};
    let valid = match name {
        "now" | "rand" | "stat" | "schedule_timer" => matches!(value, Int(_)),
        "team" => matches!(value, Int(value) if (0..=2).contains(value)),
        "cvar" => matches!(value, String(_)),
        "entities_by_classname"
        | "entities_by_targetname"
        | "explosives"
        | "players_in_los_radius"
        | "radius_damage"
        | "take_due_timers"
        | "players" => matches!(value, Array(_)),
        "trace" => matches!(value, Map(_)),
        "los" | "in_world" | "box_overlaps" | "alive" | "is_spectator" | "cancel_timer"
        | "destroy_mover" | "apply_damage" => matches!(value, Bool(_)),
        "origin" | "velocity" | "forward" => matches!(value, Array(values) if values.len() == 3),
        "health" | "armor" => matches!(value, Float(_) | Int(_)),
        "register_objective_site"
        | "set_team"
        | "spawn_at"
        | "ghost"
        | "set_noclip"
        | "set_health"
        | "set_armor"
        | "give_weapon"
        | "clear_weapons"
        | "select_weapon"
        | "set_infinite_ammo"
        | "set_movement_locked"
        | "set_stat"
        | "set_world_model"
        | "clear_world_model"
        | "clear_timers"
        | "reset_movers"
        | "use_entity"
        | "emit" => matches!(value, Unit),
        _ => false,
    };
    if !valid {
        return Err(ServerError::new(format!(
            "invalid return value from `g.{name}`"
        )));
    }
    Ok(())
}

fn expect_int(value: &ScriptValue, field: &str) -> ServerResult<i64> {
    if let ScriptValue::Int(value) = value {
        Ok(*value)
    } else {
        Err(ServerError::new(format!("{field} must be an integer")))
    }
}

fn expect_number(value: &ScriptValue, field: &str) -> ServerResult<f64> {
    let value = match value {
        ScriptValue::Int(v) => *v as f64,
        ScriptValue::Float(v) => *v,
        _ => return Err(ServerError::new(format!("{field} must be numeric"))),
    };
    if !value.is_finite() || value.abs() > MAX_COORDINATE {
        return Err(ServerError::new(format!(
            "{field} must be finite and bounded"
        )));
    }
    Ok(value)
}

fn expect_bool(value: &ScriptValue, field: &str) -> ServerResult<bool> {
    if let ScriptValue::Bool(value) = value {
        Ok(*value)
    } else {
        Err(ServerError::new(format!("{field} must be a boolean")))
    }
}

fn expect_string(value: &ScriptValue, field: &str) -> ServerResult<String> {
    if let ScriptValue::String(value) = value {
        Ok(value.clone())
    } else {
        Err(ServerError::new(format!("{field} must be a string")))
    }
}

fn expect_vec3(value: &ScriptValue, field: &str) -> ServerResult<Vec3> {
    let ScriptValue::Array(values) = value else {
        return Err(ServerError::new(format!("{field} must be a vector")));
    };
    if values.len() != 3 {
        return Err(ServerError::new(format!(
            "{field} must have three components"
        )));
    }
    let mut out = [0.0; 3];
    for (index, value) in values.iter().enumerate() {
        let component = expect_number(value, field)? as f32;
        if !component.is_finite() {
            return Err(ServerError::new(format!("{field} is out of range")));
        }
        out[index] = component;
    }
    Ok(Vec3::from_array(out))
}

fn validate_bounds(mins: Vec3, maxs: Vec3) -> ServerResult<()> {
    if (0..3).any(|axis| mins[axis] > maxs[axis] || maxs[axis] - mins[axis] > 4096.0) {
        Err(ServerError::new("trace bounds are invalid or too large"))
    } else {
        Ok(())
    }
}

fn vec3_value(value: Vec3) -> ScriptValue {
    ScriptValue::Array(
        value
            .to_array()
            .into_iter()
            .map(|v| ScriptValue::Float(f64::from(v)))
            .collect(),
    )
}

#[derive(Clone, Debug, Default)]
pub(crate) struct BotSnapshot {
    pub(crate) values: BTreeMap<String, ScriptValue>,
    pub(crate) movers: Vec<qf_sim::entities::MoverPose>,
}

pub(crate) struct BotAdapter<'a> {
    pub(crate) snapshot: &'a BotSnapshot,
    pub(crate) world: &'a dyn GameWorld,
    pub(crate) models: &'a dyn GameModels,
    pub(crate) rng: &'a mut Rng,
    decision: BotDecision,
}

impl<'a> BotAdapter<'a> {
    pub(crate) fn new(
        snapshot: &'a BotSnapshot,
        world: &'a dyn GameWorld,
        models: &'a dyn GameModels,
        rng: &'a mut Rng,
    ) -> Self {
        Self {
            snapshot,
            world,
            models,
            rng,
            decision: BotDecision::neutral(),
        }
    }

    pub(crate) fn context(&mut self) -> BotContext<'_> {
        BotContext::new(self)
    }
}

impl BotAccess for BotAdapter<'_> {
    fn call(&mut self, name: &str, args: &[ScriptValue]) -> ServerResult<ScriptValue> {
        use ScriptValue::{Bool, Float, Int, Map, Unit};
        let result =
            match name {
                "slot"
                | "team"
                | "now"
                | "alive"
                | "can_shoot"
                | "is_ready"
                | "can_ready"
                | "health"
                | "armor"
                | "origin"
                | "velocity"
                | "view_angles"
                | "inventory"
                | "team_counts"
                | "teammates"
                | "visible_enemies"
                | "visible_pickups"
                | "visible_projectiles"
                | "hud"
                | "objectives" => {
                    if !args.is_empty() {
                        return Err(ServerError::new(format!("{name} takes no arguments")));
                    }
                    self.snapshot.values.get(name).cloned().ok_or_else(|| {
                        ServerError::new(format!("missing frozen bot observation `{name}`"))
                    })?
                }
                "rand" => {
                    let [ScriptValue::Int(limit)] = args else {
                        return Err(ServerError::new("rand requires one integer"));
                    };
                    if !(1..=1_000_000).contains(limit) {
                        return Err(ServerError::new("rand limit must be in 1..=1000000"));
                    }
                    Int(self.rng.below(*limit as usize) as i64)
                }
                "trace" => {
                    let [start, end, mins, maxs] = args else {
                        return Err(ServerError::new("trace requires four vectors"));
                    };
                    let start = expect_vec3(start, "trace start")?;
                    let end = expect_vec3(end, "trace end")?;
                    let mins = expect_vec3(mins, "trace mins")?;
                    let maxs = expect_vec3(maxs, "trace maxs")?;
                    validate_bounds(mins, maxs)?;
                    let trace = MoverWorld::new(self.world, self.models, &self.snapshot.movers)
                        .trace(start, mins, maxs, end, CONTENTS_SOLID);
                    let mut fields = BTreeMap::new();
                    fields.insert(
                        "fraction".into(),
                        Float(f64::from(trace.fraction.clamp(0.0, 1.0))),
                    );
                    fields.insert("end".into(), vec3_value(trace.end_position));
                    fields.insert("normal".into(), vec3_value(trace.plane_normal));
                    fields.insert("start_solid".into(), Bool(trace.start_solid));
                    Map(fields)
                }
                "los" => {
                    let [start, end] = args else {
                        return Err(ServerError::new("los requires two vectors"));
                    };
                    let start = expect_vec3(start, "los start")?;
                    let end = expect_vec3(end, "los end")?;
                    let trace = MoverWorld::new(self.world, self.models, &self.snapshot.movers)
                        .trace(start, Vec3::ZERO, Vec3::ZERO, end, CONTENTS_SOLID);
                    Bool(trace.fraction >= 1.0)
                }
                "set_move" => {
                    let [forward, right, up, special, zoom] = args else {
                        return Err(ServerError::new("set_move requires five arguments"));
                    };
                    let forward = expect_number(forward, "forward")? as f32;
                    let right = expect_number(right, "right")? as f32;
                    let up = expect_number(up, "up")? as f32;
                    if ![forward, right, up]
                        .into_iter()
                        .all(|v| v.is_finite() && (-1.0..=1.0).contains(&v))
                    {
                        return Err(ServerError::new("movement axes must be in [-1, 1]"));
                    }
                    let special = expect_bool(special, "special")?;
                    let zoom = expect_bool(zoom, "zoom")?;
                    self.decision.walk = WalkCommand {
                        forward,
                        right,
                        up,
                        special,
                        zoom,
                        view_angles: self.decision.walk.view_angles,
                    };
                    Unit
                }
                "set_angles" => {
                    let [pitch, yaw] = args else {
                        return Err(ServerError::new("set_angles requires two arguments"));
                    };
                    let pitch = expect_number(pitch, "pitch")? as f32;
                    let yaw = expect_number(yaw, "yaw")? as f32;
                    if !pitch.is_finite()
                        || !(-90.0..=90.0).contains(&pitch)
                        || !yaw.is_finite()
                        || f64::from(yaw).abs() > 36_000.0
                    {
                        return Err(ServerError::new("view angles are out of range"));
                    }
                    self.decision.walk.view_angles = qf_math::ViewAngles::new(pitch, yaw, 0.0);
                    Unit
                }
                "set_fire" => {
                    let [fire] = args else {
                        return Err(ServerError::new("set_fire requires a boolean"));
                    };
                    let fire = expect_bool(fire, "fire")?;
                    let can_shoot =
                        matches!(self.snapshot.values.get("can_shoot"), Some(Bool(true)));
                    self.decision.weapon.fire = fire && can_shoot;
                    Unit
                }
                "select_weapon" => {
                    let [name] = args else {
                        return Err(ServerError::new("select_weapon requires a name"));
                    };
                    let name = expect_string(name, "weapon")?;
                    self.decision.weapon.select = Some(
                        WeaponId::from_name(&name)
                            .ok_or_else(|| ServerError::new("unknown weapon"))?,
                    );
                    Unit
                }
                "command" => {
                    let [name, command_args] = args else {
                        return Err(ServerError::new("command requires a name and arguments"));
                    };
                    if self.decision.commands.len() >= MAX_COMMANDS {
                        return Err(ServerError::new("bot command limit exceeded"));
                    }
                    let name = expect_string(name, "command name")?;
                    let command_args = expect_string(command_args, "command arguments")?;
                    validate_bot_command(&name, &command_args)?;
                    self.decision
                        .commands
                        .push((name, command_args.trim().to_owned()));
                    Unit
                }
                _ => return Err(ServerError::new(format!("unknown bot API method `{name}`"))),
            };
        Ok(result)
    }

    fn take_decision(&mut self) -> BotDecision {
        std::mem::replace(&mut self.decision, BotDecision::neutral())
    }

    fn discard_decision(&mut self) {
        self.decision = BotDecision::neutral();
    }
}

pub(crate) fn validate_bot_command(name: &str, args: &str) -> ServerResult<()> {
    if name.is_empty()
        || name.len() > 24
        || !name.is_ascii()
        || !name
            .bytes()
            .all(|byte| byte.is_ascii_lowercase() || byte.is_ascii_digit() || byte == b'_')
        || args.len() > 128
        || !args.is_ascii()
        || args
            .bytes()
            .any(|byte| byte.is_ascii_control() || matches!(byte, b';' | b'\\' | b'"' | b'\''))
    {
        return Err(ServerError::new("invalid bot command or arguments"));
    }
    let accepted = match name {
        "ready" | "notready" | "toggleready" | "spectate" | "spec" | "spectator" | "suicide"
        | "drop" => args.trim().is_empty(),
        "join" => matches!(args.trim(), "alpha" | "beta" | "any" | "spec" | "spectator"),
        "carrier" => matches!(args.trim(), "on" | "off" | "0" | "1"),
        "primary" | "secondary" => {
            let words = args.split_ascii_whitespace().collect::<Vec<_>>();
            !words.is_empty()
                && words.len() <= 2
                && words.iter().all(|word| WeaponId::from_name(word).is_some())
        }
        _ => false,
    };
    if accepted {
        Ok(())
    } else {
        Err(ServerError::new(
            "bot command is not allowed or has invalid arguments",
        ))
    }
}
