//! Script-HUD synchronization and script-event extraction for local sessions.
//!
//! This module translates the GameHost's bomb HUD dictionary and Freeplay
//! `"can_shoot"` value into client data, and converts script game events into
//! spawn, explosion, kill, and announcement queues consumed by a frame step.

use std::collections::BTreeMap;

use qf_game::{GameEvent, GameHost};
use qf_math::Vec3;
use qf_sim::combat::WeaponId;
use qf_sim::value::Value;

use super::types::BombHud;

pub(crate) struct HudEventExtraction {
    pub spawn: Option<(Vec3, f32)>,
    pub explosions: Vec<Vec3>,
    pub kills: Vec<(Option<usize>, usize, WeaponId)>,
    pub announcements: Vec<String>,
}

pub(crate) fn refresh_bomb_hud(host: &mut GameHost, player: usize) -> Option<(BombHud, i32)> {
    host.with_hud(player, BombHud::from_values).ok().map(|hud| {
        let carrier_pref = hud.carrier_pref;
        (hud, carrier_pref as i32)
    })
}

pub(crate) fn refresh_freeplay_hud(host: &mut GameHost, player: usize) -> Option<bool> {
    host.hud(player)
        .ok()
        .and_then(|values| match values.get("can_shoot") {
            Some(Value::Bool(value)) => Some(*value),
            _ => None,
        })
}

pub(crate) fn extract_hud_events(
    events: Vec<GameEvent>,
    player: usize,
    last_fired_weapon: &BTreeMap<usize, WeaponId>,
) -> HudEventExtraction {
    let mut extraction = HudEventExtraction {
        spawn: None,
        explosions: Vec::new(),
        kills: Vec::new(),
        announcements: Vec::new(),
    };
    for event in events {
        match event.kind.as_str() {
            "spawn" if event.int("player") == Some(player as i64) => {
                if let Some(origin) = event.vec3("origin") {
                    extraction.spawn = Some((origin, event.float("yaw").unwrap_or(0.0) as f32));
                }
            }
            "explosion" => {
                if let Some(origin) = event.vec3("origin") {
                    extraction.explosions.push(origin);
                }
            }
            "killed" => {
                if let Some(victim) = event.int("victim").and_then(|id| usize::try_from(id).ok()) {
                    let attacker = event
                        .int("attacker")
                        .and_then(|id| usize::try_from(id).ok());
                    let weapon = attacker
                        .and_then(|id| last_fired_weapon.get(&id).copied())
                        .unwrap_or(WeaponId::Gunblade);
                    extraction.kills.push((attacker, victim, weapon));
                }
            }
            "round_won" | "match_won" | "bomb_planted" | "bomb_armed" | "bomb_defused"
            | "bomb_exploded" => {
                let text = match event.kind.as_str() {
                    "round_won" => "ROUND WON",
                    "match_won" => "MATCH WON",
                    "bomb_planted" => "BOMB PLANTED",
                    "bomb_armed" => "BOMB ARMED",
                    "bomb_defused" => "BOMB DEFUSED",
                    "bomb_exploded" => "BOMB EXPLODED",
                    _ => "",
                };
                extraction.announcements.push(text.to_owned());
            }
            _ => {}
        }
    }
    extraction
}
