//! Shared presentation projection from authoritative network snapshots.
//!
//! Only players already materialized with a pose by `NetworkSession::snapshot`
//! are projected. Network roster metadata is used to decorate those poses, never
//! as a source of player position.

use qf_content::assets::paths::models;
use qf_content::bsp::lightgrid::GridLight;
use qf_math::{Vec3, ViewAngles};
use qf_render::model::DynamicProp;
use qf_sim::entities::DynamicModelView;

use crate::session::{NetPlayerView, SessionPlayer, SessionSnapshot};

const PLAYER_PROP_ID: u32 = 0x4000_0000;
const CARRIER_PROP_ID: u32 = 0x5000_0000;
const CARRIER_MODEL: &str = "models/objects/projectile/bomb/bomb_centered.md3";

/// Project the visible dynamic models, non-local players, and carried Bomb props.
///
/// `sample_light` is the active verified map's light-grid sampler. Both player
/// models and carried props are sampled at their presentation origins.
pub fn project_world_props(
    snapshot: &SessionSnapshot,
    network_players: &[NetPlayerView],
    mut sample_light: impl FnMut(Vec3) -> GridLight,
) -> Vec<DynamicProp> {
    project_props(
        &snapshot.dynamic_models,
        &snapshot.players,
        snapshot.chase_target,
        network_players,
        &mut sample_light,
    )
}

fn project_props(
    dynamic_models: &[DynamicModelView],
    players: &[SessionPlayer],
    chase_target: Option<usize>,
    network_players: &[NetPlayerView],
    sample_light: &mut impl FnMut(Vec3) -> GridLight,
) -> Vec<DynamicProp> {
    let mut props = Vec::new();
    for dynamic in dynamic_models {
        let light = sample_light(dynamic.origin);
        for model in &dynamic.models {
            props.push(DynamicProp {
                stable_id: dynamic.id,
                model: model.model.clone(),
                skin: dynamic.skin.clone(),
                attach_to_tag: model.attach_to_tag.clone(),
                origin: dynamic.origin,
                yaw_degrees: dynamic.yaw_degrees,
                animated: model.animated,
                visible: true,
                light,
            });
        }
    }

    for player in players
        .iter()
        .filter(|player| !player.is_local && player.alive && chase_target != Some(player.slot))
    {
        props.push(DynamicProp::player(
            PLAYER_PROP_ID | player.slot as u32,
            models::DEFAULT_PLAYER_MODEL.to_owned(),
            Some(models::DEFAULT_PLAYER_SKIN.to_owned()),
            player.origin,
            player.yaw,
            true,
            sample_light(player.origin),
        ));

        let carries_bomb = network_players
            .iter()
            .any(|network| usize::from(network.slot) == player.slot && network.is_carrier);
        if carries_bomb {
            let forward = ViewAngles::from_array([0.0, player.yaw, 0.0]).forward();
            let forward_2d =
                Vec3::new(forward.x, forward.y, 0.0).normalized_or(Vec3::new(1.0, 0.0, 0.0));
            let origin = player.origin - forward_2d * 12.0 + Vec3::Z * 16.0;
            props.push(DynamicProp {
                stable_id: CARRIER_PROP_ID | player.slot as u32,
                model: CARRIER_MODEL.to_owned(),
                skin: None,
                attach_to_tag: None,
                origin,
                yaw_degrees: player.yaw,
                animated: false,
                visible: true,
                light: sample_light(origin),
            });
        }
    }
    props
}

#[cfg(test)]
mod tests {
    use super::*;
    use qf_content::assets::EntityModelReference;
    use qf_sim::combat::Team;

    fn player(slot: usize, origin: Vec3, local: bool) -> SessionPlayer {
        SessionPlayer {
            slot,
            name: format!("PLAYER {slot}"),
            team: Team::Alpha,
            origin,
            yaw: 90.0,
            pitch: 0.0,
            alive: true,
            is_local: local,
        }
    }

    fn network_player(slot: u8, carrier: bool) -> NetPlayerView {
        NetPlayerView {
            slot,
            is_bot: false,
            is_carrier: carrier,
            firing_laser: false,
            teleport_seq: 0,
            velocity: Vec3::ZERO,
            health: 100,
            armor: 0,
            inventory: None,
        }
    }

    #[test]
    fn projection_keeps_dynamic_skin_and_only_projects_visible_player_poses() {
        let visible = player(2, Vec3::new(10.0, 20.0, 30.0), false);
        // Slot 3 models a redacted remote roster entry: network metadata alone
        // must never manufacture its absent pose at the world origin.
        let dynamic = DynamicModelView {
            id: 7,
            origin: Vec3::new(1.0, 2.0, 3.0),
            yaw_degrees: 45.0,
            models: vec![EntityModelReference {
                model: "models/test.md3".into(),
                attach_to_tag: None,
                animated: false,
            }],
            skin: Some("models/test_blue.skin".into()),
        };
        let props = project_props(
            &[dynamic],
            &[player(0, Vec3::ZERO, true), visible.clone()],
            None,
            &[network_player(2, true), network_player(3, true)],
            &mut |_| GridLight::default(),
        );
        assert_eq!(props.len(), 3);
        assert_eq!(props[0].skin.as_deref(), Some("models/test_blue.skin"));
        assert_eq!(props[1].stable_id, PLAYER_PROP_ID | 2);
        assert_eq!(props[1].origin, visible.origin);
        assert_eq!(props[2].stable_id, CARRIER_PROP_ID | 2);
        assert_eq!(props[2].model, CARRIER_MODEL);
        assert!(props.iter().all(|prop| prop.origin != Vec3::ZERO));
    }

    #[test]
    fn projection_omits_local_chased_and_dead_players() {
        let players = [
            player(0, Vec3::ZERO, true),
            player(1, Vec3::new(1.0, 0.0, 0.0), false),
            player(2, Vec3::new(2.0, 0.0, 0.0), false),
        ];
        let mut dead = player(3, Vec3::new(3.0, 0.0, 0.0), false);
        dead.alive = false;
        let props = project_props(
            &[],
            &[
                players[0].clone(),
                players[1].clone(),
                players[2].clone(),
                dead,
            ],
            Some(2),
            &[],
            &mut |_| GridLight::default(),
        );
        assert_eq!(props.len(), 1);
        assert_eq!(props[0].stable_id, PLAYER_PROP_ID | 1);
    }
}
