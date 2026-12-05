#[cfg(test)]
#[allow(clippy::module_inception)]
mod tests {
    use crate::combat::pickups::PickupEvent;
    use crate::combat::{Inventory, Projectile, WeaponEvent, WeaponId};
    use crate::entities::{MoverPose, TriggerEvent};
    use crate::movement::pmove::{PmEvent, PredictedEvent};
    use crate::sound::*;
    use qf_content::bsp::entities::parse_entities;
    use qf_math::Vec3;

    fn pose(entity: usize, z: f32) -> MoverPose {
        MoverPose {
            entity,
            model: 1,
            origin: qf_math::Vec3::new(0.0, 0.0, z),
            angles: qf_math::Vec3::ZERO,
        }
    }

    #[test]
    fn door_plays_start_then_stop_and_plat_loops() {
        let entities = parse_entities(
            r#"{ "classname" "worldspawn" }
            { "classname" "func_door" "model" "*1" }
            { "classname" "func_plat" "model" "*2" }
            { "classname" "func_door" "model" "*3" "noise_start" "silent" }
            { "classname" "func_button" "model" "*4" }"#,
        )
        .unwrap();
        let bounds = vec![([0.0; 3], [0.0; 3]); 5];
        let mut m = MoverSounds::from_entities(&entities, &bounds);
        assert_eq!(m.sounds().len(), 3);
        assert!(
            m.update(&[pose(1, 0.0), pose(2, 0.0), pose(3, 0.0)], 0.01)
                .is_empty()
        );
        let ev = m.update(&[pose(1, 1.0), pose(2, 1.0), pose(3, 1.0)], 0.01);
        let plays = ev
            .iter()
            .filter(|e| matches!(e, SoundEvent::Play { .. }))
            .count();
        let loops = ev
            .iter()
            .filter(|e| matches!(e, SoundEvent::LoopStart { .. }))
            .count();
        assert_eq!((plays, loops), (1, 1));
        let still = [pose(1, 1.0), pose(2, 1.0), pose(3, 1.0)];
        assert!(m.update(&still, 0.05).is_empty());
        let ev = m.update(&still, 0.06);
        let plays = ev
            .iter()
            .filter(|e| matches!(e, SoundEvent::Play { .. }))
            .count();
        let stops = ev
            .iter()
            .filter(|e| matches!(e, SoundEvent::LoopStop { .. }))
            .count();
        assert_eq!((plays, stops), (2, 1));
    }

    fn speakers(text: &str) -> SpeakerSet {
        SpeakerSet::from_entities(&parse_entities(text).unwrap())
    }
    #[test]
    fn speaker_from_entity_handles_matching_and_warnings() {
        let entities = parse_entities(
            r#"{ "classname" "info_player_start" }
            { "classname" "target_speaker" "origin" "0 0 0" }
            { "classname" "target_speaker" "noise" "missing-origin" }
            { "classname" "Target_Speaker" "origin" "1 2 3" "noise" " fan "
              "targetname" "alarm" "spawnflags" "1" "volume" "2" }"#,
        )
        .unwrap();
        assert_eq!(Speaker::from_entity(0, &entities[0]), Ok(None));
        assert_eq!(
            Speaker::from_entity(1, &entities[1]).unwrap_err().message,
            "target_speaker with no noise"
        );
        assert!(
            Speaker::from_entity(2, &entities[2])
                .unwrap_err()
                .message
                .contains("no valid origin")
        );
        let speaker = Speaker::from_entity(3, &entities[3]).unwrap().unwrap();
        assert_eq!(speaker.entity, 3);
        assert_eq!(speaker.noise, "fan");
        assert_eq!(speaker.origin, Vec3::new(1.0, 2.0, 3.0));
        assert_eq!(speaker.volume, 1.0);
        assert_eq!(speaker.targetname.as_deref(), Some("alarm"));
        assert!(speaker.looping_on);
    }

    #[test]
    fn speaker_trigger_toggles_loops_and_positions_one_shots() {
        let mut looping = Speaker {
            entity: 7,
            targetname: None,
            origin: Vec3::ONE,
            noise: "loop".into(),
            volume: 0.5,
            attenuation: ATTN_NORM,
            spawnflags: SPEAKER_LOOPED_OFF,
            looping_on: false,
        };
        assert!(matches!(
            looping.trigger(None),
            SoundEvent::LoopStart { key: 7, .. }
        ));
        assert_eq!(looping.trigger(None), looping.loop_stop());

        let mut relative = Speaker {
            entity: 8,
            targetname: None,
            origin: Vec3::ONE,
            noise: "shot".into(),
            volume: 1.0,
            attenuation: ATTN_STATIC,
            spawnflags: SPEAKER_RELATIVE,
            looping_on: false,
        };
        let event = relative.trigger(None);
        assert_eq!(
            event,
            SoundEvent::Play {
                sound: SoundName::Path("shot".into()),
                position: SoundPosition::World {
                    origin: Vec3::ONE,
                    attenuation: ATTN_STATIC,
                },
                volume: 1.0,
                channel: SoundChannel::Voice,
            }
        );
        relative.spawnflags = SPEAKER_ACTIVATOR;
        assert!(matches!(
            relative.trigger(Some(Vec3::splat(9.0))),
            SoundEvent::Play {
                position: SoundPosition::Local,
                ..
            }
        ));
    }

    #[test]
    fn mover_sound_from_entity_uses_noise_rules_and_bounds() {
        let entities = parse_entities(
            r#"{ "classname" "func_door" "model" "*2" }
            { "classname" "func_plat" "model" "*3" "noise" "silent" }
            { "classname" "func_plat" "model" "*4" "noise" "custom/move" }
            { "classname" "func_door" "model" "bad" }"#,
        )
        .unwrap();
        let door = MoverSound::from_entity_with_bounds(0, &entities[0], |model| {
            assert_eq!(model, 2);
            Some((Vec3::new(-2.0, -4.0, -6.0), Vec3::new(4.0, 6.0, 8.0)))
        })
        .unwrap();
        assert_eq!(door.entity, 0);
        assert_eq!(door.model, 2);
        assert_eq!(door.center, Vec3::new(1.0, 1.0, 1.0));
        assert_eq!(door.start.as_deref(), Some(SOUND_DOOR_START));
        assert_eq!(door.stop.as_deref(), Some(SOUND_DOOR_STOP));
        assert!(MoverSound::from_entity_with_bounds(1, &entities[1], |_| None).is_none());
        assert_eq!(
            MoverSound::from_entity_with_bounds(2, &entities[2], |_| None)
                .unwrap()
                .moving
                .as_deref(),
            Some("custom/move")
        );
        assert!(MoverSound::from_entity_with_bounds(3, &entities[3], |_| None).is_none());
    }

    #[test]
    fn mover_sounds_from_specs_initializes_runtime_state() {
        let spec = MoverSound {
            entity: 4,
            model: 1,
            center: Vec3::ZERO,
            start: Some("start".into()),
            stop: Some("stop".into()),
            moving: None,
        };
        let mut sounds = MoverSounds::from_specs(vec![spec.clone()]);
        assert_eq!(sounds.sounds(), &[spec]);
        assert!(sounds.update(&[pose(4, 0.0)], 0.01).is_empty());
        assert!(matches!(
            &sounds.update(&[pose(4, 1.0)], 0.01)[0],
            SoundEvent::Play {
                sound: SoundName::Path(path),
                ..
            } if path == "start"
        ));
    }

    #[test]
    fn parses_looping_ambient_speaker() {
        let set = speakers(
            r#"{ "classname" "worldspawn" }
            { "classname" "target_speaker" "origin" "10 20 30" "noise" "sounds/ambient/fan.ogg"
              "attenuation" "3" "spawnflags" "1" }"#,
        );
        assert_eq!(set.speakers.len(), 1);
        let s = &set.speakers[0];
        assert_eq!(s.entity, 1);
        assert_eq!(s.origin, Vec3::new(10.0, 20.0, 30.0));
        assert_eq!(s.attenuation, 3.0);
        assert!(s.is_looping() && s.looping_on);
        assert_eq!(set.initial_events().len(), 1);
    }

    #[test]
    fn attenuation_defaults_follow_legacy() {
        let set = speakers(
            r#"{ "classname" "target_speaker" "origin" "0 0 0" "noise" "a" }
            { "classname" "target_speaker" "origin" "0 0 0" "noise" "b" "attenuation" "-1" }
            { "classname" "target_speaker" "origin" "0 0 0" "noise" "c" "attenuation" "3" "spawnflags" "4" }"#,
        );
        let att: Vec<f32> = set.speakers.iter().map(|s| s.attenuation).collect();
        assert_eq!(att, [ATTN_NORM, ATTN_NONE, ATTN_NONE]);
    }

    #[test]
    fn missing_noise_or_origin_is_reported_not_silently_dropped() {
        let set = speakers(
            r#"{ "classname" "target_speaker" "origin" "0 0 0" }
            { "classname" "target_speaker" "noise" "x" }"#,
        );
        assert!(set.speakers.is_empty());
        assert_eq!(set.warnings.len(), 2);
    }

    #[test]
    fn looping_speaker_toggles_and_one_shot_plays() {
        let mut set = speakers(
            r#"{ "classname" "target_speaker" "origin" "0 0 0" "noise" "loop" "targetname" "t" "spawnflags" "2" }
            { "classname" "target_speaker" "origin" "1 0 0" "noise" "shot" "targetname" "t" }"#,
        );
        assert!(set.initial_events().is_empty());
        let first = set.trigger("t", Vec3::ZERO);
        assert!(matches!(first[0], SoundEvent::LoopStart { key: 0, .. }));
        assert!(matches!(first[1], SoundEvent::Play { .. }));
        let second = set.trigger("t", Vec3::ZERO);
        assert_eq!(second[0], SoundEvent::LoopStop { key: 0 });
        assert!(set.trigger("other", Vec3::ZERO).is_empty());
    }

    #[test]
    fn activator_flag_plays_locally() {
        let mut set = speakers(
            r#"{ "classname" "target_speaker" "origin" "9 9 9" "noise" "x" "targetname" "t" "spawnflags" "16" }"#,
        );
        let SoundEvent::Play { position, .. } = &set.trigger("t", Vec3::ZERO)[0] else {
            panic!("expected play");
        };
        assert_eq!(*position, SoundPosition::Local);
    }

    #[test]
    fn fall_severity_follows_damage() {
        let sev = |parameter| match sound_for_pmove_event(PredictedEvent {
            event: PmEvent::Fall,
            parameter,
        }) {
            SoundEvent::Play {
                sound: SoundName::Player(PlayerSound::Fall(n)),
                ..
            } => n,
            other => panic!("{other:?}"),
        };
        assert_eq!((sev(0), sev(5), sev(11)), (0, 1, 2));
    }

    #[test]
    fn trigger_events_map_to_sounds() {
        let pad = TriggerEvent::JumpPad {
            entity: 0,
            actor: Some(3),
            origin: Vec3::new(8.0, 9.0, 10.0),
            velocity: qf_math::Vec3::ZERO,
        };
        let pad_sounds = sounds_for_attributed_trigger(&pad);
        assert_eq!(pad_sounds.len(), 1);
        assert!(matches!(
            &pad_sounds[0],
            SoundEvent::Play {
                position: SoundPosition::World { origin, .. },
                ..
            } if *origin == Vec3::new(8.0, 9.0, 10.0)
        ));
        let tele = TriggerEvent::Teleport {
            entity: 0,
            actor: Some(4),
            origin: Vec3::new(11.0, 12.0, 13.0),
            destination: crate::entities::Destination {
                origin: Vec3::new(20.0, 21.0, 22.0),
                angles: qf_math::Vec3::ZERO,
            },
            velocity: qf_math::Vec3::ZERO,
        };
        let sounds = sounds_for_attributed_trigger(&tele);
        assert_eq!(
            sounds[0],
            teleport_sound(Vec3::new(11.0, 12.0, 13.0), false)
        );
        assert_eq!(sounds[1], teleport_sound(Vec3::new(20.0, 21.0, 22.0), true));
        assert_eq!(
            sounds_for_trigger_event(&tele, Vec3::ONE, Vec3::splat(2.0)),
            sounds
        );
        let kill = TriggerEvent::Kill {
            entity: 0,
            victim: None,
        };
        assert!(sounds_for_attributed_trigger(&kill).is_empty());
    }

    #[test]
    fn failed_wall_jump_uses_world_sound() {
        let ev = sound_for_pmove_event(PredictedEvent {
            event: PmEvent::WallJumpFailed,
            parameter: 0,
        });
        assert!(matches!(
            ev,
            SoundEvent::Play { sound: SoundName::Path(p), .. } if p == SOUND_WALLJUMP_FAILED
        ));
    }

    #[test]
    fn weapon_fire_fly_loop_and_explosion_sounds() {
        let mut ws = WeaponSounds::default();
        let rocket = Projectile {
            id: 42,
            owner: 0,
            weapon: WeaponId::RocketLauncher,
            origin: Vec3::new(100.0, 0.0, 0.0),
            velocity: Vec3::new(1150.0, 0.0, 0.0),
            age_ms: 8,
        };
        let ev = ws.update(
            0,
            None,
            false,
            &[WeaponEvent::Fired {
                player: 0,
                weapon: WeaponId::RocketLauncher,
                origin: Vec3::ZERO,
                direction: Vec3::X,
            }],
            std::slice::from_ref(&rocket),
            0.016,
        );
        assert!(ev.iter().any(|e| matches!(
            e,
            SoundEvent::Play {
                sound: SoundName::Path(p),
                position: SoundPosition::Local,
                ..
            } if p == SOUND_ROCKET_FIRE
        )));
        assert!(ev.iter().any(|e| matches!(
            e,
            SoundEvent::LoopStart {
                sound: SoundName::Path(p),
                ..
            } if p == SOUND_ROCKET_FLY
        )));

        // Detonation stops the fly loop and plays the rocket explosion.
        let ev = ws.update(
            0,
            None,
            false,
            &[WeaponEvent::Impact {
                weapon: WeaponId::RocketLauncher,
                origin: Vec3::new(300.0, 0.0, 0.0),
                normal: -Vec3::X,
                victim: None,
            }],
            &[],
            0.016,
        );
        assert!(ev.iter().any(|e| matches!(e, SoundEvent::LoopStop { .. })));
        assert!(ev.iter().any(|e| matches!(
            e,
            SoundEvent::Play { sound: SoundName::Path(p), .. } if p == SOUND_ROCKET_EXPLOSION
        )));
    }

    #[test]
    fn player_impacts_play_impact_and_hit_confirmation_sounds() {
        let mut sounds = WeaponSounds::default();
        let events = sounds.update(
            0,
            None,
            false,
            &[
                WeaponEvent::Impact {
                    weapon: WeaponId::Electrobolt,
                    origin: Vec3::new(300.0, 0.0, 40.0),
                    normal: -Vec3::X,
                    victim: Some(7),
                },
                WeaponEvent::Damage {
                    victim: 7,
                    attacker: 0,
                    weapon: WeaponId::Electrobolt,
                    amount: 35.0,
                },
            ],
            &[],
            0.008,
        );
        assert!(events.iter().any(|event| matches!(
            event,
            SoundEvent::Play { sound: SoundName::Path(path), .. }
                if path == SOUND_ELECTROBOLT_HIT
        )));
        assert!(events.iter().any(|event| matches!(
            event,
            SoundEvent::Play { sound: SoundName::Path(path), .. }
                if SOUND_WEAPON_HIT.iter().any(|candidate| path == candidate)
        )));
    }

    #[test]
    fn lasergun_hum_starts_once_and_plays_stop_when_released() {
        let mut ws = WeaponSounds::default();
        let shot = [WeaponEvent::Fired {
            player: 0,
            weapon: WeaponId::Lasergun,
            origin: Vec3::ZERO,
            direction: Vec3::X,
        }];
        let first = ws.update(0, None, true, &shot, &[], 0.05);
        assert!(first.iter().any(|e| matches!(
            e,
            SoundEvent::Play { sound: SoundName::Path(p), .. } if p == SOUND_LASERGUN_FIRE
        )));
        assert!(first.iter().any(|e| matches!(
            e,
            SoundEvent::LoopStart { sound: SoundName::Path(p), .. } if p == SOUND_LASERGUN_HUM
        )));

        // Subsequent sustained ticks keep the hum alive without re-triggering the start transient.
        let second = ws.update(0, None, true, &shot, &[], 0.05);
        assert!(!second.iter().any(|e| matches!(
            e,
            SoundEvent::Play { sound: SoundName::Path(p), .. } if p == SOUND_LASERGUN_FIRE
        )));

        // Releasing fire stops the hum and plays `laser_strong_stop`.
        let released = ws.update(0, None, false, &[], &[], 0.10);
        assert!(
            released
                .iter()
                .any(|e| matches!(e, SoundEvent::LoopStop { .. }))
        );
        assert!(released.iter().any(|e| matches!(
            e,
            SoundEvent::Play { sound: SoundName::Path(p), .. } if p == SOUND_LASERGUN_STOP
        )));
    }

    #[test]
    fn riotgun_pellets_coalesce_and_grenade_bounces_emit_sound() {
        let mut ws = WeaponSounds::default();
        let impacts: Vec<WeaponEvent> = (0..20)
            .map(|i| WeaponEvent::Impact {
                weapon: WeaponId::Riotgun,
                origin: Vec3::new(200.0, i as f32, 0.0),
                normal: -Vec3::X,
                victim: Some(1),
            })
            .chain((0..20).map(|_| WeaponEvent::Damage {
                victim: 1,
                attacker: 0,
                weapon: WeaponId::Riotgun,
                amount: 5.0,
            }))
            .collect();
        let ev = ws.update(0, None, false, &impacts, &[], 0.016);
        assert_eq!(
            ev.iter()
                .filter(|e| matches!(
                    e,
                    SoundEvent::Play { sound: SoundName::Path(p), .. } if p == SOUND_RIOTGUN_HIT
                ))
                .count(),
            1
        );
        assert_eq!(
            ev.iter()
                .filter(|e| matches!(
                    e,
                    SoundEvent::Play { sound: SoundName::Path(p), .. } if p == SOUND_WEAPON_HIT[3]
                ))
                .count(),
            1
        );

        let mut g = Projectile {
            id: 9,
            owner: 0,
            weapon: WeaponId::GrenadeLauncher,
            origin: Vec3::new(50.0, 0.0, 10.0),
            velocity: Vec3::new(600.0, 0.0, -200.0),
            age_ms: 100,
        };
        assert!(
            ws.update(0, None, false, &[], std::slice::from_ref(&g), 0.016)
                .is_empty()
        );
        // Free-fall only lowers vz: no bounce sound.
        g.velocity.z = -212.8;
        assert!(
            ws.update(0, None, false, &[], std::slice::from_ref(&g), 0.016)
                .is_empty()
        );
        // Floor bounce flips vz upward: plays bounce sound.
        g.velocity.z = 106.4;
        let bounce = ws.update(0, None, false, &[], std::slice::from_ref(&g), 0.016);
        assert_eq!(bounce.len(), 1);
    }

    #[test]
    fn weapon_switch_and_pickup_sounds() {
        use crate::combat::items::item_by_classname;
        let mut ws = WeaponSounds::default();
        let mut inv = Inventory::default();
        inv.give_weapon(WeaponId::Gunblade, 0);
        inv.give_weapon(WeaponId::RocketLauncher, 5);
        // Initial observation of inventory is silent.
        assert!(ws.update(0, Some(&inv), false, &[], &[], 0.016).is_empty());
        inv.request_select(WeaponId::RocketLauncher);
        let switched = ws.update(0, Some(&inv), false, &[], &[], 0.016);
        assert!(switched.iter().any(|e| matches!(
            e,
            SoundEvent::Play { sound: SoundName::Path(p), .. } if p == SOUND_WEAPON_SWITCH
        )));

        let quad = item_by_classname("item_quad").unwrap();
        let picked = sound_for_pickup_event(
            &PickupEvent::PickedUp {
                pickup: 0,
                item: quad,
                player: 0,
            },
            Vec3::ZERO,
            0,
        );
        assert!(matches!(
            picked,
            SoundEvent::Play {
                sound: SoundName::Path(p),
                position: SoundPosition::Local,
                ..
            } if p == SOUND_PICKUP_QUAD
        ));
    }
}
