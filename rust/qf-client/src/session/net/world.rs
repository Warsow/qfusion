//! Materialization and bounded history for authoritative snapshot deltas.

use std::collections::BTreeMap;

use qf_protocol::{EntityVisibilityWire, SnapshotPacket, SpawnCount, sequence_is_newer};

use crate::session::types::AuthoritativeWorldState;

/// Result of applying a snapshot to its named materialized baseline.
#[derive(Clone, Debug)]
#[allow(clippy::large_enum_variant)]
pub enum ApplySnapshot {
    /// A complete state was materialized and retained.
    Applied(AuthoritativeWorldState),
    /// The packet cannot be applied until the server sends a full snapshot.
    NeedFullSnapshot,
    /// The packet is a duplicate or older than the newest applied state.
    Stale,
}

/// Retains at most 257 states so every base in the server's 256-tick window is available.
#[derive(Clone, Debug)]
pub struct WorldHistory {
    spawn_count: SpawnCount,
    states: BTreeMap<u32, AuthoritativeWorldState>,
    newest_tick: Option<u32>,
    needs_full_snapshot: bool,
}

impl WorldHistory {
    /// Creates an empty history for one server spawn generation.
    pub fn new(spawn_count: SpawnCount) -> Self {
        Self {
            spawn_count,
            states: BTreeMap::new(),
            newest_tick: None,
            needs_full_snapshot: false,
        }
    }

    /// Applies a full or delta packet transactionally against its named base tick.
    pub fn apply(&mut self, packet: &SnapshotPacket) -> ApplySnapshot {
        if packet.spawn_count != self.spawn_count {
            self.needs_full_snapshot = true;
            return ApplySnapshot::NeedFullSnapshot;
        }
        if self.newest_tick.is_some_and(|newest| {
            packet.server_tick == newest || !sequence_is_newer(packet.server_tick, newest)
        }) {
            return ApplySnapshot::Stale;
        }

        let base = if let Some(base_tick) = packet.base_tick {
            let Some(base) = self.states.get(&base_tick) else {
                self.needs_full_snapshot = true;
                return ApplySnapshot::NeedFullSnapshot;
            };
            if !sequence_is_newer(packet.server_tick, base_tick) {
                return ApplySnapshot::Stale;
            }
            Some(base)
        } else {
            None
        };

        let mut next = base.cloned().unwrap_or_else(|| AuthoritativeWorldState {
            spawn_count: packet.spawn_count,
            server_tick: packet.server_tick,
            acked_cmd_seq: packet.acked_cmd_seq,
            local_player: packet.local_player.clone(),
            players: BTreeMap::new(),
            movers: BTreeMap::new(),
            projectiles: BTreeMap::new(),
            visibility: BTreeMap::new(),
            dynamic_models: BTreeMap::new(),
            gametype_hud: None,
        });

        let mut visibility = if let Some(base) = base {
            base.visibility.clone()
        } else {
            BTreeMap::new()
        };
        match &packet.entity_visibility {
            EntityVisibilityWire::FullBitset { lump_count, bits } => {
                let expected_len = usize::from(*lump_count).div_ceil(8);
                if base.is_some() || bits.len() != expected_len {
                    self.needs_full_snapshot = true;
                    return ApplySnapshot::NeedFullSnapshot;
                }
                visibility.clear();
                for index in 0..usize::from(*lump_count) {
                    let visible = bits[index / 8] & (1 << (index % 8)) != 0;
                    visibility.insert(index as u16, visible);
                }
            }
            EntityVisibilityWire::Delta(changes) => {
                if base.is_none() {
                    self.needs_full_snapshot = true;
                    return ApplySnapshot::NeedFullSnapshot;
                }
                for &(index, visible) in changes {
                    visibility.insert(index, visible);
                }
            }
        }

        let mut local_player = packet.local_player.clone();
        if matches!(
            local_player.inventory,
            qf_protocol::InventoryWire::Unchanged
        ) {
            let Some(base) = base else {
                self.needs_full_snapshot = true;
                return ApplySnapshot::NeedFullSnapshot;
            };
            local_player.inventory = base.local_player.inventory.clone();
        }

        for removed in &packet.roster_removed {
            next.players.remove(&removed.as_u8());
        }
        for incoming in &packet.roster_upserts {
            let previous = base.and_then(|state| state.players.get(&incoming.slot.as_u8()));
            let mut player = incoming.clone();
            if player.name.is_none() {
                let Some(name) = previous.and_then(|player| player.name.clone()) else {
                    self.needs_full_snapshot = true;
                    return ApplySnapshot::NeedFullSnapshot;
                };
                player.name = Some(name);
            }
            if let Some(pose) = &mut player.pose
                && matches!(pose.inventory, qf_protocol::InventoryWire::Unchanged)
            {
                let Some(inventory) = previous
                    .and_then(|player| player.pose.as_ref())
                    .map(|pose| pose.inventory.clone())
                else {
                    self.needs_full_snapshot = true;
                    return ApplySnapshot::NeedFullSnapshot;
                };
                pose.inventory = inventory;
            }
            next.players.insert(player.slot.as_u8(), player);
        }

        for id in &packet.movers_removed {
            next.movers
                .remove(&usize::try_from(*id).unwrap_or(usize::MAX));
        }
        for mover in &packet.movers {
            next.movers.insert(mover.entity, *mover);
        }
        for id in &packet.projectiles_removed {
            next.projectiles.remove(id);
        }
        for projectile in &packet.projectiles_upserted {
            next.projectiles.insert(projectile.id, projectile.clone());
        }
        for id in &packet.dynamic_models_removed {
            next.dynamic_models.remove(id);
        }
        for model in &packet.dynamic_models_upserted {
            next.dynamic_models.insert(model.id, model.clone());
        }
        next.visibility = visibility;
        if packet.gametype_hud.is_some() || packet.base_tick.is_none() {
            next.gametype_hud = packet.gametype_hud.clone();
        }
        next.spawn_count = packet.spawn_count;
        next.server_tick = packet.server_tick;
        next.acked_cmd_seq = packet.acked_cmd_seq;
        next.local_player = local_player;

        self.states.insert(packet.server_tick, next.clone());
        self.newest_tick = Some(packet.server_tick);
        self.needs_full_snapshot = false;
        self.prune_old_states();
        ApplySnapshot::Applied(next)
    }
    /// Drops retained materialized states and requests a fresh full baseline on next use.
    pub fn clear(&mut self) {
        self.states.clear();
        self.newest_tick = None;
        self.needs_full_snapshot = false;
    }

    fn prune_old_states(&mut self) {
        let Some(newest) = self.newest_tick else {
            return;
        };
        self.states.retain(|tick, _| {
            let age = newest.wrapping_sub(*tick);
            age <= 256 || !sequence_is_newer(newest, *tick)
        });
        while self.states.len() > 257 {
            let oldest = self
                .states
                .keys()
                .copied()
                .find(|tick| *tick != newest && sequence_is_newer(newest, *tick));
            if let Some(oldest) = oldest {
                self.states.remove(&oldest);
            } else {
                break;
            }
        }
    }
}
#[cfg(test)]
mod tests {
    use super::*;
    use qf_math::Vec3;
    use qf_protocol::{LocalPlayerSnap, PlayerRosterPose, SlotId};
    use qf_sim::combat::Team;
    use qf_sim::movement::pmove::PmoveState;
    use std::num::NonZeroU32;

    fn spawn() -> SpawnCount {
        SpawnCount(NonZeroU32::new(1).unwrap())
    }

    fn player(health: i16) -> LocalPlayerSnap {
        LocalPlayerSnap {
            pmove: PmoveState::new(Vec3::ZERO),
            noclip: false,
            alive: true,
            team: Team::Alpha,
            health,
            armor: 25,
            can_shoot: true,
            movement_locked: false,
            is_ready: false,
            can_ready: true,
            teleport_seq: 0,
            inventory: qf_protocol::InventoryWire::Present(qf_sim::combat::Inventory::default()),
        }
    }

    fn packet(
        tick: u32,
        base_tick: Option<u32>,
        health: i16,
        visibility: EntityVisibilityWire,
    ) -> SnapshotPacket {
        SnapshotPacket {
            spawn_count: spawn(),
            server_tick: tick,
            base_tick,
            acked_cmd_seq: tick,
            local_player: player(health),
            roster_upserts: Vec::new(),
            roster_removed: Vec::<SlotId>::new(),
            movers: Vec::new(),
            movers_removed: Vec::new(),
            projectiles_upserted: Vec::new(),
            projectiles_removed: Vec::new(),
            entity_visibility: visibility,
            dynamic_models_upserted: Vec::new(),
            dynamic_models_removed: Vec::new(),
            gametype_hud: None,
        }
    }

    #[test]
    fn full_visibility_and_named_baselines_are_materialized_transactionally() {
        let mut history = WorldHistory::new(spawn());
        let full = packet(
            10,
            None,
            100,
            EntityVisibilityWire::FullBitset {
                lump_count: 2,
                bits: vec![0b10],
            },
        );
        let world = match history.apply(&full) {
            ApplySnapshot::Applied(world) => world,
            result => panic!("unexpected: {result:?}"),
        };
        assert_eq!(world.visibility.get(&0), Some(&false));
        assert_eq!(world.visibility.get(&1), Some(&true));

        let newer = packet(
            11,
            Some(10),
            90,
            EntityVisibilityWire::Delta(vec![(1, false)]),
        );
        let world = match history.apply(&newer) {
            ApplySnapshot::Applied(world) => world,
            result => panic!("unexpected: {result:?}"),
        };
        assert_eq!(world.visibility.get(&1), Some(&false));

        let against_old_base = packet(
            12,
            Some(10),
            80,
            EntityVisibilityWire::Delta(vec![(0, true)]),
        );
        let world = match history.apply(&against_old_base) {
            ApplySnapshot::Applied(world) => world,
            result => panic!("unexpected: {result:?}"),
        };
        assert_eq!(world.local_player.health, 80);
        assert_eq!(world.visibility.get(&0), Some(&true));
        assert_eq!(world.visibility.get(&1), Some(&true));
        assert!(matches!(history.apply(&newer), ApplySnapshot::Stale));
    }

    #[test]
    fn missing_baseline_does_not_mutate_history_and_a_full_snapshot_recovers() {
        let mut history = WorldHistory::new(spawn());
        assert!(matches!(
            history.apply(&packet(
                1,
                None,
                100,
                EntityVisibilityWire::FullBitset {
                    lump_count: 0,
                    bits: vec![]
                }
            )),
            ApplySnapshot::Applied(_)
        ));
        assert!(matches!(
            history.apply(&packet(3, Some(2), 80, EntityVisibilityWire::Delta(vec![]))),
            ApplySnapshot::NeedFullSnapshot
        ));
        let followup = packet(2, Some(1), 90, EntityVisibilityWire::Delta(vec![]));
        assert!(matches!(
            history.apply(&followup),
            ApplySnapshot::Applied(_)
        ));
        assert!(
            matches!(history.apply(&packet(4, None, 70, EntityVisibilityWire::FullBitset { lump_count: 1, bits: vec![0] })), ApplySnapshot::Applied(world) if world.visibility.get(&0) == Some(&false))
        );
    }

    #[test]
    fn history_retains_inclusive_256_tick_window_and_wraps_serials() {
        let mut history = WorldHistory::new(spawn());
        assert!(matches!(
            history.apply(&packet(
                u32::MAX - 1,
                None,
                1,
                EntityVisibilityWire::FullBitset {
                    lump_count: 0,
                    bits: vec![]
                }
            )),
            ApplySnapshot::Applied(_)
        ));
        assert!(matches!(
            history.apply(&packet(
                0,
                Some(u32::MAX - 1),
                2,
                EntityVisibilityWire::Delta(vec![])
            )),
            ApplySnapshot::Applied(_)
        ));
        assert!(matches!(
            history.apply(&packet(1, Some(0), 3, EntityVisibilityWire::Delta(vec![]))),
            ApplySnapshot::Applied(_)
        ));
        assert!(matches!(
            history.apply(&packet(
                u32::MAX,
                Some(0),
                4,
                EntityVisibilityWire::Delta(vec![])
            )),
            ApplySnapshot::Stale
        ));

        let mut bounded = WorldHistory::new(spawn());
        assert!(matches!(
            bounded.apply(&packet(
                0,
                None,
                1,
                EntityVisibilityWire::FullBitset {
                    lump_count: 0,
                    bits: vec![]
                }
            )),
            ApplySnapshot::Applied(_)
        ));
        for tick in 1..=300 {
            assert!(matches!(
                bounded.apply(&packet(
                    tick,
                    Some(tick - 1),
                    tick as i16,
                    EntityVisibilityWire::Delta(vec![])
                )),
                ApplySnapshot::Applied(_)
            ));
        }
        assert!(matches!(
            bounded.apply(&packet(
                301,
                Some(43),
                1,
                EntityVisibilityWire::Delta(vec![])
            )),
            ApplySnapshot::NeedFullSnapshot
        ));
        assert!(matches!(
            bounded.apply(&packet(
                301,
                Some(44),
                1,
                EntityVisibilityWire::Delta(vec![])
            )),
            ApplySnapshot::Applied(_)
        ));
    }

    #[test]
    fn delta_inherits_only_from_the_exact_named_roster_baseline() {
        let mut history = WorldHistory::new(spawn());
        let mut full = packet(
            10,
            None,
            100,
            EntityVisibilityWire::FullBitset {
                lump_count: 0,
                bits: Vec::new(),
            },
        );
        full.roster_upserts.push(qf_protocol::PlayerRosterEntry {
            slot: SlotId::new(1).unwrap(),
            name: Some("p".into()),
            is_bot: false,
            team: Team::Alpha,
            alive: true,
            ready: false,
            is_carrier: false,
            teleport_seq: 0,
            pose: Some(PlayerRosterPose {
                origin: Vec3::ZERO,
                velocity: Vec3::ZERO,
                yaw: 0.0,
                pitch: 0.0,
                firing_laser: false,
                health: 100,
                armor: 0,
                inventory: qf_protocol::InventoryWire::Present(
                    qf_sim::combat::Inventory::default(),
                ),
            }),
        });
        assert!(matches!(history.apply(&full), ApplySnapshot::Applied(_)));

        let mut delta = packet(11, Some(10), 90, EntityVisibilityWire::Delta(Vec::new()));
        delta.local_player.inventory = qf_protocol::InventoryWire::Unchanged;
        delta.roster_upserts.push(qf_protocol::PlayerRosterEntry {
            slot: SlotId::new(1).unwrap(),
            name: None,
            is_bot: false,
            team: Team::Alpha,
            alive: true,
            ready: false,
            is_carrier: false,
            teleport_seq: 0,
            pose: Some(PlayerRosterPose {
                origin: Vec3::new(1.0, 0.0, 0.0),
                velocity: Vec3::ZERO,
                yaw: 0.0,
                pitch: 0.0,
                firing_laser: false,
                health: 90,
                armor: 0,
                inventory: qf_protocol::InventoryWire::Unchanged,
            }),
        });
        let world = match history.apply(&delta) {
            ApplySnapshot::Applied(world) => world,
            result => panic!("unexpected: {result:?}"),
        };
        let player = world.players.get(&1).unwrap();
        assert_eq!(player.name.as_deref(), Some("p"));
        assert!(matches!(
            player.pose.as_ref().unwrap().inventory,
            qf_protocol::InventoryWire::Present(_)
        ));
        assert!(matches!(
            world.local_player.inventory,
            qf_protocol::InventoryWire::Present(_)
        ));
    }
    #[test]
    fn tombstones_and_visibility_removal_clear_materialized_entities() {
        let mut history = WorldHistory::new(spawn());
        let mut full = packet(
            10,
            None,
            100,
            EntityVisibilityWire::FullBitset {
                lump_count: 1,
                bits: vec![1],
            },
        );
        full.roster_upserts.push(qf_protocol::PlayerRosterEntry {
            slot: SlotId::new(1).unwrap(),
            name: Some("p".into()),
            is_bot: false,
            team: Team::Alpha,
            alive: true,
            ready: false,
            is_carrier: false,
            teleport_seq: 0,
            pose: Some(PlayerRosterPose {
                origin: Vec3::ZERO,
                velocity: Vec3::ZERO,
                yaw: 0.0,
                pitch: 0.0,
                firing_laser: false,
                health: 100,
                armor: 0,
                inventory: qf_protocol::InventoryWire::Absent,
            }),
        });
        full.movers.push(qf_sim::entities::MoverPose {
            entity: 0,
            model: 1,
            origin: Vec3::ZERO,
            angles: Vec3::ZERO,
        });
        full.projectiles_upserted.push(qf_sim::combat::Projectile {
            id: 8,
            owner: 0,
            weapon: qf_sim::combat::WeaponId::RocketLauncher,
            origin: Vec3::ZERO,
            velocity: Vec3::ZERO,
            age_ms: 0,
        });
        full.dynamic_models_upserted
            .push(qf_protocol::DynamicModelSnap {
                id: 9,
                origin: Vec3::ZERO,
                yaw_degrees: 0.0,
                model_path: "models/test.md3".into(),
                skin: None,
            });
        assert!(matches!(history.apply(&full), ApplySnapshot::Applied(_)));

        let mut delta = packet(
            11,
            Some(10),
            90,
            EntityVisibilityWire::Delta(vec![(0, false)]),
        );
        delta.roster_removed.push(SlotId::new(1).unwrap());
        delta.movers_removed.push(0);
        delta.projectiles_removed.push(8);
        delta.dynamic_models_removed.push(9);
        let world = match history.apply(&delta) {
            ApplySnapshot::Applied(world) => world,
            result => panic!("unexpected: {result:?}"),
        };
        assert!(world.players.is_empty());
        assert!(world.movers.is_empty());
        assert!(world.projectiles.is_empty());
        assert!(world.dynamic_models.is_empty());
        assert_eq!(world.visibility.get(&0), Some(&false));
    }
}
