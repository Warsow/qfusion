//! Deterministic interpolation of fully materialized authoritative snapshots.

use std::cmp::Ordering;
use std::collections::BTreeMap;
use std::time::Duration;

use qf_protocol::{MonoTime, PlayerRosterEntry};
use qf_sim::combat::Projectile;
use qf_sim::entities::MoverPose;

use super::types::AuthoritativeWorldState;

const HISTORY_LIMIT: usize = 8;
const FIXED_TICK_DURATION: Duration = Duration::from_millis(8);

/// A presentation snapshot sampled from the retained authoritative state history.
#[derive(Clone, Debug)]
pub struct InterpolatedWorld {
    /// Visible player roster entries in stable slot order.
    pub players: Vec<PlayerRosterEntry>,
    /// Interpolated visible mover poses.
    pub movers: Vec<MoverPose>,
    /// Interpolated or bounded-extrapolated in-flight projectiles.
    pub projectiles: Vec<Projectile>,
}

#[derive(Clone, Debug)]
struct HistoryEntry {
    arrival: MonoTime,
    world: AuthoritativeWorldState,
}

/// Retains recent authoritative snapshots and produces deterministic remote presentation poses.
#[derive(Clone, Debug)]
pub struct SnapshotInterpolator {
    snapshot_hz: u16,
    history: Vec<HistoryEntry>,
}

impl SnapshotInterpolator {
    /// Creates an interpolator for snapshots arriving at the negotiated snapshot rate.
    pub fn new(snapshot_hz: u16) -> Self {
        Self {
            snapshot_hz: snapshot_hz.max(1),
            history: Vec::new(),
        }
    }

    /// Adds one fully applied authoritative state at deterministic caller time.
    pub fn push(&mut self, now: MonoTime, world: &AuthoritativeWorldState) {
        if let Some(newest) = self.history.last() {
            if world.server_tick == newest.world.server_tick {
                return;
            }
            if !qf_protocol::sequence_is_newer(world.server_tick, newest.world.server_tick) {
                return;
            }
        }

        for entry in &mut self.history {
            for (&slot, player) in &mut entry.world.players {
                if world
                    .players
                    .get(&slot)
                    .is_none_or(|current| current.pose.is_none())
                {
                    player.pose = None;
                }
            }
            entry.world.movers.retain(|&entity, _| {
                let lump = u16::try_from(entity).unwrap_or(u16::MAX);
                world.movers.contains_key(&entity) && world.visibility.get(&lump) != Some(&false)
            });
        }

        self.history.push(HistoryEntry {
            arrival: now,
            world: world.clone(),
        });
        self.history
            .sort_by(|a, b| compare_ticks(a.world.server_tick, b.world.server_tick));
        if self.history.len() > HISTORY_LIMIT {
            self.history.drain(..self.history.len() - HISTORY_LIMIT);
        }
    }

    /// Samples a presentation state at deterministic caller time.
    pub fn sample(&self, now: MonoTime) -> Option<InterpolatedWorld> {
        if self.history.is_empty() {
            return None;
        }

        let render_time = MonoTime(now.0.saturating_sub(self.interpolation_delay()));
        let anchor = self.history.first()?;
        let newest = self.history.last()?;

        let mut sampled = if self.history.len() == 1 {
            if render_time.0 < anchor.arrival.0 {
                return None;
            }
            let elapsed = render_time.0.saturating_sub(anchor.arrival.0);
            sample_at_or_after(&anchor.world, elapsed, self.snapshot_interval())
        } else {
            let oldest_virtual = tick_time(anchor, anchor);
            let newest_virtual = tick_time(anchor, newest);

            if render_time.0 < oldest_virtual.0 {
                return None;
            }
            if render_time.0 >= newest_virtual.0 {
                let elapsed = render_time.0.saturating_sub(newest_virtual.0);
                sample_at_or_after(&newest.world, elapsed, self.snapshot_interval())
            } else {
                let mut sample = None;
                for pair in self.history.windows(2) {
                    let older = &pair[0];
                    let newer = &pair[1];
                    let older_virtual = tick_time(anchor, older);
                    let newer_virtual = tick_time(anchor, newer);
                    if render_time.0 >= older_virtual.0 && render_time.0 < newer_virtual.0 {
                        let t = fraction(render_time.0, older_virtual.0, newer_virtual.0);
                        sample = Some(interpolate_world(&older.world, &newer.world, t));
                        break;
                    }
                }
                sample?
            }
        };

        self.filter_to_latest_authority(&mut sampled, anchor, newest, render_time);
        Some(sampled)
    }

    /// Drops all retained snapshots.
    pub fn clear(&mut self) {
        self.history.clear();
    }

    fn snapshot_interval(&self) -> Duration {
        Duration::from_millis((1000_u64 / u64::from(self.snapshot_hz)).max(1))
    }

    fn interpolation_delay(&self) -> Duration {
        let nominal = self.snapshot_interval();
        let nominal_millis = nominal.as_millis().max(1);
        if self.history.len() >= 2 {
            let mut max_deviation = 0_u128;
            for pair in self.history.windows(2) {
                let actual = pair[1].arrival.0.saturating_sub(pair[0].arrival.0);
                max_deviation = max_deviation.max(actual.as_millis().abs_diff(nominal_millis));
            }
            if max_deviation * 10 <= nominal_millis {
                return Duration::from_millis(16);
            }
        }
        let half_millis = (nominal.as_millis() / 2).clamp(16, 24);
        Duration::from_millis(half_millis as u64)
    }

    fn filter_to_latest_authority(
        &self,
        sampled: &mut InterpolatedWorld,
        anchor: &HistoryEntry,
        newest: &HistoryEntry,
        render_time: MonoTime,
    ) {
        let mut player_segment_starts = BTreeMap::new();
        for (&slot, player) in &newest.world.players {
            if player.pose.is_none() {
                continue;
            }

            let mut segment_start = tick_time(anchor, newest);
            for entry in self.history.iter().rev() {
                if entry
                    .world
                    .players
                    .get(&slot)
                    .is_some_and(|player| player.pose.is_some())
                {
                    segment_start = tick_time(anchor, entry);
                } else {
                    break;
                }
            }
            player_segment_starts.insert(slot, segment_start);
        }

        sampled.players.retain(|player| {
            player_segment_starts
                .get(&player.slot.as_u8())
                .is_some_and(|segment_start| render_time.0 >= segment_start.0)
        });
        sampled.movers.retain(|mover| {
            let lump = u16::try_from(mover.entity).unwrap_or(u16::MAX);
            newest.world.movers.contains_key(&mover.entity)
                && newest.world.visibility.get(&lump) != Some(&false)
        });
    }
}

fn compare_ticks(a: u32, b: u32) -> Ordering {
    if a == b {
        Ordering::Equal
    } else if qf_protocol::sequence_is_newer(a, b) {
        Ordering::Greater
    } else {
        Ordering::Less
    }
}

fn tick_time(anchor_entry: &HistoryEntry, entry: &HistoryEntry) -> MonoTime {
    let forward = entry
        .world
        .server_tick
        .wrapping_sub(anchor_entry.world.server_tick);
    let delta_ticks = if forward < 0x8000_0000 {
        i128::from(forward)
    } else {
        i128::from(forward) - 0x1_0000_0000_i128
    };
    if delta_ticks >= 0 {
        let duration = FIXED_TICK_DURATION
            .checked_mul(delta_ticks as u32)
            .unwrap_or(Duration::MAX);
        MonoTime(anchor_entry.arrival.0.saturating_add(duration))
    } else {
        let duration = FIXED_TICK_DURATION
            .checked_mul(delta_ticks.unsigned_abs() as u32)
            .unwrap_or(Duration::MAX);
        MonoTime(anchor_entry.arrival.0.saturating_sub(duration))
    }
}

fn fraction(now: Duration, start: Duration, end: Duration) -> f32 {
    let span = end.as_nanos().saturating_sub(start.as_nanos());
    if span == 0 {
        return 0.0;
    }
    let elapsed = now.as_nanos().saturating_sub(start.as_nanos());
    (elapsed as f64 / span as f64).clamp(0.0, 1.0) as f32
}

fn lerp_vec3(a: qf_math::Vec3, b: qf_math::Vec3, t: f32) -> qf_math::Vec3 {
    a + (b - a) * t
}

fn shortest_arc(from: f32, to: f32) -> f32 {
    let mut delta = (to - from + 180.0) % 360.0;
    if delta < 0.0 {
        delta += 360.0;
    }
    delta - 180.0
}

fn interpolate_angle_component(from: f32, to: f32, t: f32) -> f32 {
    from + shortest_arc(from, to) * t
}

fn interpolate_world(
    older: &AuthoritativeWorldState,
    newer: &AuthoritativeWorldState,
    t: f32,
) -> InterpolatedWorld {
    let mut players = Vec::new();

    for (&slot, new_player) in &newer.players {
        match older.players.get(&slot) {
            None => {
                players.push(new_player.clone());
            }
            Some(old_player) => {
                if old_player.teleport_seq != new_player.teleport_seq {
                    players.push(new_player.clone());
                    continue;
                }
                if t >= 1.0 {
                    players.push(new_player.clone());
                    continue;
                }
                let mut player = new_player.clone();
                let (Some(old_pose), Some(new_pose)) = (&old_player.pose, &new_player.pose) else {
                    players.push(player);
                    continue;
                };
                if let Some(pose) = &mut player.pose {
                    pose.origin = lerp_vec3(old_pose.origin, new_pose.origin, t);
                    pose.velocity = lerp_vec3(old_pose.velocity, new_pose.velocity, t);
                    pose.pitch = old_pose.pitch + (new_pose.pitch - old_pose.pitch) * t;
                    pose.yaw = interpolate_angle_component(old_pose.yaw, new_pose.yaw, t);
                }
                players.push(player);
            }
        }
    }
    players.sort_by_key(|player| player.slot.as_u8());

    let mut movers = Vec::new();
    for (&entity, newer_mover) in &newer.movers {
        let new_visible = newer
            .visibility
            .get(&(entity as u16))
            .copied()
            .unwrap_or(true);
        match older.movers.get(&entity) {
            None => {
                if new_visible {
                    movers.push(*newer_mover);
                }
            }
            Some(old_mover) => {
                let old_visible = older
                    .visibility
                    .get(&(entity as u16))
                    .copied()
                    .unwrap_or(true);
                if !old_visible || !new_visible {
                    if old_visible != new_visible && new_visible {
                        movers.push(*newer_mover);
                    }
                    continue;
                }
                let mut mover = *newer_mover;
                if t >= 1.0 {
                    movers.push(*newer_mover);
                    continue;
                }
                mover.origin = lerp_vec3(old_mover.origin, newer_mover.origin, t);
                mover.angles = qf_math::Vec3::new(
                    interpolate_angle_component(old_mover.angles.x, newer_mover.angles.x, t),
                    interpolate_angle_component(old_mover.angles.y, newer_mover.angles.y, t),
                    interpolate_angle_component(old_mover.angles.z, newer_mover.angles.z, t),
                );
                movers.push(mover);
            }
        }
    }
    movers.sort_by_key(|mover| mover.entity);

    let mut projectiles = Vec::new();
    for (&id, newer_projectile) in &newer.projectiles {
        match older.projectiles.get(&id) {
            None => {
                projectiles.push(newer_projectile.clone());
            }
            Some(old_projectile) => {
                if t >= 1.0 {
                    projectiles.push(newer_projectile.clone());
                } else {
                    let mut projectile = newer_projectile.clone();
                    projectile.origin =
                        lerp_vec3(old_projectile.origin, newer_projectile.origin, t);
                    projectile.velocity =
                        lerp_vec3(old_projectile.velocity, newer_projectile.velocity, t);
                    projectile.age_ms = lerp_u32(old_projectile.age_ms, newer_projectile.age_ms, t);
                    projectiles.push(projectile);
                }
            }
        }
    }
    projectiles.sort_by_key(|projectile| projectile.id);

    InterpolatedWorld {
        players,
        movers,
        projectiles,
    }
}

fn lerp_u32(a: u32, b: u32, t: f32) -> u32 {
    (f64::from(a) + (f64::from(b) - f64::from(a)) * f64::from(t)).round() as u32
}

fn sample_at_or_after(
    world: &AuthoritativeWorldState,
    elapsed: Duration,
    interval: Duration,
) -> InterpolatedWorld {
    let extrapolation = elapsed.min(interval);
    let seconds = extrapolation.as_secs_f32();

    let mut players = world
        .players
        .values()
        .cloned()
        .collect::<Vec<PlayerRosterEntry>>();
    players.sort_by_key(|player| player.slot.as_u8());

    let mut movers = Vec::new();
    for (&entity, mover) in &world.movers {
        let visible = world
            .visibility
            .get(&u16::try_from(entity).unwrap_or(u16::MAX))
            .copied()
            .unwrap_or(true);
        if visible {
            movers.push(*mover);
        }
    }
    movers.sort_by_key(|mover| mover.entity);

    let mut projectiles = Vec::new();
    for projectile in world.projectiles.values() {
        let mut sampled = projectile.clone();
        if sampled.velocity.length_squared() > 0.0 {
            sampled.origin += sampled.velocity * seconds;
        }
        sampled.age_ms = sampled
            .age_ms
            .saturating_add(extrapolation.as_millis().min(u32::MAX as u128) as u32);
        projectiles.push(sampled);
    }
    projectiles.sort_by_key(|projectile| projectile.id);

    InterpolatedWorld {
        players,
        movers,
        projectiles,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use qf_protocol::{LocalPlayerSnap, PlayerRosterPose, SlotId, SpawnCount};
    use qf_sim::combat::{Inventory, Team, WeaponId};
    use qf_sim::movement::pmove::PmoveState;
    use std::collections::BTreeMap;
    use std::num::NonZeroU32;

    fn spawn_count() -> SpawnCount {
        SpawnCount(NonZeroU32::new(1).unwrap())
    }

    fn local_player() -> LocalPlayerSnap {
        LocalPlayerSnap {
            pmove: PmoveState::new(qf_math::Vec3::ZERO),
            noclip: false,
            alive: true,
            team: Team::Alpha,
            health: 100,
            armor: 50,
            can_shoot: true,
            movement_locked: false,
            is_ready: true,
            can_ready: true,
            teleport_seq: 0,
            inventory: qf_protocol::InventoryWire::Present(Inventory::default()),
        }
    }

    fn world(tick: u32) -> AuthoritativeWorldState {
        AuthoritativeWorldState {
            spawn_count: spawn_count(),
            server_tick: tick,
            acked_cmd_seq: 0,
            local_player: local_player(),
            players: BTreeMap::new(),
            movers: BTreeMap::new(),
            projectiles: BTreeMap::new(),
            visibility: BTreeMap::new(),
            dynamic_models: BTreeMap::new(),
            gametype_hud: None,
        }
    }

    fn player(slot: u8, origin: qf_math::Vec3, yaw: f32, teleport_seq: u8) -> PlayerRosterEntry {
        PlayerRosterEntry {
            slot: SlotId::new(slot).unwrap(),
            name: Some(format!("p{slot}")),
            is_bot: false,
            team: Team::Alpha,
            alive: true,
            ready: true,
            is_carrier: false,
            teleport_seq,
            pose: Some(PlayerRosterPose {
                origin,
                velocity: qf_math::Vec3::ZERO,
                yaw,
                pitch: 0.0,
                firing_laser: false,
                health: 100,
                armor: 50,
                inventory: qf_protocol::InventoryWire::Present(Inventory::default()),
            }),
        }
    }
    fn projectile(id: u32, origin: qf_math::Vec3, velocity: qf_math::Vec3) -> Projectile {
        Projectile {
            id,
            owner: 0,
            weapon: WeaponId::Machinegun,
            origin,
            velocity,
            age_ms: 0,
        }
    }

    fn mt(ms: u64) -> MonoTime {
        MonoTime(Duration::from_millis(ms))
    }

    #[test]
    fn no_history_and_before_history_return_none() {
        let interpolator = SnapshotInterpolator::new(20);
        assert!(interpolator.sample(mt(100)).is_none());

        let mut interpolator = SnapshotInterpolator::new(20);
        interpolator.push(mt(100), &world(100));
        assert!(interpolator.sample(mt(50)).is_none());
    }

    #[test]
    fn yaw_wrap_uses_shortest_arc() {
        let mut interpolator = SnapshotInterpolator::new(20);
        let mut a = world(100);
        a.players
            .insert(1, player(1, qf_math::Vec3::ZERO, -179.0, 0));
        let mut b = world(106);
        b.players
            .insert(1, player(1, qf_math::Vec3::ZERO, 179.0, 0));
        interpolator.push(mt(100), &a);
        interpolator.push(mt(150), &b);

        let sampled = interpolator.sample(mt(200)).unwrap();
        let yaw = sampled.players[0].pose.as_ref().unwrap().yaw;
        assert!((yaw - 179.0).abs() < 1.0);
    }

    #[test]
    fn teleport_sequence_change_cuts_pose() {
        let mut interpolator = SnapshotInterpolator::new(20);
        let mut a = world(100);
        a.players.insert(1, player(1, qf_math::Vec3::ZERO, 0.0, 4));
        let mut b = world(106);
        b.players
            .insert(1, player(1, qf_math::Vec3::new(500.0, 0.0, 0.0), 90.0, 5));
        interpolator.push(mt(100), &a);
        interpolator.push(mt(150), &b);

        let sampled = interpolator.sample(mt(200)).unwrap();
        assert_eq!(
            sampled.players[0].pose.as_ref().unwrap().origin,
            qf_math::Vec3::new(500.0, 0.0, 0.0)
        );
        assert_eq!(sampled.players[0].pose.as_ref().unwrap().yaw, 90.0);
    }

    #[test]
    fn appearing_disappearing_players_are_discrete() {
        let mut interpolator = SnapshotInterpolator::new(20);
        let mut a = world(100);
        a.players.insert(1, player(1, qf_math::Vec3::ZERO, 0.0, 0));
        let b = world(106);
        interpolator.push(mt(100), &a);
        interpolator.push(mt(150), &b);
        let sampled = interpolator.sample(mt(200)).unwrap();
        assert!(sampled.players.is_empty());

        let mut c = world(112);
        c.players
            .insert(2, player(2, qf_math::Vec3::new(20.0, 0.0, 0.0), 0.0, 0));
        interpolator.push(mt(200), &c);
        let sampled = interpolator.sample(mt(200)).unwrap();
        assert!(sampled.players.iter().any(|entry| entry.slot.as_u8() == 2));
    }

    #[test]
    fn latest_pose_redaction_filters_bursty_historical_samples() {
        let mut interpolator = SnapshotInterpolator::new(20);
        let mut a = world(100);
        a.players.insert(1, player(1, qf_math::Vec3::ZERO, 0.0, 0));
        let mut b = world(106);
        b.players
            .insert(1, player(1, qf_math::Vec3::new(100.0, 0.0, 0.0), 0.0, 0));
        let mut c = world(112);
        let mut redacted = player(1, qf_math::Vec3::new(200.0, 0.0, 0.0), 0.0, 0);
        redacted.pose = None;
        c.players.insert(1, redacted);

        for snapshot in [&a, &b, &c] {
            interpolator.push(mt(100), snapshot);
        }

        assert!(interpolator.sample(mt(160)).unwrap().players.is_empty());
    }

    #[test]
    fn reentry_after_redaction_does_not_interpolate_pre_redaction_pose() {
        let mut interpolator = SnapshotInterpolator::new(20);
        let mut a = world(100);
        a.players.insert(1, player(1, qf_math::Vec3::ZERO, 0.0, 0));
        let mut b = world(106);
        b.players
            .insert(1, player(1, qf_math::Vec3::new(100.0, 0.0, 0.0), 0.0, 0));
        let mut c = world(112);
        let mut redacted = player(1, qf_math::Vec3::new(200.0, 0.0, 0.0), 0.0, 0);
        redacted.pose = None;
        c.players.insert(1, redacted);
        let mut d = world(118);
        d.players
            .insert(1, player(1, qf_math::Vec3::new(500.0, 0.0, 0.0), 90.0, 0));

        for snapshot in [&a, &b, &c, &d] {
            interpolator.push(mt(100), snapshot);
        }

        assert!(interpolator.sample(mt(160)).unwrap().players.is_empty());
        let after_reentry = interpolator.sample(mt(280)).unwrap();
        assert_eq!(after_reentry.players.len(), 1);
        assert_eq!(
            after_reentry.players[0].pose.as_ref().unwrap().origin,
            qf_math::Vec3::new(500.0, 0.0, 0.0)
        );
    }

    #[test]
    fn mover_tombstone_filters_bursty_historical_samples() {
        let mut interpolator = SnapshotInterpolator::new(20);
        let mut a = world(100);
        a.movers.insert(
            3,
            MoverPose {
                entity: 3,
                model: 1,
                origin: qf_math::Vec3::ZERO,
                angles: qf_math::Vec3::ZERO,
            },
        );
        let mut b = world(106);
        b.movers.insert(
            3,
            MoverPose {
                entity: 3,
                model: 1,
                origin: qf_math::Vec3::new(100.0, 0.0, 0.0),
                angles: qf_math::Vec3::ZERO,
            },
        );
        let c = world(112);

        for snapshot in [&a, &b, &c] {
            interpolator.push(mt(100), snapshot);
        }

        assert!(interpolator.sample(mt(160)).unwrap().movers.is_empty());
    }

    #[test]
    fn mover_removal_purges_older_snapshots_in_four_snapshot_burst() {
        let mut interpolator = SnapshotInterpolator::new(20);
        let mut a = world(100);
        a.movers.insert(
            3,
            MoverPose {
                entity: 3,
                model: 1,
                origin: qf_math::Vec3::ZERO,
                angles: qf_math::Vec3::ZERO,
            },
        );
        let mut b = world(106);
        b.movers.insert(
            3,
            MoverPose {
                entity: 3,
                model: 1,
                origin: qf_math::Vec3::new(100.0, 0.0, 0.0),
                angles: qf_math::Vec3::ZERO,
            },
        );
        let c = world(112);
        let mut d = world(118);
        d.movers.insert(
            3,
            MoverPose {
                entity: 3,
                model: 1,
                origin: qf_math::Vec3::new(500.0, 0.0, 0.0),
                angles: qf_math::Vec3::ZERO,
            },
        );

        for snapshot in [&a, &b, &c, &d] {
            interpolator.push(mt(100), snapshot);
        }

        assert_eq!(interpolator.history.len(), 4);
        assert!(
            interpolator.history[..3]
                .iter()
                .all(|entry| !entry.world.movers.contains_key(&3))
        );
        assert!(interpolator.sample(mt(160)).unwrap().movers.is_empty());
        let after_reentry = interpolator.sample(mt(280)).unwrap();
        assert_eq!(after_reentry.movers.len(), 1);
        assert_eq!(
            after_reentry.movers[0].origin,
            qf_math::Vec3::new(500.0, 0.0, 0.0)
        );
    }

    #[test]
    fn reentered_mover_does_not_resurrect_pose_from_before_visibility_redaction() {
        let mut interpolator = SnapshotInterpolator::new(20);
        let mut a = world(100);
        a.movers.insert(
            3,
            MoverPose {
                entity: 3,
                model: 1,
                origin: qf_math::Vec3::ZERO,
                angles: qf_math::Vec3::ZERO,
            },
        );
        a.visibility.insert(3, true);
        let mut b = world(106);
        b.movers.insert(
            3,
            MoverPose {
                entity: 3,
                model: 1,
                origin: qf_math::Vec3::new(100.0, 0.0, 0.0),
                angles: qf_math::Vec3::ZERO,
            },
        );
        b.visibility.insert(3, true);
        let mut c = world(112);
        c.movers.insert(
            3,
            MoverPose {
                entity: 3,
                model: 1,
                origin: qf_math::Vec3::new(200.0, 0.0, 0.0),
                angles: qf_math::Vec3::ZERO,
            },
        );
        c.visibility.insert(3, false);
        let mut d = world(118);
        d.movers.insert(
            3,
            MoverPose {
                entity: 3,
                model: 1,
                origin: qf_math::Vec3::new(500.0, 0.0, 0.0),
                angles: qf_math::Vec3::ZERO,
            },
        );
        d.visibility.insert(3, true);

        for snapshot in [&a, &b, &c, &d] {
            interpolator.push(mt(100), snapshot);
        }

        assert!(interpolator.history[0].world.movers.is_empty());
        assert!(interpolator.history[1].world.movers.is_empty());
        assert!(interpolator.sample(mt(160)).unwrap().movers.is_empty());
        let after_reentry = interpolator.sample(mt(280)).unwrap();
        assert_eq!(after_reentry.movers.len(), 1);
        assert_eq!(
            after_reentry.movers[0].origin,
            qf_math::Vec3::new(500.0, 0.0, 0.0)
        );
    }

    #[test]
    fn hidden_mover_removed_and_mover_angles_wrap() {
        let mut interpolator = SnapshotInterpolator::new(20);
        let mut a = world(100);
        a.movers.insert(
            3,
            MoverPose {
                entity: 3,
                model: 1,
                origin: qf_math::Vec3::ZERO,
                angles: qf_math::Vec3::new(0.0, -179.0, 0.0),
            },
        );
        a.visibility.insert(3, true);

        let mut b = world(106);
        b.movers.insert(
            3,
            MoverPose {
                entity: 3,
                model: 1,
                origin: qf_math::Vec3::new(10.0, 0.0, 0.0),
                angles: qf_math::Vec3::new(0.0, 179.0, 0.0),
            },
        );
        b.visibility.insert(3, false);
        interpolator.push(mt(100), &a);
        interpolator.push(mt(150), &b);

        let sampled = interpolator.sample(mt(200)).unwrap();
        assert!(sampled.movers.is_empty());
    }

    #[test]
    fn projectiles_spawn_move_and_despawn() {
        let mut interpolator = SnapshotInterpolator::new(20);
        let mut a = world(100);
        a.projectiles.insert(
            7,
            projectile(7, qf_math::Vec3::ZERO, qf_math::Vec3::new(100.0, 0.0, 0.0)),
        );
        interpolator.push(mt(100), &a);

        let mut b = world(106);
        b.projectiles.insert(
            7,
            projectile(
                7,
                qf_math::Vec3::new(50.0, 0.0, 0.0),
                qf_math::Vec3::new(100.0, 0.0, 0.0),
            ),
        );
        b.projectiles.insert(
            8,
            projectile(8, qf_math::Vec3::new(5.0, 0.0, 0.0), qf_math::Vec3::ZERO),
        );
        interpolator.push(mt(150), &b);

        let sampled = interpolator.sample(mt(200)).unwrap();
        assert!(sampled.projectiles.iter().any(|entry| entry.id == 7));
        assert!(sampled.projectiles.iter().any(|entry| entry.id == 8));

        let c = world(112);
        interpolator.push(mt(200), &c);
        let sampled = interpolator.sample(mt(200)).unwrap();
        assert!(sampled.projectiles.is_empty());
    }

    #[test]
    fn stale_and_tick_wrapped_states_are_ordered() {
        let mut interpolator = SnapshotInterpolator::new(20);
        let mut near_wrap = world(u32::MAX - 2);
        near_wrap
            .players
            .insert(1, player(1, qf_math::Vec3::new(1.0, 0.0, 0.0), 0.0, 0));
        interpolator.push(mt(100), &near_wrap);

        let mut wrapped = world(0);
        wrapped
            .players
            .insert(1, player(1, qf_math::Vec3::new(2.0, 0.0, 0.0), 0.0, 0));
        interpolator.push(mt(150), &wrapped);

        let stale = world(u32::MAX - 3);
        interpolator.push(mt(200), &stale);
        assert_eq!(interpolator.history.len(), 2);

        let sampled = interpolator.sample(mt(200)).unwrap();
        assert_eq!(sampled.players.len(), 1);
    }

    #[test]
    fn history_is_capped_at_eight() {
        let mut interpolator = SnapshotInterpolator::new(20);
        for tick in 1..=12 {
            interpolator.push(mt(tick * 50), &world(tick as u32));
        }
        assert_eq!(interpolator.history.len(), HISTORY_LIMIT);
    }
}
