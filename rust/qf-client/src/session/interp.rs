//! Deterministic interpolation of fully materialized authoritative snapshots.

use std::cmp::Ordering;
use std::collections::VecDeque;
use std::time::Duration;

use qf_protocol::{MonoTime, PlayerRosterEntry};
use qf_sim::combat::Projectile;
use qf_sim::entities::MoverPose;

use super::types::AuthoritativeWorldState;

const HISTORY_LIMIT: usize = 8;
const ANCHOR_WINDOW_LIMIT: usize = 8;
const ANCHOR_OBSERVATION_AGE: Duration = Duration::from_millis(500);
const ANCHOR_NORMAL_SLEW: Duration = Duration::from_millis(2);
const ANCHOR_HARD_RESYNC_THRESHOLD: Duration = Duration::from_millis(128);
const ANCHOR_HARD_RESYNC_SLEW: Duration = Duration::from_millis(16);
const FIXED_TICK_DURATION: Duration = Duration::from_millis(8);
const ADAPTIVE_MIN_DELAY: Duration = Duration::from_millis(8);
const ADAPTIVE_MAX_DELAY: Duration = Duration::from_millis(24);
const EXTRAPOLATION_LIMIT: Duration = Duration::from_millis(24);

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

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
struct InterpolationAnchor {
    tick: u32,
    arrival: Duration,
}

#[derive(Clone, Copy, Debug)]
struct AnchorObservation {
    observed: MonoTime,
    candidate: Duration,
}

/// Retains recent authoritative snapshots and produces deterministic remote presentation poses.
#[derive(Clone, Debug)]
pub struct SnapshotInterpolator {
    snapshot_hz: u16,
    history: Vec<HistoryEntry>,
    anchor: Option<InterpolationAnchor>,
    anchor_candidates: VecDeque<AnchorObservation>,
    last_sample_render: Option<MonoTime>,
    last_sample_server: Option<i128>,
    jitter_millis: u32,
    delay_millis: u32,
}

impl SnapshotInterpolator {
    /// Creates an interpolator for snapshots arriving at the negotiated snapshot rate.
    pub fn new(snapshot_hz: u16) -> Self {
        let snapshot_hz = snapshot_hz.max(1);
        let initial_delay =
            snapshot_interval_for(snapshot_hz).clamp(ADAPTIVE_MIN_DELAY, ADAPTIVE_MAX_DELAY);
        Self {
            snapshot_hz,
            history: Vec::new(),
            anchor: None,
            anchor_candidates: VecDeque::with_capacity(ANCHOR_WINDOW_LIMIT),
            last_sample_render: None,
            last_sample_server: None,
            jitter_millis: 0,
            delay_millis: initial_delay.as_millis().min(u32::MAX as u128) as u32,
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
            entry
                .world
                .projectiles
                .retain(|&id, _| world.projectiles.contains_key(&id));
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
        self.update_anchor(now.0, world.server_tick);
        self.update_adaptive_delay();
    }

    /// Samples a presentation state at deterministic caller time.
    pub fn sample(&mut self, now: MonoTime) -> Option<InterpolatedWorld> {
        if self.history.is_empty() {
            return None;
        }

        let anchor = self.anchor?;
        let presentation_nanos =
            i128::try_from(now.0.saturating_sub(self.interpolation_delay()).as_nanos())
                .unwrap_or(i128::MAX);
        let anchor_nanos = i128::try_from(anchor.arrival.as_nanos()).unwrap_or(i128::MAX);
        let raw_relative = presentation_nanos.saturating_sub(anchor_nanos);
        let server_relative = match self.last_sample_server {
            Some(last) => raw_relative.max(last),
            None => raw_relative,
        };
        let render_time = MonoTime(duration_from_relative_nanos(
            anchor.arrival,
            server_relative,
        ));
        let oldest = self.history.first()?;
        let newest = self.history.last()?;

        let mut sampled = if self.history.len() == 1 {
            let oldest_virtual = tick_time(anchor, oldest.world.server_tick);
            if render_time.0 < oldest_virtual.0 {
                return None;
            }
            let elapsed = render_time.0.saturating_sub(oldest_virtual.0);
            sample_at_or_after(&oldest.world, elapsed, self.extrapolation_limit())
        } else {
            let oldest_virtual = tick_time(anchor, oldest.world.server_tick);
            let newest_virtual = tick_time(anchor, newest.world.server_tick);

            if render_time.0 < oldest_virtual.0 {
                return None;
            }
            if render_time.0 >= newest_virtual.0 {
                let elapsed = render_time.0.saturating_sub(newest_virtual.0);
                sample_at_or_after(&newest.world, elapsed, self.extrapolation_limit())
            } else {
                let mut sample = None;
                for pair in self.history.windows(2) {
                    let older = &pair[0];
                    let newer = &pair[1];
                    let older_virtual = tick_time(anchor, older.world.server_tick);
                    let newer_virtual = tick_time(anchor, newer.world.server_tick);
                    if render_time.0 >= older_virtual.0 && render_time.0 < newer_virtual.0 {
                        let t = fraction(render_time.0, older_virtual.0, newer_virtual.0);
                        sample = Some(interpolate_world(&older.world, &newer.world, t));
                        break;
                    }
                }
                sample?
            }
        };

        self.filter_to_latest_authority(&mut sampled, newest);
        self.last_sample_render = Some(render_time);
        self.last_sample_server = Some(server_relative);
        Some(sampled)
    }

    /// Drops all retained snapshots.
    pub fn clear(&mut self) {
        self.history.clear();
        self.anchor = None;
        self.anchor_candidates.clear();
        self.last_sample_render = None;
        self.last_sample_server = None;
        self.jitter_millis = 0;
        self.delay_millis = self
            .snapshot_interval()
            .clamp(ADAPTIVE_MIN_DELAY, ADAPTIVE_MAX_DELAY)
            .as_millis()
            .min(u32::MAX as u128) as u32;
    }

    fn snapshot_interval(&self) -> Duration {
        snapshot_interval_for(self.snapshot_hz)
    }

    /// Target delay is clamped to 8..=24 ms.  The base follows the measured
    /// server tick gap at 8 ms/tick; measured arrival jitter adds only a
    /// smoothed contribution.  For negotiated periods above 24 ms, 24 ms is
    /// the presentation target and extrapolation is separately capped at
    /// 24 ms.  This can visibly advance the last snapshot during long loss,
    /// trading continuity for bounded prediction instead of an unbounded
    /// velocity extrapolation.
    fn interpolation_delay(&self) -> Duration {
        Duration::from_millis(u64::from(self.delay_millis))
    }

    fn extrapolation_limit(&self) -> Duration {
        self.snapshot_interval().min(EXTRAPOLATION_LIMIT)
    }

    fn update_anchor(&mut self, now: Duration, server_tick: u32) {
        if let Some(anchor) = self.anchor {
            let candidate_delta = signed_tick_delta(server_tick, anchor.tick);
            let candidate = duration_add_signed(
                now,
                candidate_delta * FIXED_TICK_DURATION.as_millis() as i64,
            );

            let cutoff = now.saturating_sub(ANCHOR_OBSERVATION_AGE);
            self.anchor_candidates
                .retain(|observation| observation.observed.0 >= cutoff);

            if self.anchor_candidates.len() == ANCHOR_WINDOW_LIMIT {
                self.anchor_candidates.pop_front();
            }
            self.anchor_candidates.push_back(AnchorObservation {
                observed: MonoTime(now),
                candidate,
            });

            let mut candidates = self
                .anchor_candidates
                .iter()
                .map(|observation| observation.candidate)
                .collect::<Vec<Duration>>();
            candidates.sort_unstable_by_key(Duration::as_nanos);

            if let Some(robust) = candidates.first().copied() {
                let difference = robust.as_nanos().abs_diff(anchor.arrival.as_nanos());
                if difference > ANCHOR_HARD_RESYNC_THRESHOLD.as_nanos() {
                    let arrival =
                        bounded_duration_step(anchor.arrival, robust, ANCHOR_HARD_RESYNC_SLEW);
                    self.anchor = Some(InterpolationAnchor {
                        tick: anchor.tick,
                        arrival,
                    });
                } else {
                    let arrival = bounded_duration_step(anchor.arrival, robust, ANCHOR_NORMAL_SLEW);
                    self.anchor = Some(InterpolationAnchor {
                        tick: anchor.tick,
                        arrival,
                    });
                }
            }
        } else {
            self.anchor = Some(InterpolationAnchor {
                tick: server_tick,
                arrival: now,
            });
            self.anchor_candidates.clear();
            self.anchor_candidates.push_back(AnchorObservation {
                observed: MonoTime(now),
                candidate: now,
            });
        }
    }

    fn update_adaptive_delay(&mut self) {
        let mut deviations = Vec::with_capacity(self.history.len().saturating_sub(1));
        let mut tick_gaps = Vec::with_capacity(self.history.len().saturating_sub(1));

        for pair in self.history.windows(2) {
            let tick_gap = signed_tick_delta(pair[0].world.server_tick, pair[1].world.server_tick);
            if tick_gap <= 0 {
                continue;
            }
            let tick_gap = tick_gap as u32;
            tick_gaps.push(tick_gap);
            let expected = FIXED_TICK_DURATION
                .checked_mul(tick_gap)
                .unwrap_or(Duration::MAX);
            let actual = pair[1].arrival.0.saturating_sub(pair[0].arrival.0);
            deviations.push(actual.as_millis().abs_diff(expected.as_millis()));
        }

        if let Some(&deviation) = deviations.iter().max_by_key(|&&value| value) {
            let deviation = deviation.min(u32::MAX as u128) as u32;
            self.jitter_millis = self
                .jitter_millis
                .saturating_mul(3)
                .saturating_add(deviation)
                / 4;
        }

        tick_gaps.sort_unstable();
        let base_millis = tick_gaps
            .get(tick_gaps.len() / 2)
            .copied()
            .unwrap_or_else(|| {
                let nominal = self.snapshot_interval();
                ((nominal.as_millis() + FIXED_TICK_DURATION.as_millis() - 1)
                    / FIXED_TICK_DURATION.as_millis())
                .min(u32::MAX as u128) as u32
            })
            .saturating_mul(8)
            .clamp(8, 24);

        let target = base_millis
            .saturating_add(self.jitter_millis / 2)
            .clamp(8, 24);

        self.delay_millis = (self.delay_millis.saturating_mul(3).saturating_add(target)) / 4;
        self.delay_millis = self.delay_millis.clamp(8, 24);
    }

    fn filter_to_latest_authority(&self, sampled: &mut InterpolatedWorld, newest: &HistoryEntry) {
        sampled.players.retain(|player| {
            player.pose.is_some()
                && newest
                    .world
                    .players
                    .get(&player.slot.as_u8())
                    .is_some_and(|player| player.pose.is_some())
        });
        sampled.movers.retain(|mover| {
            let lump = u16::try_from(mover.entity).unwrap_or(u16::MAX);
            newest.world.movers.contains_key(&mover.entity)
                && newest.world.visibility.get(&lump) != Some(&false)
        });
        sampled
            .projectiles
            .retain(|projectile| newest.world.projectiles.contains_key(&projectile.id));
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

fn tick_time(anchor: InterpolationAnchor, server_tick: u32) -> MonoTime {
    let delta_ticks = signed_tick_delta(anchor.tick, server_tick);
    let delta_millis = delta_ticks.saturating_mul(FIXED_TICK_DURATION.as_millis() as i64);
    MonoTime(duration_add_signed(anchor.arrival, delta_millis))
}

fn snapshot_interval_for(snapshot_hz: u16) -> Duration {
    Duration::from_millis((1000_u64 / u64::from(snapshot_hz)).max(1))
}

fn signed_tick_delta(from: u32, to: u32) -> i64 {
    let forward = to.wrapping_sub(from);
    if forward < 0x8000_0000 {
        i64::from(forward)
    } else {
        i64::from(forward) - 0x1_0000_0000_i64
    }
}

fn duration_from_relative_nanos(anchor: Duration, relative: i128) -> Duration {
    let anchor_nanos = i128::try_from(anchor.as_nanos()).unwrap_or(i128::MAX);
    let absolute_nanos = anchor_nanos.saturating_add(relative).max(0);
    match u64::try_from(absolute_nanos) {
        Ok(nanos) => Duration::from_nanos(nanos),
        Err(_) => Duration::from_nanos(u64::MAX),
    }
}

fn duration_add_signed(base: Duration, delta_millis: i64) -> Duration {
    if delta_millis >= 0 {
        base.saturating_add(Duration::from_millis(delta_millis as u64))
    } else {
        base.saturating_sub(Duration::from_millis(delta_millis.unsigned_abs()))
    }
}

fn bounded_duration_step(old: Duration, target: Duration, max_step: Duration) -> Duration {
    let old_nanos = old.as_nanos();
    let target_nanos = target.as_nanos();
    if target_nanos >= old_nanos {
        let step = target_nanos
            .saturating_sub(old_nanos)
            .min(max_step.as_nanos());
        Duration::from_nanos(old_nanos.saturating_add(step).min(u64::MAX as u128) as u64)
    } else {
        let step = old_nanos
            .saturating_sub(target_nanos)
            .min(max_step.as_nanos());
        Duration::from_nanos(old_nanos.saturating_sub(step).min(u64::MAX as u128) as u64)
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
        if new_player.pose.is_none() {
            continue;
        }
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
        .filter(|player| player.pose.is_some())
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
        let mut interpolator = SnapshotInterpolator::new(20);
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
    fn projectile_redaction_purges_burst_and_prevents_reentry() {
        let mut interpolator = SnapshotInterpolator::new(20);
        let mut a = world(100);
        a.projectiles.insert(
            7,
            projectile(7, qf_math::Vec3::ZERO, qf_math::Vec3::new(100.0, 0.0, 0.0)),
        );
        let mut b = world(106);
        b.projectiles.insert(
            7,
            projectile(
                7,
                qf_math::Vec3::new(50.0, 0.0, 0.0),
                qf_math::Vec3::new(100.0, 0.0, 0.0),
            ),
        );
        let c = world(112);

        for snapshot in [&a, &b, &c] {
            interpolator.push(mt(100), snapshot);
        }

        assert!(
            interpolator.history[..]
                .iter()
                .all(|entry| !entry.world.projectiles.contains_key(&7))
        );
        assert!(interpolator.sample(mt(160)).unwrap().projectiles.is_empty());

        let mut d = world(118);
        d.projectiles.insert(
            7,
            projectile(7, qf_math::Vec3::new(500.0, 0.0, 0.0), qf_math::Vec3::ZERO),
        );
        interpolator.push(mt(150), &d);
        let after_reentry = interpolator.sample(mt(280)).unwrap();
        assert_eq!(after_reentry.projectiles.len(), 1);
        assert_eq!(after_reentry.projectiles[0].id, 7);
        assert_eq!(
            after_reentry.projectiles[0].origin,
            qf_math::Vec3::new(500.0, 0.0, 0.0)
        );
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
    fn steady_125hz_targets_eight_milliseconds() {
        let mut interpolator = SnapshotInterpolator::new(125);
        for i in 0_u32..8 {
            interpolator.push(mt(u64::from(i) * 8), &world(100 + i));
        }
        assert_eq!(interpolator.interpolation_delay(), Duration::from_millis(8));
        assert_eq!(interpolator.anchor.unwrap().tick, 100);
    }

    #[test]
    fn burst_arrivals_smooth_and_remain_bounded() {
        let mut interpolator = SnapshotInterpolator::new(20);
        for i in 0_u32..6 {
            interpolator.push(mt(100), &world(100 + i * 6));
        }
        let delay = interpolator.interpolation_delay();
        assert!((8..=24).contains(&delay.as_millis()));
        assert_eq!(delay, Duration::from_millis(24));
    }

    #[test]
    fn true_outlier_eviction_does_not_move_virtual_anchor() {
        let mut interpolator = SnapshotInterpolator::new(20);
        for i in 0_u32..6 {
            interpolator.push(mt(100 + u64::from(i) * 48), &world(100 + i * 6));
        }
        let before = interpolator.anchor.unwrap();

        interpolator.push(mt(700), &world(136));
        interpolator.push(mt(750), &world(142));
        let after = interpolator.anchor.unwrap();

        assert_eq!(before.arrival, after.arrival);
        assert_eq!(tick_time(before, 106), tick_time(after, 106));
        assert_eq!(interpolator.history.len(), HISTORY_LIMIT);
    }

    #[test]
    fn sustained_drift_tracks_fifty_over_forty_eight_ms() {
        let mut interpolator = SnapshotInterpolator::new(20);
        interpolator.push(mt(100), &world(100));
        let before = interpolator.anchor.unwrap();

        let mut last_world = world(100);
        for i in 1_u32..20 {
            let mut snapshot = world(100 + i * 6);
            snapshot.projectiles.insert(
                7,
                projectile(
                    7,
                    qf_math::Vec3::new((i * 48) as f32, 0.0, 0.0),
                    qf_math::Vec3::new(1000.0, 0.0, 0.0),
                ),
            );
            last_world = snapshot.clone();
            interpolator.push(mt(100 + u64::from(i) * 50), &snapshot);
        }
        let after = interpolator.anchor.unwrap();

        assert!(after.arrival >= before.arrival);
        assert!(after.arrival > before.arrival);
        assert!(tick_time(after, 100 + 19 * 6).0 >= tick_time(before, 100 + 19 * 6).0);

        let presented = interpolator.sample(mt(1050)).unwrap();
        assert!(
            presented
                .projectiles
                .iter()
                .any(|projectile| projectile.origin.x >= 900.0)
        );
        assert_eq!(
            interpolator
                .history
                .last()
                .map(|entry| entry.world.server_tick),
            Some(last_world.server_tick)
        );
    }

    #[test]
    fn trace1_late_plus36_relocks_from_raw_observation_window() {
        let mut interpolator = SnapshotInterpolator::new(125);
        let mut tick100 = world(100);
        tick100.projectiles.insert(
            7,
            projectile(7, qf_math::Vec3::ZERO, qf_math::Vec3::new(1000.0, 0.0, 0.0)),
        );
        interpolator.push(mt(0), &tick100);

        for tick_offset in 1_u32..8 {
            let mut snapshot = world(100 + tick_offset);
            let origin = qf_math::Vec3::new((tick_offset * 8) as f32, 0.0, 0.0);
            snapshot.projectiles.insert(
                7,
                projectile(7, origin, qf_math::Vec3::new(1000.0, 0.0, 0.0)),
            );
            interpolator.push(mt(u64::from(tick_offset) * 8), &snapshot);
        }

        let mut tick108 = world(108);
        tick108.projectiles.insert(
            7,
            projectile(
                7,
                qf_math::Vec3::new(64.0, 0.0, 0.0),
                qf_math::Vec3::new(1000.0, 0.0, 0.0),
            ),
        );
        interpolator.push(mt(100), &tick108);

        assert_eq!(interpolator.anchor.unwrap().arrival, Duration::ZERO);
        let isolated = interpolator.sample(mt(100)).unwrap();
        let isolated_x = isolated.projectiles[0].origin.x;
        assert_eq!(isolated_x, 72.0);

        let mut last_x = isolated_x;
        for tick in 109_u32..=132 {
            let tick_offset = tick - 100;
            let mut snapshot = world(tick);
            let origin = qf_math::Vec3::new((tick_offset * 8) as f32, 0.0, 0.0);
            snapshot.projectiles.insert(
                7,
                projectile(7, origin, qf_math::Vec3::new(1000.0, 0.0, 0.0)),
            );
            let arrival = 100 + u64::from(tick - 108) * 8;
            interpolator.push(mt(arrival), &snapshot);

            let presented = interpolator.sample(mt(arrival)).unwrap();
            let x = presented.projectiles[0].origin.x;
            assert!(x >= last_x);
            last_x = x;

            if tick == 128 {
                let relocked = interpolator.anchor.unwrap().arrival;
                assert!(relocked >= Duration::from_millis(28));
                assert!(relocked <= Duration::from_millis(36));
            }
            if tick == 132 {
                assert_eq!(
                    interpolator.anchor.unwrap().arrival,
                    Duration::from_millis(36)
                );
            }
        }

        assert_eq!(
            interpolator.anchor.unwrap().arrival,
            Duration::from_millis(36)
        );
    }
    #[test]
    fn trace2_push104_sample40_has_no_world_reversal() {
        let mut interpolator = SnapshotInterpolator::new(125);
        for tick_offset in 0_u32..4 {
            let mut snapshot = world(100 + tick_offset);
            let origin = qf_math::Vec3::new((tick_offset * 8) as f32, 0.0, 0.0);
            snapshot.projectiles.insert(
                7,
                projectile(7, origin, qf_math::Vec3::new(1000.0, 0.0, 0.0)),
            );
            interpolator.push(mt(u64::from(tick_offset) * 10), &snapshot);
        }

        let at39 = interpolator.sample(mt(39)).unwrap();
        assert_eq!(at39.projectiles[0].origin.x, 31.0);

        let mut tick104 = world(104);
        tick104.projectiles.insert(
            7,
            projectile(
                7,
                qf_math::Vec3::new(32.0, 0.0, 0.0),
                qf_math::Vec3::new(1000.0, 0.0, 0.0),
            ),
        );
        interpolator.push(mt(40), &tick104);

        let at40 = interpolator.sample(mt(40)).unwrap();
        assert_eq!(at40.projectiles[0].origin.x, 32.0);
        assert!(at40.projectiles[0].origin.x >= at39.projectiles[0].origin.x);
        assert_eq!(interpolator.anchor.unwrap().arrival, Duration::ZERO);
    }

    #[test]
    fn isolated_late_arrival_eviction_preserves_sampled_position() {
        let mut interpolator = SnapshotInterpolator::new(125);
        let with_stationary_projectile = |tick| {
            let mut snapshot = world(tick);
            snapshot.projectiles.insert(
                7,
                projectile(7, qf_math::Vec3::new(42.0, 0.0, 0.0), qf_math::Vec3::ZERO),
            );
            snapshot
        };

        for tick_offset in 0_u32..8 {
            let snapshot = with_stationary_projectile(100 + tick_offset);
            interpolator.push(mt(u64::from(tick_offset) * 8), &snapshot);
        }
        let before = interpolator.anchor.unwrap();

        let late = with_stationary_projectile(108);
        interpolator.push(mt(100), &late);
        assert_eq!(interpolator.anchor.unwrap(), before);
        let sampled_before = interpolator.sample(mt(100)).unwrap();
        let sampled_x = sampled_before.projectiles[0].origin.x;
        assert_eq!(sampled_x, 42.0);

        for tick in 109_u32..=124 {
            let snapshot = with_stationary_projectile(tick);
            let arrival = u64::from(tick - 100) * 8;
            interpolator.push(mt(arrival), &snapshot);
            if tick == 116 {
                assert_eq!(interpolator.anchor.unwrap(), before);
            }
        }

        assert_eq!(interpolator.anchor.unwrap(), before);
        assert_eq!(interpolator.anchor_candidates.len(), ANCHOR_WINDOW_LIMIT);
        assert!(
            interpolator
                .anchor_candidates
                .iter()
                .all(|observation| observation.observed != mt(100))
        );
        let sampled_after = interpolator.sample(mt(228)).unwrap();
        assert_eq!(sampled_after.projectiles[0].origin.x, sampled_x);
    }
    #[test]
    fn snapshot_rate_change_moves_target_only_within_bounded_delay() {
        let mut interpolator = SnapshotInterpolator::new(125);
        interpolator.push(mt(0), &world(100));
        interpolator.push(mt(8), &world(101));
        let before = interpolator.interpolation_delay();

        interpolator.snapshot_hz = 20;
        for tick_offset in 2_u32..8 {
            interpolator.push(mt(u64::from(tick_offset) * 50), &world(100 + tick_offset));
        }

        let after = interpolator.interpolation_delay();
        assert!(after >= Duration::from_millis(8));
        assert!(after <= Duration::from_millis(24));
        assert!(after.as_millis() >= before.as_millis().min(24));

        interpolator.snapshot_hz = 125;
        interpolator.push(mt(400), &world(108));
        let restored = interpolator.interpolation_delay();
        assert!(restored >= Duration::from_millis(8));
        assert!(restored <= Duration::from_millis(24));
    }
    #[test]
    fn clock_offset_tracks_rate_change_smoothly() {
        let mut interpolator = SnapshotInterpolator::new(125);
        interpolator.push(mt(0), &world(100));
        interpolator.push(mt(8), &world(101));
        interpolator.push(mt(16), &world(102));
        let before = interpolator.anchor.unwrap();

        for i in 3_u32..12 {
            interpolator.push(mt(u64::from(i) * 16), &world(100 + i));
        }
        let after = interpolator.anchor.unwrap();

        assert!(after.arrival >= before.arrival);
        assert!(
            after
                .arrival
                .as_millis()
                .abs_diff(before.arrival.as_millis())
                <= 24
        );
    }

    #[test]
    fn clock_offset_is_wrap_safe_and_virtual_ticks_stay_ordered() {
        let mut interpolator = SnapshotInterpolator::new(125);
        interpolator.push(mt(100), &world(u32::MAX - 2));
        interpolator.push(mt(150), &world(0));
        interpolator.push(mt(200), &world(2));

        let anchor = interpolator.anchor.unwrap();
        let first = tick_time(anchor, u32::MAX - 2);
        let second = tick_time(anchor, 0);
        let third = tick_time(anchor, 2);
        assert!(first.0 <= second.0);
        assert!(second.0 <= third.0);
    }

    #[test]
    fn hard_resync_does_not_reset_last_sample_server_or_reverse_projectiles() {
        let mut interpolator = SnapshotInterpolator::new(125);
        for tick_offset in 0_u32..2 {
            let mut snapshot = world(100 + tick_offset);
            snapshot.projectiles.insert(
                7,
                projectile(
                    7,
                    qf_math::Vec3::new((tick_offset * 8) as f32, 0.0, 0.0),
                    qf_math::Vec3::new(1000.0, 0.0, 0.0),
                ),
            );
            interpolator.push(mt(u64::from(tick_offset) * 8), &snapshot);
        }

        let before = interpolator.sample(mt(16)).unwrap();
        let before_x = before.projectiles[0].origin.x;
        let last_before_resync = interpolator.last_sample_server;
        assert_eq!(last_before_resync, Some(8_000_000));

        let mut resync = world(102);
        resync.projectiles.insert(
            7,
            projectile(
                7,
                qf_math::Vec3::new(16.0, 0.0, 0.0),
                qf_math::Vec3::new(1000.0, 0.0, 0.0),
            ),
        );
        interpolator.push(mt(600), &resync);

        assert!(
            interpolator
                .anchor_candidates
                .iter()
                .all(|observation| observation.observed.0 >= Duration::from_millis(100))
        );
        assert_eq!(interpolator.anchor_candidates.len(), 1);
        assert_eq!(
            interpolator.anchor_candidates.front().unwrap().candidate,
            Duration::from_millis(584)
        );
        assert!(Duration::from_millis(584).as_nanos() > Duration::from_millis(128).as_nanos());
        assert_eq!(
            interpolator.anchor.unwrap().arrival,
            Duration::from_millis(16)
        );
        assert_eq!(interpolator.last_sample_server, last_before_resync);

        let mut last_x = before_x;
        for now_ms in [600_u64, 608, 616, 624, 632] {
            let presented = interpolator.sample(mt(now_ms)).unwrap();
            let x = presented.projectiles[0].origin.x;
            assert!(x >= last_x);
            last_x = x;
        }
    }

    #[test]
    fn trace_2_anchor_increase_clamps_relative_server_coordinate() {
        let mut interpolator = SnapshotInterpolator::new(125);

        let mut world39 = world(100);
        world39.projectiles.insert(
            7,
            projectile(
                7,
                qf_math::Vec3::new(31.0, 0.0, 0.0),
                qf_math::Vec3::new(1000.0, 0.0, 0.0),
            ),
        );
        interpolator.push(mt(0), &world39);

        let mut world40 = world(101);
        world40.projectiles.insert(
            7,
            projectile(
                7,
                qf_math::Vec3::new(32.0, 0.0, 0.0),
                qf_math::Vec3::new(1000.0, 0.0, 0.0),
            ),
        );
        interpolator.push(mt(8), &world40);

        let x39 = interpolator.sample(mt(39)).unwrap().projectiles[0].origin.x;
        assert_eq!(interpolator.last_sample_server, Some(31_000_000));

        let mut anchor = interpolator.anchor.unwrap();
        anchor.arrival = Duration::from_millis(2);
        interpolator.anchor = Some(anchor);

        let x40 = interpolator.sample(mt(40)).unwrap().projectiles[0].origin.x;
        assert!(x40 >= x39);
        assert_eq!(interpolator.last_sample_server, Some(31_000_000));
        assert_eq!(interpolator.last_sample_render, Some(mt(33)));
    }

    #[test]
    fn presentation_sample_time_is_monotonic() {
        let mut interpolator = SnapshotInterpolator::new(20);
        interpolator.push(mt(100), &world(100));
        interpolator.push(mt(150), &world(106));

        let _ = interpolator.sample(mt(300)).unwrap();
        let first_render = interpolator.last_sample_render;
        let _ = interpolator.sample(mt(200)).unwrap();
        let second_render = interpolator.last_sample_render;

        assert_eq!(first_render, second_render);
    }

    #[test]
    fn loss_increases_tick_gap_delay_and_stays_bounded() {
        let mut interpolator = SnapshotInterpolator::new(125);
        interpolator.push(mt(0), &world(100));
        interpolator.push(mt(16), &world(102));
        interpolator.push(mt(32), &world(105));
        let delay = interpolator.interpolation_delay();
        assert!(delay >= Duration::from_millis(8));
        assert!(delay <= Duration::from_millis(24));
        assert!(delay >= Duration::from_millis(8));
    }

    #[test]
    fn lower_snapshot_rates_use_twenty_four_millisecond_ceiling() {
        assert_eq!(
            SnapshotInterpolator::new(10).interpolation_delay(),
            Duration::from_millis(24)
        );
        assert_eq!(
            SnapshotInterpolator::new(20).interpolation_delay(),
            Duration::from_millis(24)
        );
    }

    #[test]
    fn rollover_and_wrap_signed_tick_deltas() {
        assert_eq!(signed_tick_delta(u32::MAX - 1, 0), 2);
        assert_eq!(signed_tick_delta(0, u32::MAX - 1), -2);
        let anchor = InterpolationAnchor {
            tick: u32::MAX - 1,
            arrival: Duration::from_millis(100),
        };
        assert_eq!(tick_time(anchor, 0), MonoTime(Duration::from_millis(116)));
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
