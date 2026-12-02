use super::MapEntities;
use crate::combat::WeaponId;
use crate::entities::ReplicationDelta;

impl MapEntities {
    /// Returns the complete committed replication state at the latest published tick boundary.
    ///
    /// Pending ECS mutations are not visible here until `Level::tick` advances and the
    /// replication phase atomically commits them. `server_tick` identifies that committed
    /// boundary, not the potentially newer live level clock. `lump_visibility=false` removes
    /// a mover appearance from the protocol view; a later `true` restores it. Replication
    /// bookkeeping is excluded from [`Self::state_hash`].
    ///
    /// Once the level tick has exceeded `u32::MAX`, this method permanently falls back to a
    /// live snapshot with the wrapped wire `server_tick`. Deltas remain unavailable; the
    /// fallback is for establishing a fresh baseline and does not create a new delta epoch.
    pub fn collect_replication_baseline(&self) -> ReplicationDelta {
        super::super::replication::baseline(&self.world)
    }

    /// Returns committed changes since `ack_tick`, or `None` for an invalid ACK.
    ///
    /// Values and removals are read from the coherent state committed at `published_tick`,
    /// never from pending live ECS state. ACKs are accepted exactly when they are not in the
    /// future and are at most 256 ticks behind the published tick (the boundary is inclusive).
    /// An ACK equal to the published tick returns an empty delta. Entries whose committed
    /// value changed after `ack_tick` are included once; tombstones older than the inclusive
    /// window are discarded. A remove followed by a re-add emits only the current upsert while
    /// that key is present. After the level tick exceeds `u32::MAX`, deltas permanently return
    /// `None` and callers must establish a fresh baseline.
    pub fn collect_replication_delta(&self, ack_tick: u32) -> Option<ReplicationDelta> {
        super::super::replication::delta(&self.world, ack_tick)
    }

    pub fn bump_player_teleport_seq(&mut self, slot: u8) {
        if let Some(entity) = super::super::players::roster_entity(&self.world, usize::from(slot))
            && let Some(mut seq) = self
                .world
                .get_mut::<super::super::replication::TeleportSeq>(entity)
        {
            seq.0 = seq.0.wrapping_add(1);
        }
    }

    pub fn player_teleport_seq(&self, slot: u8) -> Option<u8> {
        let entity = super::super::players::roster_entity(&self.world, usize::from(slot))?;
        Some(
            self.world
                .get::<super::super::replication::TeleportSeq>(entity)
                .map_or(0, |seq| seq.0),
        )
    }

    pub fn player_last_fired_weapon(&self, slot: u8) -> Option<WeaponId> {
        let entity = super::super::players::roster_entity(&self.world, usize::from(slot))?;
        self.world
            .get::<super::super::replication::LastFiredWeapon>(entity)
            .and_then(|value| value.0)
    }
}
