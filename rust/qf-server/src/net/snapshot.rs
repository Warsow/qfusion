use qf_content::assets::EntityModelReference;
use qf_protocol::{
    DynamicModelSnap, EntityVisibilityWire, InventoryWire, PlayerRosterEntry, SlotId,
    SnapshotPacket, SpawnCount,
};
use qf_sim::entities::{DynamicModelView, MoverPose, ReplicationDelta};

use crate::{PublishedFrame, ServerError, ServerResult};

pub(crate) fn build_snapshot_with_replication(
    frame: &PublishedFrame,
    base: Option<&PublishedFrame>,
    slot: SlotId,
    spawn_count: SpawnCount,
    acked_cmd_seq: u32,
    replication: ReplicationChanges,
) -> ServerResult<SnapshotPacket> {
    if let Some(base) = base
        && !matches!(
            frame.server_tick.checked_sub(base.server_tick),
            Some(1..=256)
        )
    {
        return Err(ServerError::new(
            "snapshot base is outside the publication window",
        ));
    }

    let mut local_player = frame
        .locals
        .iter()
        .find(|(owner, _)| *owner == slot)
        .map(|(_, local)| (*local).clone())
        .ok_or_else(|| ServerError::new("published frame has no local player for peer"))?;
    let current_hud = frame
        .hud
        .iter()
        .find(|(owner, _)| *owner == slot)
        .map(|(_, hud)| hud);
    let gametype_hud = current_hud.and_then(|hud| {
        let unchanged = base.is_some_and(|base| {
            base.hud
                .iter()
                .any(|(owner, old)| *owner == slot && old == hud)
        });
        if unchanged {
            None
        } else {
            Some((*hud).clone())
        }
    });

    if let Some(base) = base
        && base
            .locals
            .iter()
            .find(|(owner, _)| *owner == slot)
            .is_some_and(|(_, old)| old.inventory == local_player.inventory)
    {
        local_player.inventory = InventoryWire::Unchanged;
    }
    let (roster_upserts, roster_removed) = roster_changes(frame, base, slot)?;
    let ReplicationChanges {
        movers,
        movers_removed,
        entity_visibility,
        dynamic_models_upserted,
        dynamic_models_removed,
    } = replication;
    let (projectiles_upserted, projectiles_removed) = projectile_changes(frame, base, slot)?;

    Ok(SnapshotPacket {
        spawn_count,
        server_tick: frame.server_tick,
        base_tick: base.map(|value| value.server_tick),
        acked_cmd_seq,
        local_player,
        roster_upserts,
        roster_removed,
        movers,
        movers_removed,
        projectiles_upserted,
        projectiles_removed,
        entity_visibility,
        dynamic_models_upserted,
        dynamic_models_removed,
        gametype_hud,
    })
}

pub(crate) fn highest_lump_count(frame: &PublishedFrame) -> ServerResult<u16> {
    let highest_visibility = frame
        .replication
        .lump_visibility
        .iter()
        .map(|(index, _)| *index)
        .max();
    let mut highest = highest_visibility;
    for mover in &frame.replication.movers {
        let index = u16::try_from(mover.entity)
            .map_err(|_| ServerError::new("mover entity index exceeds snapshot wire format"))?;
        highest = Some(highest.map_or(index, |previous| previous.max(index)));
    }
    match highest {
        None => Ok(0),
        Some(index) => u16::try_from(u32::from(index) + 1).map_err(|_| {
            ServerError::new("map has too many entity lumps for snapshot wire format")
        }),
    }
}
// Published frame vectors retain their map-key ordering, avoiding per-peer temporary maps.
fn roster_changes(
    frame: &PublishedFrame,
    base: Option<&PublishedFrame>,
    slot: SlotId,
) -> ServerResult<(Vec<PlayerRosterEntry>, Vec<SlotId>)> {
    let current = frame
        .roster_views
        .iter()
        .find(|(owner, _)| *owner == slot)
        .map(|(_, roster)| roster.as_slice())
        .ok_or_else(|| ServerError::new("published frame has no recipient roster view"))?;
    let previous = base.map(|base| {
        base.roster_views
            .iter()
            .find(|(owner, _)| *owner == slot)
            .map(|(_, roster)| roster.as_slice())
            .unwrap_or(&[])
    });
    let upserts = current
        .iter()
        .filter_map(|entry| {
            let old = previous.and_then(|roster| {
                roster
                    .binary_search_by_key(&entry.slot.as_u8(), |old| old.slot.as_u8())
                    .ok()
                    .map(|index| &roster[index])
            });
            if old.is_some_and(|old| old == entry) {
                return None;
            }
            let mut compact = entry.clone();
            if let Some(old) = old {
                if old.name == compact.name {
                    compact.name = None;
                }
                if let (Some(old_pose), Some(new_pose)) = (&old.pose, &mut compact.pose)
                    && old_pose.inventory == new_pose.inventory
                {
                    new_pose.inventory = InventoryWire::Unchanged;
                }
            }
            Some(compact)
        })
        .collect();
    let removed = previous
        .into_iter()
        .flatten()
        .filter(|entry| {
            current
                .binary_search_by_key(&entry.slot.as_u8(), |current| current.slot.as_u8())
                .is_err()
        })
        .map(|entry| entry.slot)
        .collect();
    Ok((upserts, removed))
}
fn projectile_changes(
    frame: &PublishedFrame,
    base: Option<&PublishedFrame>,
    slot: SlotId,
) -> ServerResult<(Vec<qf_sim::combat::Projectile>, Vec<u32>)> {
    let current = frame
        .projectile_views
        .iter()
        .find(|(owner, _)| *owner == slot)
        .map(|(_, projectiles)| projectiles.as_slice())
        .ok_or_else(|| ServerError::new("published frame has no recipient projectile view"))?;
    let previous = base
        .map(|base| {
            base.projectile_views
                .iter()
                .find(|(owner, _)| *owner == slot)
                .map(|(_, projectiles)| projectiles.as_slice())
                .unwrap_or(&[])
        })
        .unwrap_or(&[]);
    let upserted = current
        .iter()
        .filter(|item| {
            previous
                .binary_search_by_key(&item.id, |old| old.id)
                .map_or(true, |index| previous[index] != **item)
        })
        .cloned()
        .collect();
    let removed = previous
        .iter()
        .filter(|item| {
            current
                .binary_search_by_key(&item.id, |now| now.id)
                .is_err()
        })
        .map(|item| item.id)
        .collect();
    Ok((upserted, removed))
}
#[derive(Clone)]
pub(crate) struct ReplicationChanges {
    movers: Vec<MoverPose>,
    movers_removed: Vec<u32>,
    entity_visibility: EntityVisibilityWire,
    dynamic_models_upserted: Vec<DynamicModelSnap>,
    dynamic_models_removed: Vec<u32>,
}

pub(crate) fn replication_changes(
    current: &ReplicationDelta,
    base: Option<&ReplicationDelta>,
    lump_count: u16,
) -> ServerResult<ReplicationChanges> {
    let base_movers = base.map_or(&[][..], |base| base.movers.as_slice());
    let movers = current
        .movers
        .iter()
        .filter(|mover| {
            base_movers
                .binary_search_by_key(&mover.entity, |old| old.entity)
                .map_or(true, |index| base_movers[index] != **mover)
        })
        .copied()
        .collect();

    let movers_removed = base_movers
        .iter()
        .filter(|mover| {
            current
                .movers
                .binary_search_by_key(&mover.entity, |now| now.entity)
                .is_err()
        })
        .map(|mover| {
            u32::try_from(mover.entity)
                .map_err(|_| ServerError::new("mover entity index exceeds snapshot wire format"))
        })
        .collect::<ServerResult<Vec<_>>>()?;

    if current
        .lump_visibility
        .iter()
        .any(|(index, _)| *index >= lump_count)
    {
        return Err(ServerError::new(
            "entity visibility index exceeds map lump count",
        ));
    }
    let entity_visibility = if let Some(base) = base {
        if base
            .lump_visibility
            .iter()
            .any(|(index, _)| *index >= lump_count)
        {
            return Err(ServerError::new(
                "base visibility index exceeds map lump count",
            ));
        }
        let changes = if current.lump_visibility == base.lump_visibility {
            Vec::new()
        } else {
            let mut current_index = 0;
            let mut base_index = 0;
            let mut changes = Vec::new();
            while current_index < current.lump_visibility.len()
                || base_index < base.lump_visibility.len()
            {
                let current_entry = current.lump_visibility.get(current_index).copied();
                let base_entry = base.lump_visibility.get(base_index).copied();
                let index = match (current_entry, base_entry) {
                    (Some((current, _)), Some((previous, _))) => current.min(previous),
                    (Some((current, _)), None) => current,
                    (None, Some((previous, _))) => previous,
                    (None, None) => break,
                };
                let now = current_entry
                    .filter(|(candidate, _)| *candidate == index)
                    .is_some_and(|(_, visible)| visible);
                let was = base_entry
                    .filter(|(candidate, _)| *candidate == index)
                    .is_some_and(|(_, visible)| visible);
                if now != was {
                    changes.push((index, now));
                }
                if current_entry.is_some_and(|(candidate, _)| candidate == index) {
                    current_index += 1;
                }
                if base_entry.is_some_and(|(candidate, _)| candidate == index) {
                    base_index += 1;
                }
            }
            changes
        };
        EntityVisibilityWire::Delta(changes)
    } else {
        let mut bits = vec![0_u8; usize::from(lump_count).div_ceil(8)];
        for (index, visible) in &current.lump_visibility {
            if *visible {
                bits[usize::from(*index) / 8] |= 1 << (*index % 8);
            }
        }
        EntityVisibilityWire::FullBitset { lump_count, bits }
    };

    let base_models = base.map_or(&[][..], |base| base.dynamic_models.as_slice());
    for model in current.dynamic_models.iter().chain(base_models) {
        dynamic_model_path(model)?;
    }
    let mut dynamic_models_upserted = Vec::new();
    for model in &current.dynamic_models {
        let old = base_models
            .binary_search_by_key(&model.id, |candidate| candidate.id)
            .ok()
            .map(|index| &base_models[index]);
        let changed = match old {
            None => true,
            Some(old) => !dynamic_models_equal(model, old)?,
        };
        if changed {
            dynamic_models_upserted.push(dynamic_model_snap(model)?);
        }
    }
    let dynamic_models_removed = base_models
        .iter()
        .filter(|model| {
            current
                .dynamic_models
                .binary_search_by_key(&model.id, |candidate| candidate.id)
                .is_err()
        })
        .map(|model| model.id)
        .collect();

    Ok(ReplicationChanges {
        movers,
        movers_removed,
        entity_visibility,
        dynamic_models_upserted,
        dynamic_models_removed,
    })
}

fn dynamic_model_path(model: &DynamicModelView) -> ServerResult<&str> {
    let [
        EntityModelReference {
            model: model_path,
            attach_to_tag: None,
            ..
        },
    ] = model.models.as_slice()
    else {
        return Err(ServerError::new(
            "dynamic model cannot be represented by the snapshot wire format",
        ));
    };
    Ok(model_path)
}

fn dynamic_models_equal(left: &DynamicModelView, right: &DynamicModelView) -> ServerResult<bool> {
    Ok(left.origin == right.origin
        && left.yaw_degrees == right.yaw_degrees
        && dynamic_model_path(left)? == dynamic_model_path(right)?
        && left.skin == right.skin)
}

fn dynamic_model_snap(model: &DynamicModelView) -> ServerResult<DynamicModelSnap> {
    Ok(DynamicModelSnap {
        id: model.id,
        origin: model.origin,
        yaw_degrees: model.yaw_degrees,
        model_path: dynamic_model_path(model)?.to_owned(),
        skin: model.skin.clone(),
    })
}
