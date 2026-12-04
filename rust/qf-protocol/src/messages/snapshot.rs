//! Snapshot and snapshot-fragment wire messages.
//!
//! Version 2 encodes fields in declaration order, uses one-byte sequential
//! tags for options and variants, and prefixes vectors with a big-endian `u16`
//! count. Snapshot codecs write into caller-owned storage without allocating.
use crate::codec::{WireReader, WireWriter};
use crate::sim_codec::{
    read_inventory, read_mover, read_pmove, read_projectile, read_team, read_vec3, write_inventory,
    write_mover, write_pmove, write_projectile, write_team, write_vec3,
};
use crate::types::{
    BoundedDatagram, MAX_FRAGMENT_DATA, MAX_RELIABLE_MESSAGE, MAX_SNAPSHOT_FRAGMENTS,
    ProtocolError, SlotId, SpawnCount,
};
use qf_math::Vec3;
use qf_sim::combat::{Inventory, Projectile, Team};
use qf_sim::entities::MoverPose;
use qf_sim::movement::pmove::PmoveState;

const MAX_COLLECTION: usize = 1024;
const MAX_ROSTER: usize = 64;
const MAX_VISIBILITY_BYTES: usize = MAX_COLLECTION;

fn invalid(field: &'static str) -> ProtocolError {
    ProtocolError::InvalidField(field)
}
fn write_count(
    w: &mut WireWriter<'_>,
    count: usize,
    max: usize,
    field: &'static str,
) -> Result<(), ProtocolError> {
    if count > max {
        return Err(invalid(field));
    }
    w.write_u16(u16::try_from(count).map_err(|_| invalid(field))?)
}
fn read_count(
    r: &mut WireReader<'_>,
    max: usize,
    minimum: usize,
    field: &'static str,
) -> Result<usize, ProtocolError> {
    let count = usize::from(r.read_u16()?);
    if count > max {
        return Err(invalid(field));
    }
    let needed = count.checked_mul(minimum).ok_or(invalid(field))?;
    if needed > r.remaining() {
        return Err(ProtocolError::Truncated);
    }
    Ok(count)
}
fn write_option_tag<T>(w: &mut WireWriter<'_>, value: Option<&T>) -> Result<(), ProtocolError> {
    w.write_u8(u8::from(value.is_some()))
}
fn read_option_tag(r: &mut WireReader<'_>, field: &'static str) -> Result<bool, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(false),
        1 => Ok(true),
        _ => Err(invalid(field)),
    }
}
fn write_inventory_wire(
    w: &mut WireWriter<'_>,
    value: &InventoryWire,
) -> Result<(), ProtocolError> {
    match value {
        InventoryWire::Absent => w.write_u8(0),
        InventoryWire::Unchanged => w.write_u8(1),
        InventoryWire::Present(inv) => {
            w.write_u8(2)?;
            write_inventory(w, inv)
        }
    }
}
fn read_inventory_wire(r: &mut WireReader<'_>) -> Result<InventoryWire, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(InventoryWire::Absent),
        1 => Ok(InventoryWire::Unchanged),
        2 => read_inventory(r).map(InventoryWire::Present),
        _ => Err(invalid("snapshot.inventory")),
    }
}

/// Describes whether a snapshot carries inventory data or inherits it.
#[derive(Clone, Debug, PartialEq)]
pub enum InventoryWire {
    Absent,
    Unchanged,
    Present(Inventory),
}

impl InventoryWire {
    pub fn as_ref(&self) -> Option<&Inventory> {
        match self {
            Self::Present(inventory) => Some(inventory),
            Self::Absent | Self::Unchanged => None,
        }
    }

    pub fn is_none(&self) -> bool {
        matches!(self, Self::Absent)
    }

    pub fn unwrap(self) -> Inventory {
        match self {
            Self::Present(inventory) => inventory,
            Self::Absent | Self::Unchanged => panic!("inventory is not present"),
        }
    }

    pub fn expect(self, message: &str) -> Inventory {
        match self {
            Self::Present(inventory) => inventory,
            Self::Absent | Self::Unchanged => panic!("{message}"),
        }
    }
}
#[derive(Clone, Debug, PartialEq)]
pub struct LocalPlayerSnap {
    pub pmove: PmoveState,
    pub noclip: bool,
    pub alive: bool,
    pub team: Team,
    pub health: i16,
    pub armor: i16,
    pub can_shoot: bool,
    pub movement_locked: bool,
    pub is_ready: bool,
    pub can_ready: bool,
    pub teleport_seq: u8,
    pub inventory: InventoryWire,
}
#[derive(Clone, Debug, PartialEq)]
pub struct PlayerRosterEntry {
    pub slot: SlotId,
    pub name: Option<String>,
    pub is_bot: bool,
    pub team: Team,
    pub alive: bool,
    pub ready: bool,
    pub is_carrier: bool,
    pub teleport_seq: u8,
    pub pose: Option<PlayerRosterPose>,
}
#[derive(Clone, Debug, PartialEq)]
pub struct PlayerRosterPose {
    pub origin: Vec3,
    pub velocity: Vec3,
    pub yaw: f32,
    pub pitch: f32,
    pub firing_laser: bool,
    pub health: i16,
    pub armor: i16,
    pub inventory: InventoryWire,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum EntityVisibilityWire {
    FullBitset { lump_count: u16, bits: Vec<u8> },
    Delta(Vec<(u16, bool)>),
}
#[derive(Clone, Debug, PartialEq)]
pub struct DynamicModelSnap {
    pub id: u32,
    pub origin: Vec3,
    pub yaw_degrees: f32,
    pub model_path: String,
    pub skin: Option<String>,
}
#[derive(Clone, Debug, PartialEq)]
pub struct BombHudWire {
    pub match_state: String,
    pub round_state: String,
    pub round: i32,
    pub clock_ms: i32,
    pub score: [i32; 2],
    pub attacker: bool,
    pub carrying: bool,
    pub bomb: String,
    pub bomb_origin: Option<Vec3>,
    pub site: String,
    pub plant_site: String,
    pub progress: f32,
    pub winner: i8,
    pub can_shoot: bool,
    pub ready: bool,
    pub carrier_pref: bool,
    pub spectating: bool,
}
#[derive(Clone, Debug, PartialEq)]
pub enum GametypeHudWire {
    Freeplay { can_shoot: bool },
    Bomb(BombHudWire),
}
/// A full or delta snapshot; baseline selection and application belong to the receiver.
#[derive(Clone, Debug, PartialEq)]
pub struct SnapshotPacket {
    pub spawn_count: SpawnCount,
    pub server_tick: u32,
    pub base_tick: Option<u32>,
    pub acked_cmd_seq: u32,
    pub local_player: LocalPlayerSnap,
    pub roster_upserts: Vec<PlayerRosterEntry>,
    pub roster_removed: Vec<SlotId>,
    pub movers: Vec<MoverPose>,
    pub movers_removed: Vec<u32>,
    pub projectiles_upserted: Vec<Projectile>,
    pub projectiles_removed: Vec<u32>,
    pub entity_visibility: EntityVisibilityWire,
    pub dynamic_models_upserted: Vec<DynamicModelSnap>,
    pub dynamic_models_removed: Vec<u32>,
    pub gametype_hud: Option<GametypeHudWire>,
}
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct SnapshotFragment {
    pub server_tick: u32,
    pub fragment_index: u8,
    pub fragment_count: u8,
    pub data: Vec<u8>,
}
impl SnapshotFragment {
    pub fn validate(&self) -> Result<(), ProtocolError> {
        if !(2..=MAX_SNAPSHOT_FRAGMENTS).contains(&self.fragment_count) {
            return if self.fragment_count > MAX_SNAPSHOT_FRAGMENTS {
                Err(ProtocolError::TooManyFragments(self.fragment_count))
            } else {
                Err(invalid("snapshot_fragment.count"))
            };
        }
        if self.fragment_index >= self.fragment_count {
            return Err(invalid("snapshot_fragment.index"));
        }
        if self.data.is_empty() || self.data.len() > MAX_FRAGMENT_DATA {
            return Err(invalid("snapshot_fragment.data"));
        }
        if self.fragment_index + 1 < self.fragment_count && self.data.len() != MAX_FRAGMENT_DATA {
            return Err(invalid("snapshot_fragment.data_length"));
        }
        Ok(())
    }
}
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct SnapshotDatagrams {
    pub datagrams: Vec<BoundedDatagram>,
}
impl SnapshotDatagrams {
    pub fn try_new(datagrams: Vec<BoundedDatagram>) -> Result<Self, ProtocolError> {
        if datagrams.is_empty() {
            return Err(invalid("snapshot_datagrams.count"));
        }
        if datagrams.len() > usize::from(MAX_SNAPSHOT_FRAGMENTS) {
            return Err(ProtocolError::TooManyFragments(
                u8::try_from(datagrams.len()).unwrap_or(u8::MAX),
            ));
        }
        Ok(Self { datagrams })
    }
}
fn validate_visibility(value: &EntityVisibilityWire) -> Result<(), ProtocolError> {
    match value {
        EntityVisibilityWire::FullBitset { lump_count, bits } => {
            let expected = usize::from(*lump_count).div_ceil(8);
            if bits.len() != expected || bits.len() > MAX_VISIBILITY_BYTES {
                return Err(invalid("entity_visibility.bits"));
            }
            let remainder = *lump_count % 8;
            if remainder != 0 {
                let mask = (1_u8 << remainder) - 1;
                if bits.last().is_some_and(|last| *last & !mask != 0) {
                    return Err(invalid("entity_visibility.padding"));
                }
            }
        }
        EntityVisibilityWire::Delta(changes) => {
            if changes.len() > MAX_COLLECTION {
                return Err(invalid("entity_visibility.delta"));
            }
            for (i, (lump, _)) in changes.iter().enumerate() {
                if changes[..i].iter().any(|(old, _)| old == lump) {
                    return Err(invalid("entity_visibility.duplicate"));
                }
            }
        }
    }
    Ok(())
}
fn validate_inventory_wire(value: &InventoryWire, has_base: bool) -> Result<(), ProtocolError> {
    if matches!(value, InventoryWire::Unchanged) && !has_base {
        return Err(invalid("snapshot.inventory_unchanged"));
    }
    Ok(())
}
fn validate_snapshot(p: &SnapshotPacket) -> Result<(), ProtocolError> {
    let has_base = p.base_tick.is_some();
    validate_inventory_wire(&p.local_player.inventory, has_base)?;
    if !has_base && p.roster_upserts.iter().any(|entry| entry.name.is_none()) {
        return Err(invalid("snapshot.roster_name"));
    }
    for entry in &p.roster_upserts {
        if let Some(pose) = &entry.pose {
            validate_inventory_wire(&pose.inventory, has_base)?;
        }
    }
    if p.base_tick.is_none() && matches!(&p.entity_visibility, EntityVisibilityWire::Delta(_)) {
        return Err(invalid("snapshot.full_visibility"));
    }
    if p.roster_upserts.len() > MAX_ROSTER || p.roster_removed.len() > MAX_ROSTER {
        return Err(invalid("snapshot.roster_count"));
    }
    if p.movers.len() > MAX_COLLECTION
        || p.movers_removed.len() > MAX_COLLECTION
        || p.projectiles_upserted.len() > MAX_COLLECTION
        || p.projectiles_removed.len() > MAX_COLLECTION
        || p.dynamic_models_upserted.len() > MAX_COLLECTION
        || p.dynamic_models_removed.len() > MAX_COLLECTION
    {
        return Err(invalid("snapshot.collection_count"));
    }
    for (i, e) in p.roster_upserts.iter().enumerate() {
        if p.roster_upserts[..i].iter().any(|old| old.slot == e.slot)
            || p.roster_removed.contains(&e.slot)
        {
            return Err(invalid("snapshot.roster_slot"));
        }
    }
    for (i, slot) in p.roster_removed.iter().enumerate() {
        if p.roster_removed[..i].contains(slot) {
            return Err(invalid("snapshot.roster_removed"));
        }
    }
    for (i, mover) in p.movers.iter().enumerate() {
        if p.movers[..i].iter().any(|old| old.entity == mover.entity)
            || p.movers_removed
                .contains(&(u32::try_from(mover.entity).map_err(|_| invalid("mover.entity"))?))
        {
            return Err(invalid("snapshot.mover_entity"));
        }
    }
    for (i, id) in p.movers_removed.iter().enumerate() {
        if p.movers_removed[..i].contains(id) {
            return Err(invalid("snapshot.mover_removed"));
        }
    }
    for (i, item) in p.projectiles_upserted.iter().enumerate() {
        if p.projectiles_upserted[..i]
            .iter()
            .any(|old| old.id == item.id)
            || p.projectiles_removed.contains(&item.id)
        {
            return Err(invalid("snapshot.projectile_id"));
        }
    }
    for (i, id) in p.projectiles_removed.iter().enumerate() {
        if p.projectiles_removed[..i].contains(id) {
            return Err(invalid("snapshot.projectile_removed"));
        }
    }
    for (i, item) in p.dynamic_models_upserted.iter().enumerate() {
        if p.dynamic_models_upserted[..i]
            .iter()
            .any(|old| old.id == item.id)
            || p.dynamic_models_removed.contains(&item.id)
        {
            return Err(invalid("snapshot.dynamic_model_id"));
        }
    }
    for (i, id) in p.dynamic_models_removed.iter().enumerate() {
        if p.dynamic_models_removed[..i].contains(id) {
            return Err(invalid("snapshot.dynamic_model_removed"));
        }
    }
    validate_visibility(&p.entity_visibility)
}
fn write_local(w: &mut WireWriter<'_>, v: &LocalPlayerSnap) -> Result<(), ProtocolError> {
    write_pmove(w, &v.pmove)?;
    w.write_bool(v.noclip)?;
    w.write_bool(v.alive)?;
    write_team(w, &v.team)?;
    w.write_i16(v.health)?;
    w.write_i16(v.armor)?;
    w.write_bool(v.can_shoot)?;
    w.write_bool(v.movement_locked)?;
    w.write_bool(v.is_ready)?;
    w.write_bool(v.can_ready)?;
    w.write_u8(v.teleport_seq)?;
    write_inventory_wire(w, &v.inventory)
}
fn read_local(r: &mut WireReader<'_>) -> Result<LocalPlayerSnap, ProtocolError> {
    Ok(LocalPlayerSnap {
        pmove: read_pmove(r)?,
        noclip: r.read_bool()?,
        alive: r.read_bool()?,
        team: read_team(r)?,
        health: r.read_i16()?,
        armor: r.read_i16()?,
        can_shoot: r.read_bool()?,
        movement_locked: r.read_bool()?,
        is_ready: r.read_bool()?,
        can_ready: r.read_bool()?,
        teleport_seq: r.read_u8()?,
        inventory: read_inventory_wire(r)?,
    })
}
fn write_roster(w: &mut WireWriter<'_>, v: &PlayerRosterEntry) -> Result<(), ProtocolError> {
    w.write_u8(v.slot.as_u8())?;
    write_option_tag(w, v.name.as_ref())?;
    if let Some(name) = &v.name {
        w.write_str(name)?;
    }
    w.write_bool(v.is_bot)?;
    write_team(w, &v.team)?;
    w.write_bool(v.alive)?;
    w.write_bool(v.ready)?;
    w.write_bool(v.is_carrier)?;
    w.write_u8(v.teleport_seq)?;
    write_option_tag(w, v.pose.as_ref())?;
    if let Some(pose) = &v.pose {
        write_vec3(w, &pose.origin)?;
        write_vec3(w, &pose.velocity)?;
        w.write_f32(pose.yaw, "roster.yaw")?;
        w.write_f32(pose.pitch, "roster.pitch")?;
        w.write_bool(pose.firing_laser)?;
        w.write_i16(pose.health)?;
        w.write_i16(pose.armor)?;
        write_inventory_wire(w, &pose.inventory)?;
    }
    Ok(())
}
fn read_roster(r: &mut WireReader<'_>) -> Result<PlayerRosterEntry, ProtocolError> {
    let slot = SlotId::new(r.read_u8()?)?;
    let name = if read_option_tag(r, "roster.name")? {
        Some(r.read_str()?.to_owned())
    } else {
        None
    };
    let is_bot = r.read_bool()?;
    let team = read_team(r)?;
    let alive = r.read_bool()?;
    let ready = r.read_bool()?;
    let is_carrier = r.read_bool()?;
    let teleport_seq = r.read_u8()?;
    let pose = if read_option_tag(r, "roster.pose")? {
        Some(PlayerRosterPose {
            origin: read_vec3(r)?,
            velocity: read_vec3(r)?,
            yaw: r.read_f32("roster.yaw")?,
            pitch: r.read_f32("roster.pitch")?,
            firing_laser: r.read_bool()?,
            health: r.read_i16()?,
            armor: r.read_i16()?,
            inventory: read_inventory_wire(r)?,
        })
    } else {
        None
    };
    Ok(PlayerRosterEntry {
        slot,
        name,
        is_bot,
        team,
        alive,
        ready,
        is_carrier,
        teleport_seq,
        pose,
    })
}
fn write_visibility(w: &mut WireWriter<'_>, v: &EntityVisibilityWire) -> Result<(), ProtocolError> {
    match v {
        EntityVisibilityWire::FullBitset { lump_count, bits } => {
            w.write_u8(0)?;
            w.write_u16(*lump_count)?;
            write_count(
                w,
                bits.len(),
                MAX_VISIBILITY_BYTES,
                "entity_visibility.bits",
            )?;
            w.write_bytes(bits)
        }
        EntityVisibilityWire::Delta(changes) => {
            w.write_u8(1)?;
            write_count(w, changes.len(), MAX_COLLECTION, "entity_visibility.delta")?;
            for (index, visible) in changes {
                w.write_u16(*index)?;
                w.write_bool(*visible)?;
            }
            Ok(())
        }
    }
}
fn read_visibility(r: &mut WireReader<'_>) -> Result<EntityVisibilityWire, ProtocolError> {
    match r.read_u8()? {
        0 => {
            let lump_count = r.read_u16()?;
            let expected = usize::from(lump_count).div_ceil(8);
            let count = read_count(r, MAX_VISIBILITY_BYTES, 1, "entity_visibility.bits")?;
            if count != expected {
                return Err(invalid("entity_visibility.bits"));
            }
            let value = EntityVisibilityWire::FullBitset {
                lump_count,
                bits: r.read_bytes(count)?.to_vec(),
            };
            validate_visibility(&value)?;
            Ok(value)
        }
        1 => {
            let count = read_count(r, MAX_COLLECTION, 3, "entity_visibility.delta")?;
            let mut changes = Vec::with_capacity(count);
            for _ in 0..count {
                changes.push((r.read_u16()?, r.read_bool()?));
            }
            let value = EntityVisibilityWire::Delta(changes);
            validate_visibility(&value)?;
            Ok(value)
        }
        _ => Err(invalid("entity_visibility")),
    }
}
fn write_model(w: &mut WireWriter<'_>, v: &DynamicModelSnap) -> Result<(), ProtocolError> {
    w.write_u32(v.id)?;
    write_vec3(w, &v.origin)?;
    w.write_f32(v.yaw_degrees, "dynamic_model.yaw")?;
    w.write_str(&v.model_path)?;
    write_option_tag(w, v.skin.as_ref())?;
    if let Some(skin) = &v.skin {
        w.write_str(skin)?;
    }
    Ok(())
}
fn read_model(r: &mut WireReader<'_>) -> Result<DynamicModelSnap, ProtocolError> {
    let id = r.read_u32()?;
    let origin = read_vec3(r)?;
    let yaw_degrees = r.read_f32("dynamic_model.yaw")?;
    let model_path = r.read_str()?.to_owned();
    let skin = if read_option_tag(r, "dynamic_model.skin")? {
        Some(r.read_str()?.to_owned())
    } else {
        None
    };
    Ok(DynamicModelSnap {
        id,
        origin,
        yaw_degrees,
        model_path,
        skin,
    })
}
fn write_bomb(w: &mut WireWriter<'_>, v: &BombHudWire) -> Result<(), ProtocolError> {
    w.write_str(&v.match_state)?;
    w.write_str(&v.round_state)?;
    w.write_i32(v.round)?;
    w.write_i32(v.clock_ms)?;
    w.write_i32(v.score[0])?;
    w.write_i32(v.score[1])?;
    w.write_bool(v.attacker)?;
    w.write_bool(v.carrying)?;
    w.write_str(&v.bomb)?;
    write_option_tag(w, v.bomb_origin.as_ref())?;
    if let Some(origin) = v.bomb_origin {
        write_vec3(w, &origin)?;
    }
    w.write_str(&v.site)?;
    w.write_str(&v.plant_site)?;
    w.write_f32(v.progress, "bomb_hud.progress")?;
    w.write_i8(v.winner)?;
    w.write_bool(v.can_shoot)?;
    w.write_bool(v.ready)?;
    w.write_bool(v.carrier_pref)?;
    w.write_bool(v.spectating)
}
fn read_bomb(r: &mut WireReader<'_>) -> Result<BombHudWire, ProtocolError> {
    let match_state = r.read_str()?.to_owned();
    let round_state = r.read_str()?.to_owned();
    let round = r.read_i32()?;
    let clock_ms = r.read_i32()?;
    let score = [r.read_i32()?, r.read_i32()?];
    let attacker = r.read_bool()?;
    let carrying = r.read_bool()?;
    let bomb = r.read_str()?.to_owned();
    let bomb_origin = if read_option_tag(r, "bomb_hud.origin")? {
        Some(read_vec3(r)?)
    } else {
        None
    };
    Ok(BombHudWire {
        match_state,
        round_state,
        round,
        clock_ms,
        score,
        attacker,
        carrying,
        bomb,
        bomb_origin,
        site: r.read_str()?.to_owned(),
        plant_site: r.read_str()?.to_owned(),
        progress: r.read_f32("bomb_hud.progress")?,
        winner: r.read_i8()?,
        can_shoot: r.read_bool()?,
        ready: r.read_bool()?,
        carrier_pref: r.read_bool()?,
        spectating: r.read_bool()?,
    })
}
fn write_hud(w: &mut WireWriter<'_>, v: &GametypeHudWire) -> Result<(), ProtocolError> {
    match v {
        GametypeHudWire::Freeplay { can_shoot } => {
            w.write_u8(0)?;
            w.write_bool(*can_shoot)
        }
        GametypeHudWire::Bomb(bomb) => {
            w.write_u8(1)?;
            write_bomb(w, bomb)
        }
    }
}
fn read_hud(r: &mut WireReader<'_>) -> Result<GametypeHudWire, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(GametypeHudWire::Freeplay {
            can_shoot: r.read_bool()?,
        }),
        1 => Ok(GametypeHudWire::Bomb(read_bomb(r)?)),
        _ => Err(invalid("gametype_hud")),
    }
}

const COMPRESSION_MARKER: &[u8; 8] = b"\0\0\0\0CMP1";

fn compress_snapshot(input: &[u8], output: &mut [u8]) -> Result<usize, ProtocolError> {
    if output.len() < COMPRESSION_MARKER.len() {
        return Err(ProtocolError::BufferFull);
    }
    output[..COMPRESSION_MARKER.len()].copy_from_slice(COMPRESSION_MARKER);
    let mut read = 0;
    let mut write = COMPRESSION_MARKER.len();
    while read < input.len() {
        let zero_run = if input[read] == 0 {
            input[read..]
                .iter()
                .take(131)
                .take_while(|byte| **byte == 0)
                .count()
        } else {
            0
        };
        if zero_run >= 4 {
            output
                .get_mut(write..write + 2)
                .ok_or(ProtocolError::BufferFull)?
                .copy_from_slice(&[0xff, zero_run as u8]);
            write += 2;
            read += zero_run;
            continue;
        }
        let mut literal = 0;
        while read + literal < input.len() && literal < 128 {
            if input[read + literal] == 0 {
                let run = input[read + literal..]
                    .iter()
                    .take(4)
                    .take_while(|byte| **byte == 0)
                    .count();
                if run == 4 {
                    break;
                }
            }
            literal += 1;
        }
        write_literal(input, read, literal, output, &mut write)?;
        read += literal;
    }
    Ok(write)
}
fn write_literal(
    input: &[u8],
    start: usize,
    length: usize,
    output: &mut [u8],
    write: &mut usize,
) -> Result<(), ProtocolError> {
    if length == 0 || length > 128 || *write + 1 + length > output.len() {
        return Err(ProtocolError::BufferFull);
    }
    output[*write] = u8::try_from(length - 1).expect("bounded literal length");
    output[*write + 1..*write + 1 + length].copy_from_slice(&input[start..start + length]);
    *write += 1 + length;
    Ok(())
}

fn decompress_snapshot(input: &[u8], output: &mut [u8]) -> Result<usize, ProtocolError> {
    let mut read = 0;
    let mut write = 0;
    while read < input.len() {
        let control = input[read];
        read += 1;
        if control < 0x80 {
            let length = usize::from(control) + 1;
            let source = input
                .get(read..read + length)
                .ok_or(ProtocolError::Truncated)?;
            let destination = output
                .get_mut(write..write + length)
                .ok_or(ProtocolError::BufferFull)?;
            destination.copy_from_slice(source);
            read += length;
            write += length;
        } else if control == 0xff {
            let length = usize::from(*input.get(read).ok_or(ProtocolError::Truncated)?);
            read += 1;
            output
                .get_mut(write..write + length)
                .ok_or(ProtocolError::BufferFull)?
                .fill(0);
            write += length;
        } else {
            let length = usize::from(control & 0x7f) + 4;
            let distance_bytes = input.get(read..read + 2).ok_or(ProtocolError::Truncated)?;
            let distance = usize::from(u16::from_le_bytes([distance_bytes[0], distance_bytes[1]]));
            read += 2;
            if distance == 0 || distance > write || write + length > output.len() {
                return Err(invalid("snapshot.compression_distance"));
            }
            for _ in 0..length {
                output[write] = output[write - distance];
                write += 1;
            }
        }
    }
    Ok(write)
}

/// Encode a snapshot directly into caller-owned storage without heap allocation.
pub fn encode_snapshot(msg: &SnapshotPacket, out: &mut [u8]) -> Result<usize, ProtocolError> {
    if msg.base_tick.is_none() || msg.roster_upserts.len() < 3 {
        return encode_snapshot_raw(msg, out);
    }
    let mut raw = [0_u8; MAX_RELIABLE_MESSAGE];
    let raw_length = encode_snapshot_raw(msg, &mut raw)?;
    if let Ok(length) = compress_snapshot(&raw[..raw_length], out)
        && length < raw_length
    {
        return Ok(length);
    }
    if raw_length > out.len() {
        return Err(ProtocolError::BufferFull);
    }
    out[..raw_length].copy_from_slice(&raw[..raw_length]);
    Ok(raw_length)
}
/// Encode a snapshot directly into caller-owned storage without heap allocation.
fn encode_snapshot_raw(msg: &SnapshotPacket, out: &mut [u8]) -> Result<usize, ProtocolError> {
    validate_snapshot(msg)?;
    let capacity = out.len().min(MAX_RELIABLE_MESSAGE);
    let mut w = WireWriter::new(&mut out[..capacity]);
    w.write_u32(msg.spawn_count.get())?;
    w.write_u32(msg.server_tick)?;
    write_option_tag(&mut w, msg.base_tick.as_ref())?;
    if let Some(tick) = msg.base_tick {
        w.write_u32(tick)?;
    }
    w.write_u32(msg.acked_cmd_seq)?;
    write_local(&mut w, &msg.local_player)?;
    write_count(
        &mut w,
        msg.roster_upserts.len(),
        MAX_ROSTER,
        "snapshot.roster_upserts",
    )?;
    for value in &msg.roster_upserts {
        write_roster(&mut w, value)?;
    }
    write_count(
        &mut w,
        msg.roster_removed.len(),
        MAX_ROSTER,
        "snapshot.roster_removed",
    )?;
    for value in &msg.roster_removed {
        w.write_u8(value.as_u8())?;
    }
    write_count(&mut w, msg.movers.len(), MAX_COLLECTION, "snapshot.movers")?;
    for value in &msg.movers {
        write_mover(&mut w, value)?;
    }
    write_count(
        &mut w,
        msg.movers_removed.len(),
        MAX_COLLECTION,
        "snapshot.movers_removed",
    )?;
    for entity in &msg.movers_removed {
        w.write_u32(*entity)?;
    }
    write_count(
        &mut w,
        msg.projectiles_upserted.len(),
        MAX_COLLECTION,
        "snapshot.projectiles_upserted",
    )?;
    for value in &msg.projectiles_upserted {
        write_projectile(&mut w, value)?;
    }
    write_count(
        &mut w,
        msg.projectiles_removed.len(),
        MAX_COLLECTION,
        "snapshot.projectiles_removed",
    )?;
    for id in &msg.projectiles_removed {
        w.write_u32(*id)?;
    }
    write_visibility(&mut w, &msg.entity_visibility)?;
    write_count(
        &mut w,
        msg.dynamic_models_upserted.len(),
        MAX_COLLECTION,
        "snapshot.dynamic_models_upserted",
    )?;
    for value in &msg.dynamic_models_upserted {
        write_model(&mut w, value)?;
    }
    write_count(
        &mut w,
        msg.dynamic_models_removed.len(),
        MAX_COLLECTION,
        "snapshot.dynamic_models_removed",
    )?;
    for id in &msg.dynamic_models_removed {
        w.write_u32(*id)?;
    }
    write_option_tag(&mut w, msg.gametype_hud.as_ref())?;
    if let Some(hud) = &msg.gametype_hud {
        write_hud(&mut w, hud)?;
    }
    Ok(w.position())
}

/// Decode an owned snapshot with bounded vectors and strict field validation.
pub fn decode_snapshot(bytes: &[u8]) -> Result<SnapshotPacket, ProtocolError> {
    if bytes.starts_with(COMPRESSION_MARKER) {
        let mut raw = [0_u8; MAX_RELIABLE_MESSAGE];
        let length = decompress_snapshot(&bytes[COMPRESSION_MARKER.len()..], &mut raw)?;
        return decode_snapshot_raw(&raw[..length]);
    }
    decode_snapshot_raw(bytes)
}

fn decode_snapshot_raw(bytes: &[u8]) -> Result<SnapshotPacket, ProtocolError> {
    if bytes.len() > MAX_RELIABLE_MESSAGE {
        return Err(invalid("snapshot.length"));
    }
    let mut r = WireReader::new(bytes);
    let spawn_count =
        SpawnCount(std::num::NonZeroU32::new(r.read_u32()?).ok_or(invalid("spawn_count"))?);
    let server_tick = r.read_u32()?;
    let base_tick = if read_option_tag(&mut r, "snapshot.base_tick")? {
        Some(r.read_u32()?)
    } else {
        None
    };
    let acked_cmd_seq = r.read_u32()?;
    let local_player = read_local(&mut r)?;
    let count = read_count(&mut r, MAX_ROSTER, 9, "snapshot.roster_upserts")?;
    let mut roster_upserts = Vec::with_capacity(count);
    for _ in 0..count {
        roster_upserts.push(read_roster(&mut r)?);
    }
    let count = read_count(&mut r, MAX_ROSTER, 1, "snapshot.roster_removed")?;
    let mut roster_removed = Vec::with_capacity(count);
    for _ in 0..count {
        roster_removed.push(SlotId::new(r.read_u8()?)?);
    }
    let count = read_count(&mut r, MAX_COLLECTION, 32, "snapshot.movers")?;
    let mut movers = Vec::with_capacity(count);
    for _ in 0..count {
        movers.push(read_mover(&mut r)?);
    }
    let count = read_count(&mut r, MAX_COLLECTION, 4, "snapshot.movers_removed")?;
    let mut movers_removed = Vec::with_capacity(count);
    for _ in 0..count {
        movers_removed.push(r.read_u32()?);
    }
    let count = read_count(&mut r, MAX_COLLECTION, 37, "snapshot.projectiles_upserted")?;
    let mut projectiles_upserted = Vec::with_capacity(count);
    for _ in 0..count {
        projectiles_upserted.push(read_projectile(&mut r)?);
    }
    let count = read_count(&mut r, MAX_COLLECTION, 4, "snapshot.projectiles_removed")?;
    let mut projectiles_removed = Vec::with_capacity(count);
    for _ in 0..count {
        projectiles_removed.push(r.read_u32()?);
    }
    let entity_visibility = read_visibility(&mut r)?;
    let count = read_count(
        &mut r,
        MAX_COLLECTION,
        23,
        "snapshot.dynamic_models_upserted",
    )?;
    let mut dynamic_models_upserted = Vec::with_capacity(count);
    for _ in 0..count {
        dynamic_models_upserted.push(read_model(&mut r)?);
    }
    let count = read_count(&mut r, MAX_COLLECTION, 4, "snapshot.dynamic_models_removed")?;
    let mut dynamic_models_removed = Vec::with_capacity(count);
    for _ in 0..count {
        dynamic_models_removed.push(r.read_u32()?);
    }
    let gametype_hud = if read_option_tag(&mut r, "snapshot.gametype_hud")? {
        Some(read_hud(&mut r)?)
    } else {
        None
    };
    r.finish()?;
    let packet = SnapshotPacket {
        spawn_count,
        server_tick,
        base_tick,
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
    };
    validate_snapshot(&packet)?;
    Ok(packet)
}
#[cfg(test)]
mod tests {
    use super::*;
    use qf_math::Vec3;
    use qf_sim::combat::WeaponId;
    use qf_sim::entities::MoverPose;
    use qf_sim::movement::pmove::{PmType, PmoveState};

    fn inventory() -> Inventory {
        let mut inv = Inventory::default();
        inv.give_weapon(WeaponId::Gunblade, 0);
        inv.give_weapon(WeaponId::RocketLauncher, 9);
        inv.tick(WeaponId::Gunblade.def().switch_up_ms);
        inv
    }
    fn packet() -> SnapshotPacket {
        let mut pm = PmoveState::new(Vec3::new(1.0, 2.0, 3.0));
        pm.pm_type = PmType::Spectator;
        pm.velocity = Vec3::new(4.0, 5.0, 6.0);
        pm.flags = 0x1234;
        pm.pm_time = -17;
        pm.gravity = -850;
        pm.delta_angles = [10, -20, 30];
        pm.stats.features = 0x5678;
        pm.stats.no_user_control = -1;
        pm.stats.knockback = 2;
        pm.stats.crouch_time = 3;
        pm.stats.zoom_time = 4;
        pm.stats.dash_time = 5;
        pm.stats.wall_jump_time = 6;
        pm.stats.no_auto_attack = 7;
        pm.stats.stun = 8;
        pm.stats.max_speed = 9;
        pm.stats.jump_speed = 10;
        pm.stats.dash_speed = 11;
        pm.stats.forward_time = 12;
        pm.stats.crouch_slide_time = 13;
        pm.view_angles = Vec3::new(14.0, 15.0, 16.0);
        pm.view_height = 23.5;
        pm.mins = Vec3::new(-1.0, -2.0, -3.0);
        pm.maxs = Vec3::new(1.0, 2.0, 3.0);
        let inv = inventory();
        SnapshotPacket {
            spawn_count: SpawnCount(std::num::NonZeroU32::new(7).unwrap()),
            server_tick: 100,
            base_tick: Some(98),
            acked_cmd_seq: 42,
            local_player: LocalPlayerSnap {
                pmove: pm,
                noclip: true,
                alive: true,
                team: Team::Alpha,
                health: 99,
                armor: 40,
                can_shoot: true,
                movement_locked: false,
                is_ready: false,
                can_ready: true,
                teleport_seq: 11,
                inventory: InventoryWire::Present(inv.clone()),
            },
            roster_upserts: vec![PlayerRosterEntry {
                slot: SlotId::new(3).unwrap(),
                name: Some("delta".into()),
                is_bot: true,
                team: Team::Beta,
                alive: true,
                ready: false,
                is_carrier: true,
                teleport_seq: 12,
                pose: Some(PlayerRosterPose {
                    origin: Vec3::new(1.25, 2.5, 3.75),
                    velocity: Vec3::new(-4.0, -5.0, -6.0),
                    yaw: 123.5,
                    pitch: -45.25,
                    firing_laser: true,
                    health: 75,
                    armor: 12,
                    inventory: InventoryWire::Present(inv),
                }),
            }],
            roster_removed: vec![SlotId::new(4).unwrap()],
            movers: vec![MoverPose {
                entity: 6,
                model: 8,
                origin: Vec3::new(7.0, 8.0, 9.0),
                angles: Vec3::new(10.0, 11.0, 12.0),
            }],
            movers_removed: vec![5],
            projectiles_upserted: vec![Projectile {
                id: 21,
                owner: 3,
                weapon: WeaponId::RocketLauncher,
                origin: Vec3::new(1.0, 2.0, 3.0),
                velocity: Vec3::new(4.0, 5.0, 6.0),
                age_ms: 777,
            }],
            projectiles_removed: vec![19],
            entity_visibility: EntityVisibilityWire::FullBitset {
                lump_count: 10,
                bits: vec![0b0000_0011, 0b0000_0010],
            },
            dynamic_models_upserted: vec![DynamicModelSnap {
                id: 33,
                origin: Vec3::new(5.0, 6.0, 7.0),
                yaw_degrees: 90.5,
                model_path: "models/test.md3".into(),
                skin: Some("blue".into()),
            }],
            dynamic_models_removed: vec![34],
            gametype_hud: Some(GametypeHudWire::Bomb(BombHudWire {
                match_state: "in_progress".into(),
                round_state: "planted".into(),
                round: 4,
                clock_ms: 123_456,
                score: [2, 3],
                attacker: true,
                carrying: false,
                bomb: "dropped".into(),
                bomb_origin: Some(Vec3::new(9.0, 8.0, 7.0)),
                site: "A".into(),
                plant_site: "B".into(),
                progress: 0.625,
                winner: -1,
                can_shoot: true,
                ready: false,
                carrier_pref: true,
                spectating: false,
            })),
        }
    }
    fn bytes(value: &SnapshotPacket) -> Vec<u8> {
        let mut out = vec![0; MAX_RELIABLE_MESSAGE];
        let n = encode_snapshot(value, &mut out).unwrap();
        out.truncate(n);
        out
    }
    fn raw_bytes(value: &SnapshotPacket) -> Vec<u8> {
        let mut out = vec![0; MAX_RELIABLE_MESSAGE];
        let n = encode_snapshot_raw(value, &mut out).unwrap();
        out.truncate(n);
        out
    }
    #[test]
    fn populated_snapshot_round_trip_preserves_every_field() {
        let value = packet();
        assert_eq!(decode_snapshot(&bytes(&value)).unwrap(), value);
    }
    #[test]
    fn empty_full_snapshot_and_freeplay_hud_round_trip() {
        let mut value = packet();
        value.base_tick = None;
        value.roster_upserts.clear();
        value.roster_removed.clear();
        value.movers.clear();
        value.projectiles_upserted.clear();
        value.projectiles_removed.clear();
        value.entity_visibility = EntityVisibilityWire::FullBitset {
            lump_count: 0,
            bits: Vec::new(),
        };
        value.dynamic_models_upserted.clear();
        value.dynamic_models_removed.clear();
        value.gametype_hud = Some(GametypeHudWire::Freeplay { can_shoot: true });
        assert_eq!(decode_snapshot(&bytes(&value)).unwrap(), value);
    }
    #[test]
    fn delta_visibility_and_absent_options_round_trip() {
        let mut value = packet();
        value.base_tick = Some(98);
        value.local_player.inventory = InventoryWire::Absent;
        value.entity_visibility = EntityVisibilityWire::Delta(vec![(2, true), (5, false)]);
        value.dynamic_models_upserted[0].skin = None;
        value.gametype_hud = None;
        assert_eq!(decode_snapshot(&bytes(&value)).unwrap(), value);

        let mut wire = raw_bytes(&value);
        let needle = [1, 0, 2, 0, 2, 1, 0, 5, 0];
        let offset = wire
            .windows(needle.len())
            .position(|slice| slice == needle)
            .unwrap();
        wire[offset + 7] = 2;
        assert!(decode_snapshot(&wire).is_err());

        let mut full = packet();
        full.entity_visibility = EntityVisibilityWire::FullBitset {
            lump_count: 9,
            bits: vec![0, 1],
        };
        let mut wire = bytes(&full);
        let needle = [0, 0, 9, 0, 2, 0, 1];
        let offset = wire
            .windows(needle.len())
            .position(|slice| slice == needle)
            .unwrap();
        wire[offset + 6] = 0x81;
        assert!(decode_snapshot(&wire).is_err());
    }
    #[test]
    fn roster_inheritance_and_inventory_unchanged_are_delta_only() {
        let mut missing_name = packet();
        missing_name.base_tick = None;
        missing_name.roster_upserts[0].name = None;
        assert_eq!(
            encode_snapshot(&missing_name, &mut vec![0; 4096]),
            Err(ProtocolError::InvalidField("snapshot.roster_name"))
        );

        let mut missing_pose = packet();
        missing_pose.base_tick = None;
        missing_pose.roster_upserts[0].pose = None;
        assert!(encode_snapshot(&missing_pose, &mut vec![0; 4096]).is_ok());

        let mut full_inventory = packet();
        full_inventory.base_tick = None;
        full_inventory.local_player.inventory = InventoryWire::Unchanged;
        assert_eq!(
            encode_snapshot(&full_inventory, &mut vec![0; 4096]),
            Err(ProtocolError::InvalidField("snapshot.inventory_unchanged"))
        );

        let mut missing_in_full = packet();
        missing_in_full.base_tick = Some(99);
        missing_in_full.local_player.inventory = InventoryWire::Absent;
        missing_in_full.roster_upserts[0].name = None;
        missing_in_full.roster_upserts[0].pose = None;
        let mut full_wire = raw_bytes(&missing_in_full);
        full_wire[8] = 0;
        full_wire.drain(9..13);
        assert_eq!(
            decode_snapshot(&full_wire),
            Err(ProtocolError::InvalidField("snapshot.roster_name"))
        );

        missing_in_full.roster_upserts[0].name = Some("delta".into());
        let mut full_wire = raw_bytes(&missing_in_full);
        full_wire[8] = 0;
        full_wire.drain(9..13);
        assert!(
            decode_snapshot(&full_wire).unwrap().roster_upserts[0]
                .pose
                .is_none()
        );
        let mut delta = packet();
        delta.base_tick = Some(99);
        delta.local_player.inventory = InventoryWire::Unchanged;
        delta.roster_upserts[0].name = None;
        delta.roster_upserts[0].pose = None;
        let encoded = raw_bytes(&delta);
        assert_eq!(decode_snapshot(&encoded).unwrap(), delta);

        let mut full_wire = encoded;
        full_wire[8] = 0;
        full_wire.drain(9..13);
        assert_eq!(
            decode_snapshot(&full_wire),
            Err(ProtocolError::InvalidField("snapshot.inventory_unchanged"))
        );

        let mut delta_pose_inventory = packet();
        delta_pose_inventory.base_tick = Some(99);
        delta_pose_inventory.local_player.inventory = InventoryWire::Absent;
        delta_pose_inventory.roster_upserts[0]
            .pose
            .as_mut()
            .unwrap()
            .inventory = InventoryWire::Unchanged;
        let mut full_wire = raw_bytes(&delta_pose_inventory);
        assert_eq!(decode_snapshot(&full_wire).unwrap(), delta_pose_inventory);
        full_wire[8] = 0;
        full_wire.drain(9..13);
        assert_eq!(
            decode_snapshot(&full_wire),
            Err(ProtocolError::InvalidField("snapshot.inventory_unchanged"))
        );

        delta_pose_inventory.base_tick = None;
        assert_eq!(
            encode_snapshot(&delta_pose_inventory, &mut vec![0; 4096]),
            Err(ProtocolError::InvalidField("snapshot.inventory_unchanged"))
        );
    }
    #[test]
    fn full_snapshot_with_delta_visibility_is_rejected_by_both_codecs() {
        let mut value = packet();
        value.base_tick = None;
        value.entity_visibility = EntityVisibilityWire::Delta(vec![(2, true)]);
        assert!(matches!(
            encode_snapshot(&value, &mut vec![0; 4096]),
            Err(ProtocolError::InvalidField("snapshot.full_visibility"))
        ));

        value.base_tick = Some(98);
        let mut wire = raw_bytes(&value);
        assert_eq!(
            wire[8], 1,
            "base_tick option tag should follow two u32 fields"
        );
        wire[8] = 0;
        wire.drain(9..13);
        assert!(matches!(
            decode_snapshot(&wire),
            Err(ProtocolError::InvalidField("snapshot.full_visibility"))
        ));
    }
    #[test]
    fn truncation_trailing_invalid_padding_and_duplicate_sections_fail() {
        let encoded = bytes(&packet());
        for end in 0..encoded.len() {
            assert!(decode_snapshot(&encoded[..end]).is_err());
        }
        let mut trailing = encoded.clone();
        trailing.push(0);
        assert!(decode_snapshot(&trailing).is_err());
        let mut bad = packet();
        bad.entity_visibility = EntityVisibilityWire::FullBitset {
            lump_count: 9,
            bits: vec![0, 0x80],
        };
        assert!(encode_snapshot(&bad, &mut vec![0; 4096]).is_err());
        let mut bad = packet();
        bad.entity_visibility = EntityVisibilityWire::Delta(vec![(2, true), (2, false)]);
        assert!(encode_snapshot(&bad, &mut vec![0; 4096]).is_err());
        let mut bad = packet();
        bad.roster_removed[0] = bad.roster_upserts[0].slot;
        assert!(encode_snapshot(&bad, &mut vec![0; 4096]).is_err());
        let mut bad = packet();
        bad.projectiles_removed[0] = bad.projectiles_upserted[0].id;
        assert!(encode_snapshot(&bad, &mut vec![0; 4096]).is_err());
    }
    #[test]
    fn invalid_float_inventory_and_short_output_fail() {
        let mut bad = packet();
        bad.roster_upserts[0].pose.as_mut().unwrap().yaw = f32::NAN;
        assert!(matches!(
            encode_snapshot(&bad, &mut vec![0; 4096]),
            Err(ProtocolError::InvalidField("roster.yaw"))
        ));
        let mut bad = packet();
        bad.local_player.pmove.view_height = f32::INFINITY;
        assert!(encode_snapshot(&bad, &mut vec![0; 4096]).is_err());
        let encoded = bytes(&packet());
        let needle = 123.5_f32.to_bits().to_be_bytes();
        let offset = encoded.windows(4).position(|w| w == needle).unwrap();
        let mut bad_wire = encoded;
        bad_wire[offset..offset + 4].copy_from_slice(&f32::NAN.to_bits().to_be_bytes());
        assert!(decode_snapshot(&bad_wire).is_err());
        assert_eq!(
            encode_snapshot(&packet(), &mut [0; 8]),
            Err(ProtocolError::BufferFull)
        );
    }
    #[test]
    fn fragments_and_datagrams_enforce_bounds() {
        let first = SnapshotFragment {
            server_tick: 9,
            fragment_index: 0,
            fragment_count: 2,
            data: vec![1; MAX_FRAGMENT_DATA],
        };
        assert!(first.validate().is_ok());
        let bad = SnapshotFragment {
            data: vec![1],
            ..first.clone()
        };
        assert!(bad.validate().is_err());
        let last = SnapshotFragment {
            fragment_index: 1,
            data: vec![1],
            ..first
        };
        assert!(last.validate().is_ok());
        assert!(SnapshotDatagrams::try_new(Vec::new()).is_err());
        let d = BoundedDatagram::from_slice(&[0; crate::types::HEADER_LEN]).unwrap();
        assert!(SnapshotDatagrams::try_new(vec![d]).is_ok());
    }
}
