use std::num::NonZeroU32;

use qf_math::Vec3;
use qf_sim::combat::{PickupEvent, WeaponEvent, WeaponId};
use qf_sim::entities::TriggerEvent;
use qf_sim::movement::pmove::{PmEvent, PredictedEvent};
use qf_sim::sound::SoundEvent;

use crate::codec::{WireReader, WireWriter};
use crate::sim_codec;
use crate::types::{
    MAX_RELIABLE_EVENT_BATCH_BYTES, MAX_RELIABLE_EVENTS_PER_TICK, MAX_RELIABLE_MESSAGE,
    ProtocolError, ReliableClass, SlotId, SpawnCount,
};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum TeamChoiceWire {
    Alpha,
    Beta,
    AnyTeam,
    Spectator,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum GametypeWire {
    Bomb,
    Freeplay,
    Custom(String),
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct ServerFlags {
    pub pure: bool,
    pub cheats: bool,
    pub instagib: bool,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct PakDescriptor {
    pub pak_name: String,
    pub size_bytes: u64,
    pub sha256: [u8; 32],
    pub required: bool,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct OptionChoice {
    pub value: String,
    pub label: String,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum OptionKind {
    Toggle,
    SingleSelect,
    MultiSelect { count: u8 },
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct GametypeOptionDef {
    pub id: String,
    pub label: String,
    pub command: String,
    pub kind: OptionKind,
    pub choices: Vec<OptionChoice>,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum PrintKind {
    Info,
    Warning,
    Chat,
    CommandError,
}

#[derive(Clone, Debug, PartialEq)]
pub enum NetGameEvent {
    Weapon(WeaponEvent),
    Trigger(TriggerEvent),
    Pickup {
        event: PickupEvent,
        origin: Vec3,
    },
    Sound(SoundEvent),
    Explosion {
        origin: Vec3,
    },
    KillFeed {
        attacker: Option<SlotId>,
        victim: SlotId,
        weapon: WeaponId,
    },
    Announcement {
        text: String,
    },
    /// A player movement event with an explicitly authorized world-space actor origin.
    Pmove {
        actor: SlotId,
        kind: PredictedEvent,
        origin: Vec3,
    },
    /// Actual applied damage, delivered only on the victim's feedback channel.
    VictimDamage {
        victim: SlotId,
        applied_damage: f32,
    },
    /// Actual applied damage confirmation, delivered only on the attacker's channel.
    HitConfirm {
        attacker: SlotId,
        victim: SlotId,
        applied_damage: f32,
    },
}

impl NetGameEvent {
    /// Builds a movement event. The caller must only supply an origin authorized for its recipient.
    pub fn attributed_pmove(actor: SlotId, kind: PredictedEvent, origin: Vec3) -> Self {
        Self::Pmove {
            actor,
            kind,
            origin,
        }
    }

    /// Builds a movement event only when this recipient may observe the actor pose.
    pub fn attributed_pmove_for_recipient(
        actor: SlotId,
        kind: PredictedEvent,
        origin: Vec3,
        actor_pose_is_authorized: bool,
    ) -> Option<Self> {
        actor_pose_is_authorized.then(|| Self::attributed_pmove(actor, kind, origin))
    }

    /// Includes a spatial trigger only for recipients authorized to observe its attributed actor.
    /// Unknown actors are omitted rather than assigned to a listener or another player.
    pub fn trigger_for_recipient(
        event: TriggerEvent,
        actor_pose_is_authorized: bool,
    ) -> Option<Self> {
        let spatial_actor = match &event {
            TriggerEvent::JumpPad { actor, .. } | TriggerEvent::Teleport { actor, .. } => {
                Some(*actor)
            }
            _ => None,
        };
        match spatial_actor {
            None => Some(Self::Trigger(event)),
            Some(Some(_)) if actor_pose_is_authorized => Some(Self::Trigger(event)),
            Some(_) => None,
        }
    }

    /// Builds victim-only feedback from damage actually applied by authority, never requested damage.
    pub fn victim_damage_feedback(
        victim: SlotId,
        applied_damage: f32,
    ) -> Result<Self, ProtocolError> {
        validate_applied_damage(applied_damage)?;
        Ok(Self::VictimDamage {
            victim,
            applied_damage,
        })
    }

    /// Builds attacker-only confirmation from the amount actually applied by authority.
    pub fn hit_confirmation(
        attacker: SlotId,
        victim: SlotId,
        applied_damage: f32,
    ) -> Result<Self, ProtocolError> {
        validate_applied_damage(applied_damage)?;
        Ok(Self::HitConfirm {
            attacker,
            victim,
            applied_damage,
        })
    }

    /// Creates victim feedback only for the victim's own reliable channel.
    pub fn victim_damage_for_recipient(
        recipient: SlotId,
        victim: SlotId,
        applied_damage: f32,
    ) -> Result<Option<Self>, ProtocolError> {
        validate_applied_damage(applied_damage)?;
        Ok((recipient == victim).then_some(Self::VictimDamage {
            victim,
            applied_damage,
        }))
    }

    /// Creates hit confirmation only for the attacker's reliable channel.
    pub fn hit_confirmation_for_recipient(
        recipient: SlotId,
        attacker: SlotId,
        victim: SlotId,
        applied_damage: f32,
    ) -> Result<Option<Self>, ProtocolError> {
        validate_applied_damage(applied_damage)?;
        Ok((recipient == attacker).then_some(Self::HitConfirm {
            attacker,
            victim,
            applied_damage,
        }))
    }

    /// Conservative admission class: only presentation events are cosmetic; unknown/stateful event types remain critical.
    pub fn reliability_class(&self) -> ReliableClass {
        match self {
            Self::Pmove { .. } | Self::Explosion { .. } => ReliableClass::Cosmetic,
            Self::Sound(SoundEvent::Play { .. }) => ReliableClass::Cosmetic,
            Self::Sound(SoundEvent::LoopStart { .. } | SoundEvent::LoopStop { .. }) => {
                ReliableClass::Critical
            }
            Self::Weapon(
                WeaponEvent::Fired { .. }
                | WeaponEvent::Tracer { .. }
                | WeaponEvent::Projectile { .. }
                | WeaponEvent::Impact { .. },
            ) => ReliableClass::Cosmetic,
            Self::Trigger(_)
            | Self::Pickup { .. }
            | Self::KillFeed { .. }
            | Self::Announcement { .. }
            | Self::VictimDamage { .. }
            | Self::HitConfirm { .. }
            | Self::Weapon(WeaponEvent::Damage { .. }) => ReliableClass::Critical,
        }
    }
}

fn validate_applied_damage(value: f32) -> Result<(), ProtocolError> {
    if value.is_finite() && value > 0.0 {
        Ok(())
    } else {
        Err(invalid("damage_feedback.applied_damage"))
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum C2SReliable {
    Begin { spawn_count: SpawnCount },
    UpdateUserInfo { changed: Vec<(String, String)> },
    JoinTeam(TeamChoiceWire),
    ToggleReady,
    SetOption { command: String, args: String },
    GameCommand { name: String, args: String },
    RequestFullSnapshot,
}

#[derive(Clone, Debug, PartialEq)]
pub enum S2CReliable {
    ServerData {
        spawn_count: SpawnCount,
        gametype: GametypeWire,
        flags: ServerFlags,
        map_name: String,
        map_entry: String,
        map_sha256: [u8; 32],
        content_manifest: Vec<PakDescriptor>,
        content_http_url: Option<String>,
        server_info: Vec<(String, String)>,
        max_clients: u8,
        local_slot: SlotId,
        options_schema: Vec<GametypeOptionDef>,
    },
    ServerInfoUpdate {
        changed: Vec<(String, String)>,
    },
    OptionsStatus {
        values: Vec<(String, String)>,
    },
    ServerPrint {
        kind: PrintKind,
        text: String,
    },
    Events {
        server_tick: u32,
        events: Vec<NetGameEvent>,
    },
}

fn invalid(field: &'static str) -> ProtocolError {
    ProtocolError::InvalidField(field)
}

fn count_u16(len: usize) -> Result<u16, ProtocolError> {
    if len > 1024 {
        return Err(invalid("collection_length"));
    }
    u16::try_from(len).map_err(|_| invalid("collection_length"))
}

fn read_count(r: &mut WireReader<'_>, min_item_len: usize) -> Result<usize, ProtocolError> {
    let count = usize::from(r.read_u16()?);
    if count > 1024 || (min_item_len != 0 && count > r.remaining() / min_item_len) {
        return Err(invalid("collection_length"));
    }
    Ok(count)
}

fn write_pairs(w: &mut WireWriter<'_>, pairs: &[(String, String)]) -> Result<(), ProtocolError> {
    w.write_u16(count_u16(pairs.len())?)?;
    for (key, value) in pairs {
        w.write_str(key)?;
        w.write_str(value)?;
    }
    Ok(())
}

fn read_pairs(r: &mut WireReader<'_>) -> Result<Vec<(String, String)>, ProtocolError> {
    let count = read_count(r, 4)?;
    let mut pairs = Vec::with_capacity(count);
    for _ in 0..count {
        pairs.push((r.read_str()?.to_owned(), r.read_str()?.to_owned()));
    }
    Ok(pairs)
}

fn write_option_string(
    w: &mut WireWriter<'_>,
    value: &Option<String>,
) -> Result<(), ProtocolError> {
    match value {
        None => w.write_u8(0),
        Some(value) => {
            w.write_u8(1)?;
            w.write_str(value)
        }
    }
}

fn read_option_string(r: &mut WireReader<'_>) -> Result<Option<String>, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(None),
        1 => Ok(Some(r.read_str()?.to_owned())),
        _ => Err(invalid("option_string")),
    }
}

fn write_team_choice(w: &mut WireWriter<'_>, team: TeamChoiceWire) -> Result<(), ProtocolError> {
    w.write_u8(match team {
        TeamChoiceWire::Alpha => 0,
        TeamChoiceWire::Beta => 1,
        TeamChoiceWire::AnyTeam => 2,
        TeamChoiceWire::Spectator => 3,
    })
}

fn read_team_choice(r: &mut WireReader<'_>) -> Result<TeamChoiceWire, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(TeamChoiceWire::Alpha),
        1 => Ok(TeamChoiceWire::Beta),
        2 => Ok(TeamChoiceWire::AnyTeam),
        3 => Ok(TeamChoiceWire::Spectator),
        _ => Err(invalid("team_choice")),
    }
}

fn write_gametype(w: &mut WireWriter<'_>, gametype: &GametypeWire) -> Result<(), ProtocolError> {
    match gametype {
        GametypeWire::Bomb => w.write_u8(0),
        GametypeWire::Freeplay => w.write_u8(1),
        GametypeWire::Custom(name) => {
            w.write_u8(2)?;
            w.write_str(name)
        }
    }
}

fn read_gametype(r: &mut WireReader<'_>) -> Result<GametypeWire, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(GametypeWire::Bomb),
        1 => Ok(GametypeWire::Freeplay),
        2 => Ok(GametypeWire::Custom(r.read_str()?.to_owned())),
        _ => Err(invalid("gametype")),
    }
}

fn validate_pak_name(name: &str) -> Result<(), ProtocolError> {
    if name.is_empty()
        || name.contains('/')
        || name.contains('\\')
        || name.contains("..")
        || name.chars().any(|character| character.is_ascii_control())
        || !name.to_ascii_lowercase().ends_with(".pk3")
    {
        return Err(invalid("pak_name"));
    }
    Ok(())
}

fn write_pak(w: &mut WireWriter<'_>, pak: &PakDescriptor) -> Result<(), ProtocolError> {
    validate_pak_name(&pak.pak_name)?;
    w.write_str(&pak.pak_name)?;
    w.write_u64(pak.size_bytes)?;
    w.write_bytes(&pak.sha256)?;
    w.write_bool(pak.required)
}

fn read_pak(r: &mut WireReader<'_>) -> Result<PakDescriptor, ProtocolError> {
    let pak_name = r.read_str()?.to_owned();
    validate_pak_name(&pak_name)?;
    let size_bytes = r.read_u64()?;
    let sha256 = r
        .read_bytes(32)?
        .try_into()
        .map_err(|_| ProtocolError::Truncated)?;
    let required = r.read_bool()?;
    Ok(PakDescriptor {
        pak_name,
        size_bytes,
        sha256,
        required,
    })
}

fn write_option_kind(w: &mut WireWriter<'_>, kind: OptionKind) -> Result<(), ProtocolError> {
    match kind {
        OptionKind::Toggle => w.write_u8(0),
        OptionKind::SingleSelect => w.write_u8(1),
        OptionKind::MultiSelect { count } => {
            w.write_u8(2)?;
            w.write_u8(count)
        }
    }
}

fn read_option_kind(r: &mut WireReader<'_>) -> Result<OptionKind, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(OptionKind::Toggle),
        1 => Ok(OptionKind::SingleSelect),
        2 => Ok(OptionKind::MultiSelect {
            count: r.read_u8()?,
        }),
        _ => Err(invalid("option_kind")),
    }
}

fn write_option_choice(w: &mut WireWriter<'_>, choice: &OptionChoice) -> Result<(), ProtocolError> {
    w.write_str(&choice.value)?;
    w.write_str(&choice.label)
}

fn read_option_choice(r: &mut WireReader<'_>) -> Result<OptionChoice, ProtocolError> {
    Ok(OptionChoice {
        value: r.read_str()?.to_owned(),
        label: r.read_str()?.to_owned(),
    })
}

fn write_option_def(
    w: &mut WireWriter<'_>,
    option: &GametypeOptionDef,
) -> Result<(), ProtocolError> {
    w.write_str(&option.id)?;
    w.write_str(&option.label)?;
    w.write_str(&option.command)?;
    write_option_kind(w, option.kind)?;
    w.write_u16(count_u16(option.choices.len())?)?;
    for choice in &option.choices {
        write_option_choice(w, choice)?;
    }
    Ok(())
}

fn read_option_def(r: &mut WireReader<'_>) -> Result<GametypeOptionDef, ProtocolError> {
    let id = r.read_str()?.to_owned();
    let label = r.read_str()?.to_owned();
    let command = r.read_str()?.to_owned();
    let kind = read_option_kind(r)?;
    let choice_count = read_count(r, 4)?;
    let mut choices = Vec::with_capacity(choice_count);
    for _ in 0..choice_count {
        choices.push(read_option_choice(r)?);
    }
    Ok(GametypeOptionDef {
        id,
        label,
        command,
        kind,
        choices,
    })
}

fn write_print_kind(w: &mut WireWriter<'_>, kind: PrintKind) -> Result<(), ProtocolError> {
    w.write_u8(match kind {
        PrintKind::Info => 0,
        PrintKind::Warning => 1,
        PrintKind::Chat => 2,
        PrintKind::CommandError => 3,
    })
}

fn read_print_kind(r: &mut WireReader<'_>) -> Result<PrintKind, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(PrintKind::Info),
        1 => Ok(PrintKind::Warning),
        2 => Ok(PrintKind::Chat),
        3 => Ok(PrintKind::CommandError),
        _ => Err(invalid("print_kind")),
    }
}

fn write_net_event(w: &mut WireWriter<'_>, event: &NetGameEvent) -> Result<(), ProtocolError> {
    match event {
        NetGameEvent::Weapon(event) => {
            w.write_u8(0)?;
            sim_codec::write_weapon_event(w, event)
        }
        NetGameEvent::Trigger(event) => {
            w.write_u8(1)?;
            sim_codec::write_trigger_event(w, event)
        }
        NetGameEvent::Pickup { event, origin } => {
            w.write_u8(2)?;
            sim_codec::write_pickup_event(w, event)?;
            sim_codec::write_vec3(w, origin)
        }
        NetGameEvent::Sound(event) => {
            w.write_u8(3)?;
            sim_codec::write_sound_event(w, event)
        }
        NetGameEvent::Explosion { origin } => {
            w.write_u8(4)?;
            sim_codec::write_vec3(w, origin)
        }
        NetGameEvent::KillFeed {
            attacker,
            victim,
            weapon,
        } => {
            w.write_u8(5)?;
            match attacker {
                None => w.write_u8(0)?,
                Some(slot) => {
                    w.write_u8(1)?;
                    w.write_u8(slot.as_u8())?;
                }
            }
            w.write_u8(victim.as_u8())?;
            sim_codec::write_weapon_id(w, weapon)
        }
        NetGameEvent::Announcement { text } => {
            w.write_u8(6)?;
            w.write_str(text)
        }
        NetGameEvent::Pmove {
            actor,
            kind,
            origin,
        } => {
            w.write_u8(7)?;
            w.write_u8(actor.as_u8())?;
            w.write_u8(kind.event as u8)?;
            w.write_i32(kind.parameter)?;
            sim_codec::write_vec3(w, origin)
        }
        NetGameEvent::VictimDamage {
            victim,
            applied_damage,
        } => {
            validate_applied_damage(*applied_damage)?;
            w.write_u8(8)?;
            w.write_u8(victim.as_u8())?;
            w.write_f32(*applied_damage, "damage_feedback.applied_damage")
        }
        NetGameEvent::HitConfirm {
            attacker,
            victim,
            applied_damage,
        } => {
            validate_applied_damage(*applied_damage)?;
            w.write_u8(9)?;
            w.write_u8(attacker.as_u8())?;
            w.write_u8(victim.as_u8())?;
            w.write_f32(*applied_damage, "damage_feedback.applied_damage")
        }
    }
}

fn read_net_event(r: &mut WireReader<'_>) -> Result<NetGameEvent, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(NetGameEvent::Weapon(sim_codec::read_weapon_event(r)?)),
        1 => Ok(NetGameEvent::Trigger(sim_codec::read_trigger_event(r)?)),
        2 => Ok(NetGameEvent::Pickup {
            event: sim_codec::read_pickup_event(r)?,
            origin: sim_codec::read_vec3(r)?,
        }),
        3 => Ok(NetGameEvent::Sound(sim_codec::read_sound_event(r)?)),
        4 => Ok(NetGameEvent::Explosion {
            origin: sim_codec::read_vec3(r)?,
        }),
        5 => {
            let attacker = match r.read_u8()? {
                0 => None,
                1 => Some(SlotId::new(r.read_u8()?)?),
                _ => return Err(invalid("attacker")),
            };
            let victim = SlotId::new(r.read_u8()?)?;
            let weapon = sim_codec::read_weapon_id(r)?;
            Ok(NetGameEvent::KillFeed {
                attacker,
                victim,
                weapon,
            })
        }
        6 => Ok(NetGameEvent::Announcement {
            text: r.read_str()?.to_owned(),
        }),
        7 => Ok(NetGameEvent::Pmove {
            actor: SlotId::new(r.read_u8()?)?,
            kind: PredictedEvent {
                event: match r.read_u8()? {
                    9 => PmEvent::Dash,
                    10 => PmEvent::WallJump,
                    11 => PmEvent::WallJumpFailed,
                    12 => PmEvent::DoubleJump,
                    13 => PmEvent::Jump,
                    14 => PmEvent::JumpPad,
                    15 => PmEvent::Fall,
                    _ => return Err(invalid("pmove.event")),
                },
                parameter: r.read_i32()?,
            },
            origin: sim_codec::read_vec3(r)?,
        }),
        8 => {
            let victim = SlotId::new(r.read_u8()?)?;
            let applied_damage = r.read_f32("damage_feedback.applied_damage")?;
            validate_applied_damage(applied_damage)?;
            Ok(NetGameEvent::VictimDamage {
                victim,
                applied_damage,
            })
        }
        9 => {
            let attacker = SlotId::new(r.read_u8()?)?;
            let victim = SlotId::new(r.read_u8()?)?;
            let applied_damage = r.read_f32("damage_feedback.applied_damage")?;
            validate_applied_damage(applied_damage)?;
            Ok(NetGameEvent::HitConfirm {
                attacker,
                victim,
                applied_damage,
            })
        }
        _ => Err(invalid("net_game_event")),
    }
}

/// Packs one server tick into class-homogeneous, single-chunk reliable event messages.
/// Event order and tick identity are preserved. No event is silently omitted: oversized or
/// excessive input returns an error, and callers must separately handle admission backpressure.
pub fn split_events_for_reliable(
    server_tick: u32,
    events: Vec<NetGameEvent>,
) -> Result<Vec<S2CReliable>, ProtocolError> {
    if events.len() > MAX_RELIABLE_EVENTS_PER_TICK {
        return Err(invalid("events.count"));
    }

    let mut scratch = vec![0_u8; MAX_RELIABLE_MESSAGE];
    let mut batches = Vec::new();
    let mut current = Vec::new();
    let mut current_size = 7_usize;
    let mut current_class = None;

    for event in events {
        let event_class = event.reliability_class();
        let event_size = {
            let mut writer = WireWriter::new(&mut scratch);
            write_net_event(&mut writer, &event)?;
            writer.position()
        };
        if event_size + 7 > MAX_RELIABLE_EVENT_BATCH_BYTES {
            return Err(invalid("events.event_too_large"));
        }
        if !current.is_empty()
            && (current_class != Some(event_class)
                || current_size + event_size > MAX_RELIABLE_EVENT_BATCH_BYTES)
        {
            batches.push(S2CReliable::Events {
                server_tick,
                events: std::mem::take(&mut current),
            });
            current_size = 7;
        }
        current_size += event_size;
        current_class = Some(event_class);
        current.push(event);
    }
    if !current.is_empty() {
        batches.push(S2CReliable::Events {
            server_tick,
            events: current,
        });
    }
    Ok(batches)
}

impl S2CReliable {
    /// Conservative queue class for this message; mixed event batches are critical.
    pub fn reliability_class(&self) -> ReliableClass {
        match self {
            Self::Events { events, .. }
                if !events.is_empty()
                    && events
                        .iter()
                        .all(|event| event.reliability_class() == ReliableClass::Cosmetic) =>
            {
                ReliableClass::Cosmetic
            }
            _ => ReliableClass::Critical,
        }
    }
}

fn write_c2s_inner(w: &mut WireWriter<'_>, msg: &C2SReliable) -> Result<(), ProtocolError> {
    match msg {
        C2SReliable::Begin { spawn_count } => {
            w.write_u8(0)?;
            w.write_u32(spawn_count.get())
        }
        C2SReliable::UpdateUserInfo { changed } => {
            w.write_u8(1)?;
            write_pairs(w, changed)
        }
        C2SReliable::JoinTeam(team) => {
            w.write_u8(2)?;
            write_team_choice(w, *team)
        }
        C2SReliable::ToggleReady => w.write_u8(3),
        C2SReliable::SetOption { command, args } => {
            w.write_u8(4)?;
            w.write_str(command)?;
            w.write_str(args)
        }
        C2SReliable::GameCommand { name, args } => {
            w.write_u8(5)?;
            w.write_str(name)?;
            w.write_str(args)
        }
        C2SReliable::RequestFullSnapshot => w.write_u8(6),
    }
}

fn read_c2s_inner(r: &mut WireReader<'_>) -> Result<C2SReliable, ProtocolError> {
    match r.read_u8()? {
        0 => {
            let count = NonZeroU32::new(r.read_u32()?).ok_or_else(|| invalid("spawn_count"))?;
            Ok(C2SReliable::Begin {
                spawn_count: SpawnCount(count),
            })
        }
        1 => Ok(C2SReliable::UpdateUserInfo {
            changed: read_pairs(r)?,
        }),
        2 => Ok(C2SReliable::JoinTeam(read_team_choice(r)?)),
        3 => Ok(C2SReliable::ToggleReady),
        4 => Ok(C2SReliable::SetOption {
            command: r.read_str()?.to_owned(),
            args: r.read_str()?.to_owned(),
        }),
        5 => Ok(C2SReliable::GameCommand {
            name: r.read_str()?.to_owned(),
            args: r.read_str()?.to_owned(),
        }),
        6 => Ok(C2SReliable::RequestFullSnapshot),
        _ => Err(invalid("c2s_tag")),
    }
}

fn write_s2c_inner(w: &mut WireWriter<'_>, msg: &S2CReliable) -> Result<(), ProtocolError> {
    match msg {
        S2CReliable::ServerData {
            spawn_count,
            gametype,
            flags,
            map_name,
            map_entry,
            map_sha256,
            content_manifest,
            content_http_url,
            server_info,
            max_clients,
            local_slot,
            options_schema,
        } => {
            if !(1..=64).contains(max_clients) || local_slot.as_u8() >= *max_clients {
                return Err(invalid("server_clients"));
            }
            w.write_u8(0)?;
            w.write_u32(spawn_count.get())?;
            write_gametype(w, gametype)?;
            w.write_bool(flags.pure)?;
            w.write_bool(flags.cheats)?;
            w.write_bool(flags.instagib)?;
            w.write_str(map_name)?;
            w.write_str(map_entry)?;
            w.write_bytes(map_sha256)?;

            w.write_u16(count_u16(content_manifest.len())?)?;
            for pak in content_manifest {
                write_pak(w, pak)?;
            }
            write_option_string(w, content_http_url)?;
            write_pairs(w, server_info)?;
            w.write_u8(*max_clients)?;
            w.write_u8(local_slot.as_u8())?;
            w.write_u16(count_u16(options_schema.len())?)?;
            for option in options_schema {
                write_option_def(w, option)?;
            }
            Ok(())
        }
        S2CReliable::ServerInfoUpdate { changed } => {
            w.write_u8(1)?;
            write_pairs(w, changed)
        }
        S2CReliable::OptionsStatus { values } => {
            w.write_u8(2)?;
            write_pairs(w, values)
        }
        S2CReliable::ServerPrint { kind, text } => {
            w.write_u8(3)?;
            write_print_kind(w, *kind)?;
            w.write_str(text)
        }
        S2CReliable::Events {
            server_tick,
            events,
        } => {
            w.write_u8(4)?;
            w.write_u32(*server_tick)?;
            w.write_u16(count_u16(events.len())?)?;
            for event in events {
                write_net_event(w, event)?;
            }
            Ok(())
        }
    }
}

fn read_s2c_inner(r: &mut WireReader<'_>) -> Result<S2CReliable, ProtocolError> {
    match r.read_u8()? {
        0 => {
            let spawn_count =
                SpawnCount(NonZeroU32::new(r.read_u32()?).ok_or_else(|| invalid("spawn_count"))?);
            let gametype = read_gametype(r)?;
            let flags = ServerFlags {
                pure: r.read_bool()?,
                cheats: r.read_bool()?,
                instagib: r.read_bool()?,
            };
            let map_name = r.read_str()?.to_owned();
            let map_entry = r.read_str()?.to_owned();
            let map_sha256 = r
                .read_bytes(32)?
                .try_into()
                .map_err(|_| ProtocolError::Truncated)?;
            let pak_count = read_count(r, 44)?;
            let mut content_manifest = Vec::with_capacity(pak_count);
            for _ in 0..pak_count {
                content_manifest.push(read_pak(r)?);
            }
            let content_http_url = read_option_string(r)?;
            let server_info = read_pairs(r)?;
            let max_clients = r.read_u8()?;
            let local_slot = SlotId::new(r.read_u8()?)?;
            if !(1..=64).contains(&max_clients) || local_slot.as_u8() >= max_clients {
                return Err(invalid("server_clients"));
            }
            let option_count = read_count(r, 9)?;
            let mut options_schema = Vec::with_capacity(option_count);
            for _ in 0..option_count {
                options_schema.push(read_option_def(r)?);
            }
            Ok(S2CReliable::ServerData {
                spawn_count,
                gametype,
                flags,
                map_name,
                map_entry,
                map_sha256,
                content_manifest,
                content_http_url,
                server_info,
                max_clients,
                local_slot,
                options_schema,
            })
        }
        1 => Ok(S2CReliable::ServerInfoUpdate {
            changed: read_pairs(r)?,
        }),
        2 => Ok(S2CReliable::OptionsStatus {
            values: read_pairs(r)?,
        }),
        3 => Ok(S2CReliable::ServerPrint {
            kind: read_print_kind(r)?,
            text: r.read_str()?.to_owned(),
        }),
        4 => {
            let server_tick = r.read_u32()?;
            let count = read_count(r, 1)?;
            let mut events = Vec::with_capacity(count);
            for _ in 0..count {
                events.push(read_net_event(r)?);
            }
            Ok(S2CReliable::Events {
                server_tick,
                events,
            })
        }
        _ => Err(invalid("s2c_tag")),
    }
}

fn with_writer<F>(out: &mut [u8], encode: F) -> Result<usize, ProtocolError>
where
    F: FnOnce(&mut WireWriter<'_>) -> Result<(), ProtocolError>,
{
    let capacity = out.len().min(MAX_RELIABLE_MESSAGE);
    let mut writer = WireWriter::new(&mut out[..capacity]);
    encode(&mut writer)?;
    let len = writer.position();
    if len > MAX_RELIABLE_MESSAGE {
        return Err(invalid("message_length"));
    }
    Ok(len)
}

fn check_input_len(bytes: &[u8]) -> Result<(), ProtocolError> {
    if bytes.len() > MAX_RELIABLE_MESSAGE {
        Err(invalid("message_length"))
    } else {
        Ok(())
    }
}

pub fn encode_c2s(msg: &C2SReliable, out: &mut [u8]) -> Result<usize, ProtocolError> {
    with_writer(out, |writer| write_c2s_inner(writer, msg))
}

pub fn decode_c2s(bytes: &[u8]) -> Result<C2SReliable, ProtocolError> {
    check_input_len(bytes)?;
    let mut reader = WireReader::new(bytes);
    let msg = read_c2s_inner(&mut reader)?;
    reader.finish()?;
    Ok(msg)
}

pub fn encode_s2c(msg: &S2CReliable, out: &mut [u8]) -> Result<usize, ProtocolError> {
    with_writer(out, |writer| write_s2c_inner(writer, msg))
}

pub fn decode_s2c(bytes: &[u8]) -> Result<S2CReliable, ProtocolError> {
    check_input_len(bytes)?;
    let mut reader = WireReader::new(bytes);
    let msg = read_s2c_inner(&mut reader)?;
    reader.finish()?;
    Ok(msg)
}

#[cfg(test)]
mod tests {
    use super::*;
    use qf_sim::combat::items::ItemId;

    fn spawn() -> SpawnCount {
        SpawnCount(NonZeroU32::new(1).unwrap())
    }
    fn slot(value: u8) -> SlotId {
        SlotId::new(value).unwrap()
    }
    fn vec3(x: f32, y: f32, z: f32) -> Vec3 {
        Vec3 { x, y, z }
    }

    fn check_c2s(msg: C2SReliable, expected_tag: u8) {
        let mut bytes = vec![0_u8; 8192];
        let len = encode_c2s(&msg, &mut bytes).unwrap();
        assert_eq!(bytes[0], expected_tag);
        assert_eq!(decode_c2s(&bytes[..len]).unwrap(), msg);
    }

    fn check_s2c(msg: S2CReliable, expected_tag: u8) {
        let mut bytes = vec![0_u8; 8192];
        let len = encode_s2c(&msg, &mut bytes).unwrap();
        assert_eq!(bytes[0], expected_tag);
        assert_eq!(decode_s2c(&bytes[..len]).unwrap(), msg);
    }

    #[test]
    fn every_client_reliable_variant_uses_declaration_order_tags() {
        check_c2s(
            C2SReliable::Begin {
                spawn_count: spawn(),
            },
            0,
        );
        check_c2s(
            C2SReliable::UpdateUserInfo {
                changed: vec![("name".into(), "a".into())],
            },
            1,
        );
        for (tag, team) in [
            TeamChoiceWire::Alpha,
            TeamChoiceWire::Beta,
            TeamChoiceWire::AnyTeam,
            TeamChoiceWire::Spectator,
        ]
        .into_iter()
        .enumerate()
        {
            let mut bytes = [0_u8; 8];
            let len = encode_c2s(&C2SReliable::JoinTeam(team), &mut bytes).unwrap();
            assert_eq!(bytes[0], 2);
            assert_eq!(bytes[1], tag as u8);
            assert_eq!(
                decode_c2s(&bytes[..len]).unwrap(),
                C2SReliable::JoinTeam(team)
            );
        }
        check_c2s(C2SReliable::ToggleReady, 3);
        check_c2s(
            C2SReliable::SetOption {
                command: "mode".into(),
                args: "fast".into(),
            },
            4,
        );
        check_c2s(
            C2SReliable::GameCommand {
                name: "say".into(),
                args: "hi".into(),
            },
            5,
        );
        check_c2s(C2SReliable::RequestFullSnapshot, 6);
    }

    #[test]
    fn every_server_reliable_variant_and_nested_wire_type_roundtrips() {
        let mut sha = [0_u8; 32];
        sha[0] = 0xaa;
        check_s2c(
            S2CReliable::ServerData {
                spawn_count: spawn(),
                gametype: GametypeWire::Custom("arena".into()),
                flags: ServerFlags {
                    pure: true,
                    cheats: false,
                    instagib: true,
                },
                map_name: "map".into(),
                map_entry: "maps/entry.bsp".into(),
                map_sha256: sha,
                content_manifest: vec![PakDescriptor {
                    pak_name: "base.pk3".into(),
                    size_bytes: 123,
                    sha256: sha,
                    required: true,
                }],
                content_http_url: Some("https://example.invalid/paks".into()),
                server_info: vec![("hostname".into(), "server".into())],
                max_clients: 8,
                local_slot: slot(3),
                options_schema: vec![GametypeOptionDef {
                    id: "map".into(),
                    label: "Map".into(),
                    command: "map".into(),
                    kind: OptionKind::MultiSelect { count: 2 },
                    choices: vec![OptionChoice {
                        value: "a".into(),
                        label: "A".into(),
                    }],
                }],
            },
            0,
        );
        check_s2c(
            S2CReliable::ServerInfoUpdate {
                changed: vec![("a".into(), "b".into())],
            },
            1,
        );
        check_s2c(
            S2CReliable::OptionsStatus {
                values: vec![("x".into(), "y".into())],
            },
            2,
        );
        check_s2c(
            S2CReliable::ServerPrint {
                kind: PrintKind::CommandError,
                text: "bad".into(),
            },
            3,
        );
        let events = vec![
            NetGameEvent::Weapon(WeaponEvent::Fired {
                player: 2,
                weapon: WeaponId::Gunblade,
                origin: vec3(1.0, 2.0, 3.0),
                direction: vec3(0.0, 1.0, 0.0),
            }),
            NetGameEvent::Trigger(TriggerEvent::Used {
                source: 11,
                target: 12,
            }),
            NetGameEvent::Pickup {
                event: PickupEvent::Respawned {
                    pickup: 4,
                    item: ItemId(0),
                },
                origin: vec3(1.0, 0.0, 2.0),
            },
            NetGameEvent::Sound(SoundEvent::LoopStop { key: 77 }),
            NetGameEvent::Explosion {
                origin: vec3(-1.0, 0.5, 9.0),
            },
            NetGameEvent::KillFeed {
                attacker: Some(slot(1)),
                victim: slot(2),
                weapon: WeaponId::RocketLauncher,
            },
            NetGameEvent::Announcement {
                text: "round".into(),
            },
        ];
        check_s2c(
            S2CReliable::Events {
                server_tick: u32::MAX,
                events,
            },
            4,
        );
    }

    #[test]
    fn nested_enum_tags_are_stable_and_unknown_values_fail() {
        let mut bytes = [0_u8; 32];
        for (tag, value) in [
            GametypeWire::Bomb,
            GametypeWire::Freeplay,
            GametypeWire::Custom("x".into()),
        ]
        .into_iter()
        .enumerate()
        {
            let len = {
                let mut writer = WireWriter::new(&mut bytes);
                write_gametype(&mut writer, &value).unwrap();
                writer.position()
            };
            assert_eq!(bytes[0], tag as u8);
            let mut reader = WireReader::new(&bytes[..len]);
            assert_eq!(read_gametype(&mut reader).unwrap(), value);
            reader.finish().unwrap();
        }
        for (tag, kind) in [
            OptionKind::Toggle,
            OptionKind::SingleSelect,
            OptionKind::MultiSelect { count: 3 },
        ]
        .into_iter()
        .enumerate()
        {
            let len = {
                let mut writer = WireWriter::new(&mut bytes);
                write_option_kind(&mut writer, kind).unwrap();
                writer.position()
            };
            assert_eq!(bytes[0], tag as u8);
            let mut reader = WireReader::new(&bytes[..len]);
            assert_eq!(read_option_kind(&mut reader).unwrap(), kind);
        }
        for (tag, kind) in [
            PrintKind::Info,
            PrintKind::Warning,
            PrintKind::Chat,
            PrintKind::CommandError,
        ]
        .into_iter()
        .enumerate()
        {
            {
                let mut writer = WireWriter::new(&mut bytes);
                write_print_kind(&mut writer, kind).unwrap();
            }
            assert_eq!(bytes[0], tag as u8);
            assert_eq!(
                read_print_kind(&mut WireReader::new(&bytes[..1])).unwrap(),
                kind
            );
        }
        assert!(read_option_kind(&mut WireReader::new(&[3])).is_err());
        assert!(read_print_kind(&mut WireReader::new(&[4])).is_err());
        assert!(read_gametype(&mut WireReader::new(&[3])).is_err());
    }
    #[test]
    fn event_codec_rejects_damage_and_bad_nested_tags() {
        let damage = WeaponEvent::Damage {
            victim: 1,
            attacker: 0,
            weapon: WeaponId::Gunblade,
            amount: 5.0,
        };
        let message = S2CReliable::Events {
            server_tick: 1,
            events: vec![NetGameEvent::Weapon(damage)],
        };
        let mut out = vec![0_u8; 256];
        assert_eq!(
            encode_s2c(&message, &mut out),
            Err(ProtocolError::InvalidField("weapon_event"))
        );

        let flags_message = S2CReliable::ServerData {
            spawn_count: spawn(),
            gametype: GametypeWire::Bomb,
            flags: ServerFlags {
                pure: false,
                cheats: false,
                instagib: false,
            },
            map_name: "m".into(),
            map_entry: "maps/m".into(),
            map_sha256: [0; 32],
            content_manifest: vec![],
            content_http_url: None,
            server_info: vec![],
            max_clients: 1,
            local_slot: slot(0),
            options_schema: vec![],
        };
        let mut bool_bytes = vec![0_u8; 256];
        let bool_len = encode_s2c(&flags_message, &mut bool_bytes).unwrap();
        bool_bytes[6] = 2;
        assert!(decode_s2c(&bool_bytes[..bool_len]).is_err());

        let mut invalid_tag = vec![4, 0, 0, 0, 0, 0, 1, 0xff];
        assert!(decode_s2c(&invalid_tag).is_err());
        invalid_tag[7] = 0;
        assert!(decode_s2c(&invalid_tag).is_err());
    }

    #[test]
    fn semantic_and_length_validation_is_symmetric_and_decoders_finish() {
        let zero_spawn = C2SReliable::Begin {
            spawn_count: SpawnCount(NonZeroU32::new(1).unwrap()),
        };
        let mut bytes = [0_u8; 8];
        let len = encode_c2s(&zero_spawn, &mut bytes).unwrap();
        bytes[1..5].copy_from_slice(&0_u32.to_be_bytes());
        assert_eq!(
            decode_c2s(&bytes[..len]),
            Err(ProtocolError::InvalidField("spawn_count"))
        );

        let mut too_long = vec![b'x'; 4097];
        let bad = C2SReliable::GameCommand {
            name: String::from_utf8(std::mem::take(&mut too_long)).unwrap(),
            args: String::new(),
        };
        assert_eq!(
            encode_c2s(&bad, &mut vec![0_u8; 8192]),
            Err(ProtocolError::InvalidField("string"))
        );

        let bad_pak = S2CReliable::ServerData {
            spawn_count: spawn(),
            gametype: GametypeWire::Bomb,
            flags: ServerFlags {
                pure: false,
                cheats: false,
                instagib: false,
            },
            map_name: "m".into(),
            map_entry: "maps/m".into(),
            map_sha256: [0; 32],
            content_manifest: vec![PakDescriptor {
                pak_name: "../escape.pk3".into(),
                size_bytes: 1,
                sha256: [0; 32],
                required: false,
            }],
            content_http_url: None,
            server_info: vec![],
            max_clients: 1,
            local_slot: slot(0),
            options_schema: vec![],
        };
        assert_eq!(
            encode_s2c(&bad_pak, &mut vec![0_u8; 8192]),
            Err(ProtocolError::InvalidField("pak_name"))
        );

        let mut trailing = vec![0_u8; 8];
        let len = encode_c2s(&C2SReliable::ToggleReady, &mut trailing).unwrap();
        trailing[len] = 1;
        assert_eq!(
            decode_c2s(&trailing[..len + 1]),
            Err(ProtocolError::InvalidField("trailing_bytes"))
        );
        assert!(decode_s2c(&[0xff]).is_err());
    }

    #[test]
    fn collection_and_client_limit_checks_run_before_writing() {
        let too_many = C2SReliable::UpdateUserInfo {
            changed: vec![(String::new(), String::new()); 1025],
        };
        assert_eq!(
            encode_c2s(&too_many, &mut vec![0_u8; 8192]),
            Err(ProtocolError::InvalidField("collection_length"))
        );

        let invalid_clients = S2CReliable::ServerData {
            spawn_count: spawn(),
            gametype: GametypeWire::Freeplay,
            flags: ServerFlags {
                pure: false,
                cheats: false,
                instagib: false,
            },
            map_name: "m".into(),
            map_entry: "maps/m".into(),
            map_sha256: [0; 32],
            content_manifest: vec![],
            content_http_url: None,
            server_info: vec![],
            max_clients: 0,
            local_slot: slot(0),
            options_schema: vec![],
        };
        assert_eq!(
            encode_s2c(&invalid_clients, &mut [0_u8; 128]),
            Err(ProtocolError::InvalidField("server_clients"))
        );
    }
}
