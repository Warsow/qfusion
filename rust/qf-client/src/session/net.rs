//! Sans-I/O client networking phases and the nonblocking UDP runtime adapter.

pub mod world;

use std::collections::{BTreeMap, BTreeSet, VecDeque};
use std::error::Error;
use std::ffi::OsStr;
use std::fmt;
use std::io;
use std::net::{SocketAddr, UdpSocket};
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::time::{Duration, Instant};

use qf_content::assets::{AssetManager, AssetReference, EntityModelReference};
use qf_math::{Vec3, ViewAngles};
use qf_protocol::driver::{SessionEndpoint, UnreliableBody};
use qf_protocol::messages::{
    C2SReliable, GametypeWire, HandshakeMsg, NetGameEvent, S2CReliable, SnapshotPacket,
};
use qf_protocol::{
    ClientId, MAX_DATAGRAM, MonoTime, NetStats, PacketHeader, PacketKind, RejectReason,
    SessionToken, SlotId, SpawnCount, sequence_is_newer,
};
use qf_sim::combat::{PlayerInput, Team, WeaponEvent, WeaponId, firing::advance_shooter_weapon};
use qf_sim::entities::MoverWorld;
use qf_sim::entities::{DynamicModelView, MapSpawnFilter, MoverPose};
use qf_sim::movement::bsp_world::BspWorld;
use qf_sim::movement::pmove::{PmoveRules, PmoveState, PmoveWorld, pmove};
use qf_sim::movement::walk::WalkCommand;
use qf_sim::recording::TickResult;

use crate::content::LoadedMap;
use crate::session::download::{
    DownloadError, DownloadPoll, DownloadProgress, DownloadRequest, PackDownloadWorker,
};
use crate::session::interp::{InterpolatedWorld, SnapshotInterpolator};
use crate::session::predict::{ClientPrediction, PredictionError};
use crate::session::types::{
    AttributedMovementEvent, AudioInitData, AuthoritativeWorldState, BombHud, ClientNetMetrics,
    CombatFeedback, GametypeKind, NetPlayerView, RoleState, SessionInput, SessionPlayer,
    SessionRosterEntry, SessionSnapshot, SessionStepOutput, SpectatorMode,
};
use crate::session::{MovementRecorder, SessionStepOutput as StepOutput};

const MAX_PRINTS: usize = 256;
const MAX_DATAGRAMS_PER_PUMP: usize = 32;
const MAX_RELIABLE_EVENTS_QUEUED: usize = 4096;
const MAX_PENDING_USERCMD_BATCHES: usize = 128;
const MAX_CATCH_UP: Duration = Duration::from_millis(64);
const MAX_CATCH_UP_TICKS: usize = 8;
const MAX_SHOT_ECHO_CREDITS: usize = 64;
const MAX_ACTION_EDGE_INTENTS: usize = 128;
const SHOT_ECHO_LIFETIME: Duration = Duration::from_secs(1);
const SHOT_ECHO_TICK_WINDOW: u32 = 125;
const FIXED_TICK: Duration = Duration::from_millis(8);
const MAX_PAK_SIZE: u64 = 256 * 1024 * 1024;

/// The immutable server content contract received in the reliable ServerData message.
#[derive(Clone, Debug, PartialEq)]
pub struct ServerContentSpec {
    /// Server spawn/session generation.
    pub spawn_count: SpawnCount,
    /// Requested gametype.
    pub gametype: GametypeWire,
    /// Server content policy flags.
    pub flags: qf_protocol::ServerFlags,
    /// Stable map name.
    pub map_name: String,
    /// VFS BSP entry for the map.
    pub map_entry: String,
    /// SHA-256 digest of the BSP bytes.
    pub map_sha256: [u8; 32],
    /// Server-declared content archive manifest.
    pub content_manifest: Vec<qf_protocol::PakDescriptor>,
    /// Optional base URL for missing content downloads.
    pub content_http_url: Option<String>,
    /// Initial server key/value information.
    pub server_info: Vec<(String, String)>,
    /// Maximum number of client slots.
    pub max_clients: u8,
    /// Authoritative local-player slot.
    pub local_slot: SlotId,
    /// Generic gametype option schema.
    pub options_schema: Vec<qf_protocol::GametypeOptionDef>,
}

/// Failure while validating or loading server-selected content.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum ContentError {
    /// A required archive is not present after downloads complete.
    MissingPack(String),
    /// An archive with the manifest digest has an inconsistent size or identity.
    WrongPack(String),
    /// The map could not be loaded from the VFS or preloaded map.
    MapLoad(String),
    /// The map entry/name/digest differs from the server contract.
    MapHashMismatch,
    /// A verification witness was replayed against a different content contract.
    StaleWitness,
    /// Invalid or unsafe content metadata.
    InvalidSpec(String),
}

impl fmt::Display for ContentError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::MissingPack(name) => write!(f, "required pack is missing: {name}"),
            Self::WrongPack(name) => write!(f, "pack does not match the manifest: {name}"),
            Self::MapLoad(message) => write!(f, "map loading failed: {message}"),
            Self::MapHashMismatch => f.write_str("loaded BSP does not match the server map digest"),
            Self::StaleWitness => f.write_str("verified content belongs to a different session"),
            Self::InvalidSpec(message) => write!(f, "invalid server content spec: {message}"),
        }
    }
}

impl Error for ContentError {}

/// A content proof bound to a specific client, token, spawn and complete server spec.
pub struct VerifiedClientContent {
    client_id: ClientId,
    token: SessionToken,
    spec: ServerContentSpec,
    map: Arc<LoadedMap>,
    assets: Arc<AssetManager>,
    audio: AudioInitData,
    entity_assets: Vec<qf_sim::entities::EntityAssetRequirements>,
    gametype: GametypeKind,
    candidate_lump_indices: Vec<usize>,
}

fn normalize_map_entry(entry: &str) -> String {
    entry
        .replace('\\', "/")
        .trim_start_matches('/')
        .to_lowercase()
}

fn validate_safe_map_entry(entry: &str) -> Result<String, String> {
    let normalized = normalize_map_entry(entry);
    let map_stem = normalized
        .rsplit('/')
        .next()
        .and_then(|filename| filename.strip_suffix(".bsp"));
    let safe = normalized.starts_with("maps/")
        && normalized.ends_with(".bsp")
        && !normalized
            .split('/')
            .any(|segment| segment.is_empty() || segment == "." || segment == "..")
        && !normalized.bytes().any(|byte| byte.is_ascii_control())
        && map_stem.is_some_and(|stem| {
            !stem.is_empty()
                && stem != "."
                && stem != ".."
                && !stem
                    .chars()
                    .any(|character| character.is_whitespace() || character.is_control())
        });
    if !safe {
        return Err("unsafe map entry".into());
    }
    Ok(normalized)
}

fn map_matches_server_spec(map: &LoadedMap, spec: &ServerContentSpec) -> bool {
    let normalized_map_entry = normalize_map_entry(&map.identity.entry);
    let normalized_spec_entry = normalize_map_entry(&spec.map_entry);
    let normalized_name_entry = normalize_map_entry(&format!("maps/{}.bsp", spec.map_name));
    let canonical_client_name = Path::new(&normalized_map_entry).file_stem();
    let canonical_spec_entry_name = Path::new(&normalized_spec_entry).file_stem();
    let canonical_spec_name = Path::new(&normalized_name_entry).file_stem();

    canonical_client_name.is_some_and(|client_name| {
        canonical_spec_entry_name == Some(client_name) && canonical_spec_name == Some(client_name)
    }) && normalized_map_entry == normalized_spec_entry
        && Path::new(&map.identity.entry).file_stem() == Some(OsStr::new(&map.identity.name))
        && map.identity.sha256 == spec.map_sha256
}

/// Verifies mounted archives and map bytes, then freezes content into a session witness.
pub fn verify_server_content(
    spec: &ServerContentSpec,
    client_id: ClientId,
    token: SessionToken,
    mut assets: AssetManager,
    preloaded: Option<LoadedMap>,
) -> Result<VerifiedClientContent, ContentError> {
    validate_content_spec(spec)?;
    let mut spec = spec.clone();
    spec.map_entry = normalize_map_entry(&spec.map_entry);
    let gametype = match &spec.gametype {
        GametypeWire::Bomb => GametypeKind::Bomb,
        GametypeWire::Freeplay => GametypeKind::Freeplay,
        GametypeWire::Custom(name) => GametypeKind::Custom(name.clone()),
    };

    let allowed: Vec<[u8; 32]> = spec.content_manifest.iter().map(|pak| pak.sha256).collect();
    assets.set_pure_paks(spec.flags.pure.then_some(allowed.as_slice()));

    for descriptor in &spec.content_manifest {
        let mounted = assets.vfs().pak_by_sha256(&descriptor.sha256);
        if let Some(pak) = mounted {
            if pak.size_bytes != descriptor.size_bytes {
                return Err(ContentError::WrongPack(descriptor.pak_name.clone()));
            }
        } else if spec.flags.pure || descriptor.required {
            return Err(ContentError::MissingPack(descriptor.pak_name.clone()));
        }
    }

    let map_matches = |map: &LoadedMap| map_matches_server_spec(map, &spec);
    let mut saw_mismatched_candidate = false;
    let mut load_error: Option<String> = None;
    let map = if spec.flags.pure {
        let map = LoadedMap::from_vfs(assets.vfs(), &spec.map_entry, None)
            .map_err(ContentError::MapLoad)?;
        if !map_matches(&map) {
            return Err(ContentError::MapHashMismatch);
        }
        map
    } else {
        let mut map = match preloaded {
            Some(candidate) if map_matches(&candidate) => Some(candidate),
            Some(_) => {
                saw_mismatched_candidate = true;
                None
            }
            None => None,
        };
        if map.is_none() {
            for descriptor in spec.content_manifest.iter().rev() {
                let Some(mounted) = assets.vfs().pak_by_sha256(&descriptor.sha256) else {
                    continue;
                };
                let map_path = mounted.path.clone();
                // Resolve by the manifest digest instead of whichever same-name pack is mounted last.
                let only_manifest_pak = [descriptor.sha256];
                assets.set_pure_paks(Some(&only_manifest_pak));
                let candidate = LoadedMap::from_vfs(assets.vfs(), &spec.map_entry, Some(map_path));
                assets.set_pure_paks(None);
                match candidate {
                    Ok(candidate) if map_matches(&candidate) => {
                        map = Some(candidate);
                        break;
                    }
                    Ok(_) => saw_mismatched_candidate = true,
                    Err(error) => load_error = Some(error),
                }
            }
        }
        if map.is_none() {
            match LoadedMap::from_vfs(assets.vfs(), &spec.map_entry, None) {
                Ok(candidate) if map_matches(&candidate) => map = Some(candidate),
                Ok(_) => saw_mismatched_candidate = true,
                Err(error) => load_error = Some(error),
            }
        }
        match map {
            Some(map) => map,
            None if saw_mismatched_candidate => return Err(ContentError::MapHashMismatch),
            None => {
                return Err(ContentError::MapLoad(
                    load_error.unwrap_or_else(|| "no BSP candidate could be loaded".to_owned()),
                ));
            }
        }
    };
    assets.load_shaders();
    let assets = Arc::new(assets);
    let custom_gametype = matches!(&gametype, GametypeKind::Custom(_));
    let mut entities = match &gametype {
        GametypeKind::Bomb => {
            let mut filter = MapSpawnFilter::new("bomb", true, false);
            filter.max_players_in_team = 5;
            map.spawn_filter_entities(&filter)
        }
        GametypeKind::Freeplay => {
            map.spawn_filter_entities(&MapSpawnFilter::new("freeplay", true, true))
        }
        GametypeKind::Custom(_) => map.spawn_custom_candidate_entities(),
    };
    entities.set_asset_manager(Arc::clone(&assets));
    let static_assets: Arc<[AssetReference]> = entities
        .static_asset_references()
        .unwrap_or_else(|| Arc::from(Vec::<AssetReference>::new()));
    // ServerData omits custom spawn filters and ambient state; never invent their audio.
    let audio = AudioInitData {
        assets: Arc::clone(&assets),
        static_assets,
        speaker_sounds: if custom_gametype {
            Vec::new()
        } else {
            entities.speaker_sounds()
        },
        initial_speaker_events: if custom_gametype {
            Vec::new()
        } else {
            entities.initial_speaker_events()
        },
        speaker_warnings: if custom_gametype {
            Vec::new()
        } else {
            entities.speaker_warnings().to_vec()
        },
        mover_specs: if custom_gametype {
            Vec::new()
        } else {
            entities.mover_sound_specs()
        },
    };
    let entity_assets = entities.entity_asset_requirements();
    let candidate_lump_indices = if custom_gametype {
        entity_assets
            .iter()
            .map(|requirements| requirements.lump_index)
            .collect()
    } else {
        Vec::new()
    };
    Ok(VerifiedClientContent {
        client_id,
        token,
        spec: spec.clone(),
        map: Arc::new(map),
        assets,
        audio,
        entity_assets,
        gametype,
        candidate_lump_indices,
    })
}

fn validate_content_spec(spec: &ServerContentSpec) -> Result<(), ContentError> {
    if spec.map_name.is_empty()
        || spec.map_name.contains('/')
        || spec.map_name.contains('\\')
        || spec.map_name == "."
        || spec.map_name == ".."
        || spec.map_name.bytes().any(|b| b.is_ascii_control())
    {
        return Err(ContentError::InvalidSpec("unsafe map name".into()));
    }
    validate_safe_map_entry(&spec.map_entry).map_err(ContentError::InvalidSpec)?;
    if spec.max_clients == 0 || spec.local_slot.as_u8() >= spec.max_clients {
        return Err(ContentError::InvalidSpec(
            "local slot exceeds max clients".into(),
        ));
    }
    if spec.content_http_url.as_deref().is_some_and(|url| {
        !url.starts_with("http://")
            || url
                .chars()
                .any(|character| character.is_control() || character.is_whitespace())
    }) {
        return Err(ContentError::InvalidSpec(
            "unsupported content URL; only http:// is allowed".into(),
        ));
    }

    let mut names = BTreeSet::new();
    let mut digests = BTreeSet::new();
    for pak in &spec.content_manifest {
        let name = &pak.pak_name;
        let path = std::path::Path::new(name);
        if name.is_empty()
            || path.file_name().and_then(|part| part.to_str()) != Some(name.as_str())
            || !name.to_ascii_lowercase().ends_with(".pk3")
            || name
                .bytes()
                .any(|b| b.is_ascii_control() || b == b'/' || b == b'\\')
        {
            return Err(ContentError::InvalidSpec(format!(
                "unsafe pack name {name:?}"
            )));
        }
        if pak.size_bytes > MAX_PAK_SIZE {
            return Err(ContentError::InvalidSpec(format!("pack too large: {name}")));
        }
        if !names.insert(name.to_ascii_lowercase()) || !digests.insert(pak.sha256) {
            return Err(ContentError::InvalidSpec(format!("duplicate pack: {name}")));
        }
    }
    Ok(())
}

/// A value-consuming connection typestate wrapper.
pub struct ClientConn<S> {
    state: S,
}

/// Initial client handshake state.
pub struct Connecting {
    handshake: qf_protocol::ClientHandshake,
    config: ConnectConfig,
    last_now: MonoTime,
    started: MonoTime,
}

/// Established protocol endpoint and immutable handshake identity.
struct EstablishedCore {
    endpoint: SessionEndpoint<C2SReliable, S2CReliable>,
    client_id: ClientId,
    token: SessionToken,
    slot: SlotId,
    sim_hz: u16,
    snapshot_hz: u16,
    config: ConnectConfig,
    last_now: MonoTime,
    last_receive: MonoTime,
    timed_out: bool,
    disconnected: Option<String>,
    tick: u32,
    reliable: VecDeque<S2CReliable>,
    snapshots: VecDeque<SnapshotPacket>,
    outbound: VecDeque<qf_protocol::UserCmdBatch>,
    queued_cmd_seq: Option<u32>,
    recent_usercmds: VecDeque<qf_protocol::UserCmd>,
    redundant_tail: u8,
    pending_usercmd_handoff: bool,
    pending_usercmd_count: usize,
    last_handed_off_cmd_seq: Option<u32>,
    full_snapshot_retry_pending: bool,
    #[cfg(test)]
    force_usercmd_buffer_full: bool,
    full_snapshot_requested: bool,
}

/// Connected but still awaiting the authoritative ServerData contract.
pub struct AwaitingServerData {
    core: EstablishedCore,
}

/// Required manifest content is being resolved or downloaded.
pub struct DownloadingContent {
    core: EstablishedCore,
    spec: ServerContentSpec,
    missing: VecDeque<qf_protocol::PakDescriptor>,
    waiting_request: Option<u64>,
    progress: Option<(String, DownloadProgress, usize, usize)>,
}

/// All required packs are mounted; map validation is now performed locally.
pub struct Loading {
    core: EstablishedCore,
    spec: ServerContentSpec,
}

/// Begin has been queued and the first complete authoritative baseline is pending.
pub struct ReadyForFirstSnap {
    core: EstablishedCore,
    spec: ServerContentSpec,
    content: VerifiedClientContent,
    history: world::WorldHistory,
    interp: SnapshotInterpolator,
    metrics: ClientNetMetrics,
    options_values: BTreeMap<String, String>,
    server_info: BTreeMap<String, String>,
    prints: VecDeque<(qf_protocol::PrintKind, String)>,
    effects: SessionStepOutput,
    camera: SpectatorMode,
}

/// One sub-tick local camera sample.
#[derive(Clone, Copy, Debug)]
struct PresentationPose {
    eye: [f32; 3],
    angles: [f32; 3],
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum ShotEchoKind {
    Fired,
    Tracer,
}

#[derive(Clone, Copy, Debug)]
struct ShotEchoCredit {
    weapon: WeaponId,
    kind: ShotEchoKind,
    server_tick: u32,
    emitted_at: MonoTime,
    speculative: bool,
}

#[derive(Clone, Copy, Debug)]
struct PendingShotPreview {
    weapon: WeaponId,
    input: PlayerInput,
    command_seq: u32,
}

#[derive(Clone, Copy, Debug)]
struct ActionEdgeIntent {
    sequence: u32,
    jump: bool,
    special: bool,
}

/// Fully initialized network session with prediction and presentation history.
pub struct Active {
    core: EstablishedCore,
    spec: ServerContentSpec,
    content: VerifiedClientContent,
    world: AuthoritativeWorldState,
    history: world::WorldHistory,
    interp: SnapshotInterpolator,
    presentation: Option<InterpolatedWorld>,
    prediction: ClientPrediction,
    metrics: ClientNetMetrics,
    options_values: BTreeMap<String, String>,
    server_info: BTreeMap<String, String>,
    prints: VecDeque<(qf_protocol::PrintKind, String)>,
    effects: SessionStepOutput,
    accumulator: Duration,
    next_cmd_seq: u32,
    local_tick: u32,
    recording_discontinuity_pending: bool,
    camera: SpectatorMode,
    initial_visibility_pending: bool,
    presented_visibility: BTreeMap<u16, (bool, u32, bool)>,
    local_presentation_from: Option<PresentationPose>,
    local_presentation_to: Option<PresentationPose>,
    shot_echo_credits: VecDeque<ShotEchoCredit>,
    pending_shot_preview: Option<PendingShotPreview>,
    action_edge_intents: VecDeque<ActionEdgeIntent>,
    input_reset_pending: bool,
}

/// User-visible connection phase and its owned typestate value.
#[allow(clippy::large_enum_variant)]
pub enum ClientPhase {
    /// No active connection.
    Disconnected,
    /// Sending Hello/Connect messages.
    Connecting(ClientConn<Connecting>),
    /// Waiting for the server content contract.
    AwaitingServerData(ClientConn<AwaitingServerData>),
    /// Resolving required server packs.
    DownloadingContent(ClientConn<DownloadingContent>),
    /// Preparing and verifying map content.
    Loading(ClientConn<Loading>),
    /// Waiting for the first complete snapshot baseline.
    ReadyForFirstSnap(ClientConn<ReadyForFirstSnap>),
    /// Running the active network session.
    Active(ClientConn<Active>),
    /// Terminal connection error.
    Failed(ConnectionError),
}

/// Coarse connection status for UI presentation.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ConnectionUiStatus {
    /// No connection exists.
    Disconnected,
    /// Handshake is in progress.
    Connecting { addr: SocketAddr },
    /// One required pack is downloading.
    Downloading {
        pak_name: String,
        bytes_done: u64,
        bytes_total: u64,
        pak_index: usize,
        pak_count: usize,
    },
    /// A verified local map is being loaded.
    Loading { map_name: String },
    /// Waiting for first state after Begin.
    WaitingForSnapshot { map_name: String },
    /// The session is active.
    Active,
    /// Connection failed.
    Error(String),
}

/// Client connection configuration, copied into the initial handshake state.
#[derive(Clone, Debug)]
pub struct ConnectConfig {
    /// Remote server address.
    pub addr: SocketAddr,
    /// Unique client handshake nonce.
    pub nonce: u64,
    /// Display name.
    pub name: String,
    /// Initial user-information pairs.
    pub user_info: Vec<(String, String)>,
    /// Optional server password.
    pub password: Option<String>,
    /// Optional initial team selection.
    pub initial_team: Option<Team>,
    /// Whether manifest-driven downloads are disabled.
    pub no_downloads: bool,
    /// Directory for verified downloaded packs.
    pub downloads_dir: Option<PathBuf>,
}

/// Resources injected by the caller; this type never starts background work.
pub struct ClientResources {
    assets: Option<AssetManager>,
    preloaded: Option<LoadedMap>,
    next_request_id: u64,
    outstanding: Option<DownloadRequest>,
    download_taken: bool,
    progress: Option<(u64, DownloadProgress)>,
    completion: Option<(u64, Result<PathBuf, DownloadError>)>,
    invalidated_requests: BTreeSet<u64>,
}

impl ClientResources {
    /// Creates resources with a uniquely owned asset manager and optional preloaded map.
    pub fn new(assets: AssetManager, preloaded: Option<LoadedMap>) -> Self {
        Self {
            assets: Some(assets),
            preloaded,
            next_request_id: 1,
            outstanding: None,
            download_taken: false,
            progress: None,
            completion: None,
            invalidated_requests: BTreeSet::new(),
        }
    }

    /// Transfers the single outstanding HTTP request to the runtime worker.
    pub fn take_download_request(&mut self) -> Option<DownloadRequest> {
        if self.download_taken {
            return None;
        }
        let request = self.outstanding.clone();
        self.download_taken = request.is_some();
        request
    }

    /// Records progress for the currently outstanding request only.
    pub fn report_download_progress(
        &mut self,
        request_id: u64,
        progress: DownloadProgress,
    ) -> Result<(), ConnectionError> {
        if self.invalidated_requests.contains(&request_id)
            || self
                .outstanding
                .as_ref()
                .is_none_or(|request| request.request_id != request_id)
            || self.completion.is_some()
        {
            return Err(ConnectionError::Download(DownloadError::InvalidRequest(
                "progress does not match the outstanding request".into(),
            )));
        }
        self.progress = Some((request_id, progress));
        Ok(())
    }

    /// Completes the currently outstanding request exactly once.
    pub fn complete_download(
        &mut self,
        request_id: u64,
        result: Result<PathBuf, DownloadError>,
    ) -> Result<(), ConnectionError> {
        if self.invalidated_requests.contains(&request_id)
            || self
                .outstanding
                .as_ref()
                .is_none_or(|request| request.request_id != request_id)
            || self.completion.is_some()
        {
            return Err(ConnectionError::Download(DownloadError::InvalidRequest(
                "completion does not match the outstanding request".into(),
            )));
        }
        self.completion = Some((request_id, result));
        Ok(())
    }

    fn issue_download(
        &mut self,
        base_url: String,
        pak: qf_protocol::PakDescriptor,
        client_id: ClientId,
        token: SessionToken,
        directory: PathBuf,
    ) -> Result<u64, ConnectionError> {
        if self.outstanding.is_some() || self.completion.is_some() {
            return Err(ConnectionError::Content(ContentError::InvalidSpec(
                "another download is still outstanding".into(),
            )));
        }
        let request_id = self.next_request_id;
        self.next_request_id = self.next_request_id.checked_add(1).ok_or_else(|| {
            ConnectionError::Content(ContentError::InvalidSpec(
                "download request id space exhausted".into(),
            ))
        })?;
        self.download_taken = false;
        self.outstanding = Some(DownloadRequest {
            request_id,
            base_url,
            pak,
            client_id,
            token,
            directory,
        });
        self.progress = None;
        Ok(request_id)
    }

    fn take_completion(&mut self, request_id: u64) -> Option<Result<PathBuf, DownloadError>> {
        if self
            .completion
            .as_ref()
            .is_some_and(|(id, _)| *id == request_id)
        {
            self.progress = None;
            self.outstanding = None;
            self.download_taken = false;
            return self.completion.take().map(|(_, result)| result);
        }
        None
    }

    fn invalidate_request(&mut self, request_id: u64) {
        self.invalidated_requests.insert(request_id);
        if self
            .outstanding
            .as_ref()
            .is_some_and(|r| r.request_id == request_id)
        {
            self.outstanding = None;
            self.download_taken = false;
        }
        if self
            .completion
            .as_ref()
            .is_some_and(|(id, _)| *id == request_id)
        {
            self.completion = None;
        }
        self.progress = None;
    }

    fn cancel_all(&mut self) {
        if let Some(request) = self.outstanding.as_ref() {
            self.invalidated_requests.insert(request.request_id);
        }
        self.outstanding = None;
        self.completion = None;
        self.progress = None;
        self.download_taken = false;
    }
}

/// Owned failure from networking, protocol decoding, content, or prediction.
#[derive(Clone, Debug)]
pub enum ConnectionError {
    /// Required content is missing and cannot be downloaded.
    MissingContent,
    /// The managed local server exited unexpectedly.
    LocalServerCrashed(String),
    /// The server rejected the handshake.
    Rejected {
        /// Machine-readable server reason.
        reason: RejectReason,
        /// Server-provided explanation.
        message: String,
    },
    /// A handshake or endpoint deadline elapsed.
    Timeout,
    /// The established server session sent a token-bound disconnect.
    Disconnected(String),
    /// Protocol parsing or endpoint failure.
    Protocol(qf_protocol::ProtocolError),
    /// Content verification or loading failure.
    Content(ContentError),
    /// Pack download failure.
    Download(DownloadError),
    /// Prediction or replay failure.
    Prediction(PredictionError),
    /// Socket or local runtime I/O failure.
    Io(String),
    /// Caller-supplied monotonic time moved backwards.
    ClockRegression,
    /// The server advanced to a different authenticated spawn generation.
    GenerationChanged {
        /// Generation owned by this active client phase.
        expected: SpawnCount,
        /// Generation announced by the newest authenticated server packet.
        received: SpawnCount,
    },
    /// The configured simulation or snapshot rate is unsupported.
    UnsupportedRate { sim_hz: u16, snapshot_hz: u16 },
    /// The server did not send ServerData or the data is inconsistent.
    InvalidServerData(String),
}

impl fmt::Display for ConnectionError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::MissingContent => f.write_str("required server content is unavailable"),
            Self::LocalServerCrashed(message) => write!(f, "local server crashed: {message}"),
            Self::Rejected { reason, message } => {
                write!(f, "server rejected connection ({reason:?}): {message}")
            }
            Self::Timeout => f.write_str("network session timed out"),
            Self::Disconnected(message) => write!(f, "server disconnected: {message}"),
            Self::Protocol(error) => write!(f, "protocol error: {error}"),
            Self::Content(error) => write!(f, "content error: {error}"),
            Self::Download(error) => write!(f, "download error: {error}"),
            Self::Prediction(error) => write!(f, "prediction error: {error}"),
            Self::Io(message) => write!(f, "network I/O error: {message}"),
            Self::ClockRegression => f.write_str("caller supplied a regressing monotonic time"),
            Self::GenerationChanged { expected, received } => write!(
                f,
                "server spawn generation changed ({expected:?} -> {received:?})"
            ),
            Self::UnsupportedRate {
                sim_hz,
                snapshot_hz,
            } => write!(
                f,
                "unsupported network rates: simulation {sim_hz} Hz, snapshots {snapshot_hz} Hz"
            ),
            Self::InvalidServerData(message) => write!(f, "invalid server data: {message}"),
        }
    }
}

impl Error for ConnectionError {}

impl From<qf_protocol::ProtocolError> for ConnectionError {
    fn from(error: qf_protocol::ProtocolError) -> Self {
        Self::Protocol(error)
    }
}
impl From<ContentError> for ConnectionError {
    fn from(error: ContentError) -> Self {
        Self::Content(error)
    }
}
impl From<DownloadError> for ConnectionError {
    fn from(error: DownloadError) -> Self {
        Self::Download(error)
    }
}
impl From<PredictionError> for ConnectionError {
    fn from(error: PredictionError) -> Self {
        Self::Prediction(error)
    }
}
impl ClientConn<Connecting> {
    /// Validates a negotiated Welcome and creates the token-bound session endpoint.
    pub fn on_welcome(
        mut self,
        welcome: HandshakeMsg,
        now: MonoTime,
    ) -> Result<ClientConn<AwaitingServerData>, ConnectionError> {
        if now.0 < self.state.last_now.0 {
            return Err(ConnectionError::ClockRegression);
        }
        let (client_id, slot, token, sim_hz, snapshot_hz) = match welcome {
            HandshakeMsg::Welcome {
                client_id,
                slot,
                session_token,
                sim_hz,
                snapshot_hz,
            } => (client_id, slot, session_token, sim_hz, snapshot_hz),
            _ => {
                return Err(ConnectionError::InvalidServerData(
                    "expected Welcome".into(),
                ));
            }
        };
        if sim_hz != 125 || snapshot_hz == 0 || snapshot_hz > sim_hz {
            return Err(ConnectionError::UnsupportedRate {
                sim_hz,
                snapshot_hz,
            });
        }
        self.state.handshake.handle(
            now,
            &HandshakeMsg::Welcome {
                client_id,
                slot,
                session_token: token,
                sim_hz,
                snapshot_hz,
            },
        )?;
        self.state.last_now = now;
        let endpoint = SessionEndpoint::<C2SReliable, S2CReliable>::new(token, now);
        Ok(ClientConn {
            state: AwaitingServerData {
                core: EstablishedCore {
                    endpoint,
                    client_id,
                    token,
                    slot,
                    sim_hz,
                    snapshot_hz,
                    config: self.state.config,
                    last_now: now,
                    last_receive: now,
                    timed_out: false,
                    disconnected: None,
                    tick: 0,
                    reliable: VecDeque::new(),
                    snapshots: VecDeque::new(),
                    outbound: VecDeque::with_capacity(MAX_PENDING_USERCMD_BATCHES),
                    queued_cmd_seq: None,
                    recent_usercmds: VecDeque::with_capacity(4),
                    redundant_tail: 0,
                    pending_usercmd_handoff: false,
                    pending_usercmd_count: 0,
                    last_handed_off_cmd_seq: None,
                    full_snapshot_retry_pending: false,
                    #[cfg(test)]
                    force_usercmd_buffer_full: false,
                    full_snapshot_requested: false,
                },
            },
        })
    }
}

impl ClientConn<Loading> {
    /// Queues Begin only when the verification witness matches this exact session contract.
    ///
    /// ```compile_fail
    /// use qf_client::session::net::{ClientConn, Loading};
    /// fn cannot_read_active_api(loading: &ClientConn<Loading>) {
    ///     let _ = loading.snapshot();
    /// }
    /// ```
    pub fn send_begin(
        mut self,
        content: VerifiedClientContent,
    ) -> Result<ClientConn<ReadyForFirstSnap>, ConnectionError> {
        if content.client_id != self.state.core.client_id
            || content.token != self.state.core.token
            || content.spec != self.state.spec
            || content.spec.spawn_count != self.state.spec.spawn_count
        {
            return Err(ConnectionError::Content(ContentError::StaleWitness));
        }
        self.state
            .core
            .endpoint
            .queue_reliable(&C2SReliable::Begin {
                spawn_count: content.spec.spawn_count,
            })?;
        let options_values = BTreeMap::new();
        let server_info = self.state.spec.server_info.iter().cloned().collect();
        let history = world::WorldHistory::new(self.state.spec.spawn_count);
        let interp = SnapshotInterpolator::new(self.state.core.snapshot_hz);
        Ok(ClientConn {
            state: ReadyForFirstSnap {
                core: self.state.core,
                spec: self.state.spec,
                content,
                history,
                interp,
                metrics: ClientNetMetrics::default(),
                options_values,
                server_info,
                prints: VecDeque::new(),
                effects: SessionStepOutput::default(),
                camera: SpectatorMode::FreeFly,
            },
        })
    }
}

impl ClientPhase {
    /// Starts a Sans-I/O client handshake using an explicit monotonic timestamp.
    pub fn connect(config: ConnectConfig, now: MonoTime) -> Result<Self, ConnectionError> {
        if config.nonce == 0 {
            return Err(ConnectionError::InvalidServerData(
                "client nonce must be nonzero".into(),
            ));
        }
        let hello = HandshakeMsg::Hello {
            client_nonce: config.nonce,
            version: qf_protocol::PROTOCOL_VERSION,
            name: config.name.clone(),
        };
        let mut user_info = config.user_info.clone();
        user_info.retain(|(key, _)| key != "name");
        user_info.push(("name".into(), config.name.clone()));
        let connect = HandshakeMsg::Connect {
            client_nonce: config.nonce,
            server_challenge: 1,
            user_info,
            password: config.password.clone(),
            initial_team: config.initial_team,
        };
        let handshake = qf_protocol::ClientHandshake::new(now, hello, connect)?;
        Ok(Self::Connecting(ClientConn {
            state: Connecting {
                handshake,
                config,
                last_now: now,
                started: now,
            },
        }))
    }

    /// Returns a coarse UI status without exposing typestate internals.
    pub fn status(&self) -> ConnectionUiStatus {
        match self {
            Self::Disconnected => ConnectionUiStatus::Disconnected,
            Self::Connecting(conn) => ConnectionUiStatus::Connecting {
                addr: conn.state.config.addr,
            },
            Self::AwaitingServerData(conn) => ConnectionUiStatus::Connecting {
                addr: conn.state.core.config.addr,
            },
            Self::DownloadingContent(conn) => {
                let state = &conn.state;
                if let Some((name, progress, index, count)) = &state.progress {
                    ConnectionUiStatus::Downloading {
                        pak_name: name.clone(),
                        bytes_done: progress.bytes_done,
                        bytes_total: progress.bytes_total,
                        pak_index: *index,
                        pak_count: *count,
                    }
                } else if let Some(pak) = state.missing.front() {
                    ConnectionUiStatus::Downloading {
                        pak_name: pak.pak_name.clone(),
                        bytes_done: 0,
                        bytes_total: pak.size_bytes,
                        pak_index: 0,
                        pak_count: state.missing.len(),
                    }
                } else {
                    ConnectionUiStatus::Downloading {
                        pak_name: String::new(),
                        bytes_done: 0,
                        bytes_total: 0,
                        pak_index: 0,
                        pak_count: 0,
                    }
                }
            }
            Self::Loading(conn) => ConnectionUiStatus::Loading {
                map_name: conn.state.spec.map_name.clone(),
            },
            Self::ReadyForFirstSnap(conn) => ConnectionUiStatus::WaitingForSnapshot {
                map_name: conn.state.spec.map_name.clone(),
            },
            Self::Active(_) => ConnectionUiStatus::Active,
            Self::Failed(error) => ConnectionUiStatus::Error(error.to_string()),
        }
    }

    /// Supplies a raw datagram to the phase machine; malformed or oversized packets are ignored.
    pub fn handle_datagram(&mut self, now: MonoTime, bytes: &[u8]) -> Result<(), ConnectionError> {
        let last_now = match self {
            Self::Connecting(conn) => Some(conn.state.last_now),
            Self::AwaitingServerData(conn) => Some(conn.state.core.last_now),
            Self::DownloadingContent(conn) => Some(conn.state.core.last_now),
            Self::Loading(conn) => Some(conn.state.core.last_now),
            Self::ReadyForFirstSnap(conn) => Some(conn.state.core.last_now),
            Self::Active(conn) => Some(conn.state.core.last_now),
            _ => None,
        };
        if last_now.is_some_and(|last| now.0 < last.0) {
            *self = Self::Failed(ConnectionError::ClockRegression);
            return Err(ConnectionError::ClockRegression);
        }
        if bytes.len() > MAX_DATAGRAM {
            match self {
                Self::Connecting(conn) => conn.state.last_now = now,
                Self::AwaitingServerData(conn) => conn.state.core.last_now = now,
                Self::DownloadingContent(conn) => conn.state.core.last_now = now,
                Self::Loading(conn) => conn.state.core.last_now = now,
                Self::ReadyForFirstSnap(conn) => conn.state.core.last_now = now,
                Self::Active(conn) => conn.state.core.last_now = now,
                _ => {}
            }
            return Ok(());
        }
        let phase = std::mem::replace(self, Self::Disconnected);
        *self = match phase {
            Self::Connecting(mut conn) => {
                if now.0 < conn.state.last_now.0 {
                    *self = Self::Failed(ConnectionError::ClockRegression);
                    return Err(ConnectionError::ClockRegression);
                }
                match qf_protocol::decode_handshake_datagram(bytes, None) {
                    Ok((_, message)) => match message {
                        welcome @ HandshakeMsg::Welcome { .. } => {
                            match conn.on_welcome(welcome, now) {
                                Ok(next) => Self::AwaitingServerData(next),
                                Err(error) => Self::Failed(error),
                            }
                        }
                        rejected @ HandshakeMsg::ConnectRejected { .. } => {
                            match conn.state.handshake.handle(now, &rejected) {
                                Ok(()) => {
                                    let (reason, message) = conn
                                        .state
                                        .handshake
                                        .rejection()
                                        .expect("rejected status carries details");
                                    Self::Failed(ConnectionError::Rejected {
                                        reason,
                                        message: message.to_owned(),
                                    })
                                }
                                Err(_) => Self::Connecting(conn),
                            }
                        }
                        other => {
                            let _ = conn.state.handshake.handle(now, &other);
                            conn.state.last_now = now;
                            Self::Connecting(conn)
                        }
                    },
                    Err(_) => Self::Connecting(conn),
                }
            }
            Self::AwaitingServerData(mut conn) => {
                if let Err(error) = conn.state.core.receive_datagram(now, bytes) {
                    let returned = error.clone();
                    *self = Self::Failed(error);
                    return Err(returned);
                }
                Self::AwaitingServerData(conn)
            }
            Self::DownloadingContent(mut conn) => {
                if let Err(error) = conn.state.core.receive_datagram(now, bytes) {
                    let returned = error.clone();
                    *self = Self::Failed(error);
                    return Err(returned);
                }
                Self::DownloadingContent(conn)
            }
            Self::Loading(mut conn) => {
                if let Err(error) = conn.state.core.receive_datagram(now, bytes) {
                    let returned = error.clone();
                    *self = Self::Failed(error);
                    return Err(returned);
                }
                Self::Loading(conn)
            }
            Self::ReadyForFirstSnap(mut conn) => {
                if let Err(error) = conn.state.core.receive_datagram(now, bytes) {
                    let returned = error.clone();
                    *self = Self::Failed(error);
                    return Err(returned);
                }
                Self::ReadyForFirstSnap(conn)
            }
            Self::Active(mut conn) => {
                if let Err(error) = conn.state.core.receive_datagram(now, bytes) {
                    let returned = error.clone();
                    *self = Self::Failed(error);
                    return Err(returned);
                }
                if let Some(error) = active_generation_error(&conn.state) {
                    let returned = error.clone();
                    *self = Self::Failed(error);
                    return Err(returned);
                }
                Self::Active(conn)
            }
            other => other,
        };
        Ok(())
    }

    /// Performs bounded local phase work, never starting a worker or blocking on HTTP.
    pub fn advance(
        &mut self,
        now: MonoTime,
        resources: &mut ClientResources,
    ) -> Result<(), ConnectionError> {
        let phase = std::mem::replace(self, Self::Disconnected);
        let result = match phase {
            Self::Disconnected => Ok(Self::Disconnected),
            Self::Failed(error) => Ok(Self::Failed(error)),
            Self::Connecting(mut conn) => {
                if now.0 < conn.state.last_now.0 {
                    Err(ConnectionError::ClockRegression)
                } else {
                    conn.state.last_now = now;
                    if now.saturating_sub(conn.state.started) >= Duration::from_secs(5) {
                        Err(ConnectionError::Timeout)
                    } else {
                        Ok(Self::Connecting(conn))
                    }
                }
            }
            Self::AwaitingServerData(conn) => advance_awaiting(conn, now, resources),
            Self::DownloadingContent(conn) => advance_download(conn, now, resources),
            Self::Loading(conn) => advance_loading(conn, now, resources),
            Self::ReadyForFirstSnap(conn) => advance_first_snapshot(conn, now),
            Self::Active(conn) => advance_active(conn, now),
        };
        match result {
            Ok(next) => {
                *self = next;
                Ok(())
            }
            Err(error) => {
                let returned = error.clone();
                *self = Self::Failed(error);
                Err(returned)
            }
        }
    }
    /// Produces one handshake or established-session datagram into caller storage.
    /// Call `confirm_transmit` after the socket handoff to commit any user-command batch.
    pub fn poll_transmit(
        &mut self,
        now: MonoTime,
        scratch: &mut [u8; MAX_DATAGRAM],
    ) -> Result<Option<usize>, ConnectionError> {
        if matches!(self, Self::ReadyForFirstSnap(_) | Self::Active(_)) {
            let phase = std::mem::replace(self, Self::Disconnected);
            let updated = match phase {
                Self::ReadyForFirstSnap(conn) => advance_first_snapshot(conn, now),
                Self::Active(conn) => advance_active(conn, now),
                other => Ok(other),
            };
            match updated {
                Ok(next) => *self = next,
                Err(error) => {
                    let returned = error.clone();
                    *self = Self::Failed(error);
                    return Err(returned);
                }
            }
        }
        match self {
            Self::Connecting(conn) => {
                if now.0 < conn.state.last_now.0 {
                    return Err(ConnectionError::ClockRegression);
                }
                let message = conn.state.handshake.poll_transmit(now)?;
                conn.state.last_now = now;
                let Some(message) = message else {
                    return Ok(None);
                };
                let header = PacketHeader {
                    kind: PacketKind::Handshake,
                    payload_len: 0,
                    sequence: 0,
                    ack: 0,
                    ack_bits: 0,
                    session_token: 0,
                    tick: 0,
                };
                qf_protocol::encode_handshake_datagram(header, &message, scratch)
                    .map(Some)
                    .map_err(Into::into)
            }
            Self::AwaitingServerData(conn) => conn.state.core.poll_transmit(now, scratch),
            Self::DownloadingContent(conn) => conn.state.core.poll_transmit(now, scratch),
            Self::Loading(conn) => conn.state.core.poll_transmit(now, scratch),
            Self::ReadyForFirstSnap(conn) => conn.state.core.poll_transmit(now, scratch),
            Self::Active(conn) => conn.state.core.poll_transmit(now, scratch),
            Self::Disconnected | Self::Failed(_) => Ok(None),
        }
    }
    /// Confirms whether the most recently polled datagram was handed to the socket.
    /// A failed handoff preserves its user-command batch for retry.
    pub fn confirm_transmit(&mut self, socket_handoff: bool) {
        match self {
            Self::AwaitingServerData(conn) => conn.state.core.confirm_transmit(socket_handoff),
            Self::DownloadingContent(conn) => conn.state.core.confirm_transmit(socket_handoff),
            Self::Loading(conn) => conn.state.core.confirm_transmit(socket_handoff),
            Self::ReadyForFirstSnap(conn) => conn.state.core.confirm_transmit(socket_handoff),
            Self::Active(conn) => conn.state.core.confirm_transmit(socket_handoff),
            Self::Disconnected | Self::Connecting(_) | Self::Failed(_) => {}
        }
    }

    /// Returns the next explicit-time wakeup, if any.
    pub fn poll_timeout(&self) -> Option<MonoTime> {
        match self {
            Self::Connecting(conn) => conn.state.handshake.poll_timeout(),
            Self::AwaitingServerData(conn) => conn.state.core.poll_timeout(),
            Self::DownloadingContent(conn) => conn.state.core.poll_timeout(),
            Self::Loading(conn) => conn.state.core.poll_timeout(),
            Self::ReadyForFirstSnap(conn) => conn.state.core.poll_timeout(),
            Self::Active(conn) => conn.state.core.poll_timeout(),
            Self::Disconnected | Self::Failed(_) => None,
        }
    }

    /// Borrows the active typestate value, if the full baseline has been received.
    pub fn active(&self) -> Option<&ClientConn<Active>> {
        if let Self::Active(active) = self {
            Some(active)
        } else {
            None
        }
    }

    /// Mutably borrows the active typestate value, if the full baseline has been received.
    pub fn active_mut(&mut self) -> Option<&mut ClientConn<Active>> {
        if let Self::Active(active) = self {
            Some(active)
        } else {
            None
        }
    }

    fn peer_addr(&self) -> Option<SocketAddr> {
        match self {
            Self::Connecting(conn) => Some(conn.state.config.addr),
            Self::AwaitingServerData(conn) => Some(conn.state.core.config.addr),
            Self::DownloadingContent(conn) => Some(conn.state.core.config.addr),
            Self::Loading(conn) => Some(conn.state.core.config.addr),
            Self::ReadyForFirstSnap(conn) => Some(conn.state.core.config.addr),
            Self::Active(conn) => Some(conn.state.core.config.addr),
            _ => None,
        }
    }

    fn disconnect_handshake(&self) -> Option<HandshakeMsg> {
        let (client_id, token) = match self {
            Self::AwaitingServerData(conn) => (conn.state.core.client_id, conn.state.core.token),
            Self::DownloadingContent(conn) => (conn.state.core.client_id, conn.state.core.token),
            Self::Loading(conn) => (conn.state.core.client_id, conn.state.core.token),
            Self::ReadyForFirstSnap(conn) => (conn.state.core.client_id, conn.state.core.token),
            Self::Active(conn) => (conn.state.core.client_id, conn.state.core.token),
            _ => return None,
        };
        Some(HandshakeMsg::Disconnect {
            client_id,
            session_token: token,
        })
    }
}

fn merge_usercmds(
    older: qf_protocol::UserCmd,
    newer: qf_protocol::UserCmd,
) -> qf_protocol::UserCmd {
    let mut merged = newer;
    merged.weapon.select = merged.weapon.select.or(older.weapon.select);
    merged.weapon.cycle = older
        .weapon
        .cycle
        .saturating_add(merged.weapon.cycle)
        .clamp(-10, 10);
    merged.weapon.fire |= older.weapon.fire;
    merged.walk.special |= older.walk.special;
    if older.walk.up > 0.0 && merged.walk.up <= 0.0 {
        merged.walk.up = older.walk.up;
    }
    merged
}

fn active_generation_error(active: &Active) -> Option<ConnectionError> {
    let expected = active.spec.spawn_count;
    let received =
        active
            .core
            .reliable
            .iter()
            .find_map(|message| match message {
                S2CReliable::ServerData { spawn_count, .. } if *spawn_count != expected => {
                    Some(*spawn_count)
                }
                _ => None,
            })
            .or_else(|| {
                active.core.snapshots.iter().find_map(|packet| {
                    (packet.spawn_count != expected).then_some(packet.spawn_count)
                })
            })?;
    Some(ConnectionError::GenerationChanged { expected, received })
}
impl EstablishedCore {
    fn receive_datagram(&mut self, now: MonoTime, bytes: &[u8]) -> Result<(), ConnectionError> {
        if now.0 < self.last_now.0 {
            return Err(ConnectionError::ClockRegression);
        }
        self.last_now = now;
        if bytes.len() > MAX_DATAGRAM {
            return Ok(());
        }
        if let Ok((
            _,
            HandshakeMsg::Disconnected {
                client_id,
                reason,
                message,
            },
        )) = qf_protocol::decode_handshake_datagram(bytes, Some(self.token.get()))
        {
            if client_id == self.client_id {
                self.disconnected = Some(format!("{reason:?}: {message}"));
                self.last_receive = now;
            }
            return Ok(());
        }
        let events = match self.endpoint.handle_datagram(now, bytes) {
            Ok(events) => events,
            Err(_) => return Ok(()),
        };
        if events.timed_out {
            self.timed_out = true;
            return Ok(());
        }
        self.last_receive = now;
        if self.reliable.len().saturating_add(events.reliable.len()) > MAX_RELIABLE_EVENTS_QUEUED {
            return Err(ConnectionError::InvalidServerData(
                "reliable receive queue exceeded its bound".into(),
            ));
        }
        self.reliable.extend(events.reliable);
        if let Some(body) = events.unreliable {
            match body {
                UnreliableBody::Snapshot(snapshot) => {
                    if self.snapshots.len() >= 512 {
                        return Err(ConnectionError::InvalidServerData(
                            "snapshot receive queue exceeded its bound".into(),
                        ));
                    }
                    self.snapshots.push_back(snapshot);
                }
                UnreliableBody::SnapshotFragment(_) | UnreliableBody::UserCmdBatch(_) => {}
            }
        }
        Ok(())
    }

    fn poll_transmit(
        &mut self,
        now: MonoTime,
        scratch: &mut [u8; MAX_DATAGRAM],
    ) -> Result<Option<usize>, ConnectionError> {
        if now.0 < self.last_now.0 {
            return Err(ConnectionError::ClockRegression);
        }
        debug_assert_eq!(self.sim_hz, 125);
        self.last_now = now;
        self.pending_usercmd_handoff = false;
        self.pending_usercmd_count = 0;
        if let Some(body) = self.next_usercmd_body() {
            #[cfg(test)]
            let attempted = if self.force_usercmd_buffer_full {
                self.force_usercmd_buffer_full = false;
                Err(qf_protocol::ProtocolError::BufferFull)
            } else {
                self.endpoint
                    .poll_transmit(now, self.tick, Some(&body), scratch)
            };
            #[cfg(not(test))]
            let attempted = self
                .endpoint
                .poll_transmit(now, self.tick, Some(&body), scratch);

            match attempted {
                Ok(Some(length)) => {
                    self.pending_usercmd_handoff = true;
                    self.pending_usercmd_count = self.outbound.len().min(4);
                    return Ok(Some(length));
                }
                Ok(None) => return Ok(None),
                Err(qf_protocol::ProtocolError::BufferFull) => {
                    return self
                        .endpoint
                        .poll_transmit(now, self.tick, None, scratch)
                        .map_err(Into::into);
                }
                Err(error) => return Err(error.into()),
            }
        }
        self.endpoint
            .poll_transmit(now, self.tick, None, scratch)
            .map_err(Into::into)
    }

    fn enqueue_prediction_commands(
        &mut self,
        prediction: &ClientPrediction,
    ) -> Result<Option<u32>, ConnectionError> {
        let mut replay_gap = None;
        for batch in prediction.usercmd_batches_after(self.queued_cmd_seq) {
            if batch.cmds.len() != 1 {
                return Err(PredictionError::InvalidSequence.into());
            }
            while self.outbound.len() >= MAX_PENDING_USERCMD_BATCHES {
                let Some(older) = self
                    .outbound
                    .pop_front()
                    .and_then(|batch| batch.cmds.into_iter().next())
                else {
                    break;
                };
                let Some(newer) = self
                    .outbound
                    .pop_front()
                    .and_then(|batch| batch.cmds.into_iter().next())
                else {
                    self.outbound
                        .push_front(qf_protocol::UserCmdBatch { cmds: vec![older] });
                    break;
                };
                replay_gap = Some(replay_gap.map_or(older.cmd_seq, |previous| {
                    if sequence_is_newer(older.cmd_seq, previous) {
                        older.cmd_seq
                    } else {
                        previous
                    }
                }));
                self.outbound.push_front(qf_protocol::UserCmdBatch {
                    cmds: vec![merge_usercmds(older, newer)],
                });
            }
            self.queued_cmd_seq = batch.cmds.last().map(|cmd| cmd.cmd_seq);
            self.outbound.push_back(batch);
        }
        Ok(replay_gap)
    }

    fn next_usercmd_body(&self) -> Option<UnreliableBody> {
        let mut cmds = Vec::new();
        if !self.outbound.is_empty() {
            let fresh_count = self.outbound.len().min(4);
            let redundant_count = (4 - fresh_count).min(3).min(self.recent_usercmds.len());
            let redundant_start = self.recent_usercmds.len() - redundant_count;
            cmds.extend(self.recent_usercmds.iter().skip(redundant_start).cloned());
            for batch in self.outbound.iter().take(fresh_count) {
                cmds.extend(batch.cmds.iter().cloned());
            }
        } else if self.redundant_tail > 0 {
            let emitted_tail = 4 - usize::from(self.redundant_tail);
            let skip = emitted_tail.min(self.recent_usercmds.len().saturating_sub(1));
            cmds.extend(self.recent_usercmds.iter().skip(skip).cloned());
        } else {
            return None;
        }
        if cmds.is_empty() {
            return None;
        }
        debug_assert!(cmds.len() <= 4);
        Some(UnreliableBody::UserCmdBatch(qf_protocol::UserCmdBatch {
            cmds,
        }))
    }

    fn confirm_transmit(&mut self, socket_handoff: bool) {
        let included_usercmd = std::mem::take(&mut self.pending_usercmd_handoff);
        let fresh_count = std::mem::take(&mut self.pending_usercmd_count);
        if !included_usercmd || !socket_handoff {
            return;
        }
        if fresh_count > 0 {
            let mut last_handed_off = None;
            for _ in 0..fresh_count {
                let Some(batch) = self.outbound.pop_front() else {
                    break;
                };
                for cmd in batch.cmds {
                    last_handed_off = Some(cmd.cmd_seq);
                    self.recent_usercmds.push_back(cmd);
                    if self.recent_usercmds.len() > 4 {
                        self.recent_usercmds.pop_front();
                    }
                }
            }
            if let Some(sequence) = last_handed_off {
                self.last_handed_off_cmd_seq = Some(sequence);
            }
            if self.outbound.is_empty() {
                self.redundant_tail = 3;
            }
        } else {
            self.redundant_tail = self.redundant_tail.saturating_sub(1);
        }
    }

    fn poll_timeout(&self) -> Option<MonoTime> {
        if !self.outbound.is_empty()
            || self.redundant_tail > 0
            || !self.snapshots.is_empty()
            || !self.reliable.is_empty()
        {
            return Some(self.last_now);
        }
        let idle = self.last_receive.checked_add(Duration::from_secs(10));
        match (self.endpoint.poll_timeout(), idle) {
            (Some(a), Some(b)) => Some(if a.0 <= b.0 { a } else { b }),
            (Some(a), None) => Some(a),
            (None, b) => b,
        }
    }
}
fn server_content_spec(
    message: S2CReliable,
    welcome_slot: SlotId,
) -> Result<ServerContentSpec, ConnectionError> {
    let S2CReliable::ServerData {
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
    } = message
    else {
        return Err(ConnectionError::InvalidServerData(
            "expected ServerData".into(),
        ));
    };
    if local_slot.as_u8() != welcome_slot.as_u8() {
        return Err(ConnectionError::InvalidServerData(
            "ServerData local slot differs from Welcome".into(),
        ));
    }
    let spec = ServerContentSpec {
        spawn_count,
        gametype,
        flags,
        map_name,
        map_entry: normalize_map_entry(&map_entry),
        map_sha256,
        content_manifest,
        content_http_url,
        server_info,
        max_clients,
        local_slot,
        options_schema,
    };
    validate_content_spec(&spec)?;
    Ok(spec)
}

fn missing_required_paks(
    spec: &ServerContentSpec,
    resources: &ClientResources,
) -> Result<VecDeque<qf_protocol::PakDescriptor>, ConnectionError> {
    let assets = resources.assets.as_ref().ok_or_else(|| {
        ConnectionError::Content(ContentError::InvalidSpec(
            "asset manager already consumed".into(),
        ))
    })?;
    let mut missing = VecDeque::new();
    for descriptor in &spec.content_manifest {
        let mounted = assets.vfs().pak_by_sha256(&descriptor.sha256);
        if let Some(pak) = mounted {
            if pak.size_bytes != descriptor.size_bytes {
                return Err(ConnectionError::Content(ContentError::WrongPack(
                    descriptor.pak_name.clone(),
                )));
            }
        } else if spec.flags.pure || descriptor.required {
            missing.push_back(descriptor.clone());
        }
    }
    Ok(missing)
}

fn advance_awaiting(
    mut conn: ClientConn<AwaitingServerData>,
    now: MonoTime,
    resources: &mut ClientResources,
) -> Result<ClientPhase, ConnectionError> {
    if now.0 < conn.state.core.last_now.0 {
        return Err(ConnectionError::ClockRegression);
    }
    conn.state.core.last_now = now;
    if let Some(message) = conn.state.core.disconnected.clone() {
        return Err(ConnectionError::Disconnected(message));
    }
    if conn.state.core.timed_out
        || now.saturating_sub(conn.state.core.last_receive) >= Duration::from_secs(10)
    {
        return Err(ConnectionError::Timeout);
    }
    let mut server_data = None;
    let mut retained = VecDeque::new();
    while let Some(message) = conn.state.core.reliable.pop_front() {
        if matches!(message, S2CReliable::ServerData { .. }) {
            if server_data.is_some() {
                return Err(ConnectionError::InvalidServerData(
                    "duplicate ServerData".into(),
                ));
            }
            server_data = Some(message);
        } else {
            retained.push_back(message);
        }
    }
    conn.state.core.reliable = retained;
    let Some(message) = server_data else {
        return Ok(ClientPhase::AwaitingServerData(conn));
    };
    let spec = server_content_spec(message, conn.state.core.slot)?;
    let missing = missing_required_paks(&spec, resources)?;
    if missing.is_empty() {
        Ok(ClientPhase::Loading(ClientConn {
            state: Loading {
                core: conn.state.core,
                spec,
            },
        }))
    } else {
        if conn.state.core.config.no_downloads || spec.content_http_url.is_none() {
            return Err(ConnectionError::MissingContent);
        }
        let base_url = spec.content_http_url.as_deref().unwrap_or_default();
        if !base_url.starts_with("http://")
            || base_url.bytes().any(|b| b.is_ascii_control() || b == b' ')
        {
            return Err(ConnectionError::Content(ContentError::InvalidSpec(
                "invalid content HTTP URL".into(),
            )));
        }
        Ok(ClientPhase::DownloadingContent(ClientConn {
            state: DownloadingContent {
                core: conn.state.core,
                spec,
                missing,
                waiting_request: None,
                progress: None,
            },
        }))
    }
}

fn advance_download(
    conn: ClientConn<DownloadingContent>,
    now: MonoTime,
    resources: &mut ClientResources,
) -> Result<ClientPhase, ConnectionError> {
    let mut state = conn.state;
    if now.0 < state.core.last_now.0 {
        return Err(ConnectionError::ClockRegression);
    }
    state.core.last_now = now;
    if let Some(message) = state.core.disconnected.clone() {
        return Err(ConnectionError::Disconnected(message));
    }
    if state.core.timed_out
        || now.saturating_sub(state.core.last_receive) >= Duration::from_secs(10)
    {
        return Err(ConnectionError::Timeout);
    }
    if let Some(id) = state.waiting_request {
        if let Some((progress_id, progress)) = resources.progress
            && progress_id == id
            && let Some(pak) = state.missing.front()
        {
            state.progress = Some((pak.pak_name.clone(), progress, 1, state.missing.len()));
        }
        if let Some(result) = resources.take_completion(id) {
            let path = result?;
            let descriptor = state.missing.front().ok_or_else(|| {
                ConnectionError::InvalidServerData(
                    "download completed without a requested pack".into(),
                )
            })?;
            let assets = resources.assets.as_mut().ok_or_else(|| {
                ConnectionError::Content(ContentError::InvalidSpec(
                    "asset manager already consumed".into(),
                ))
            })?;
            assets.mount_pk3(&path).map_err(|_| {
                ConnectionError::Content(ContentError::WrongPack(descriptor.pak_name.clone()))
            })?;
            let mounted = assets
                .vfs()
                .pak_by_sha256(&descriptor.sha256)
                .ok_or_else(|| {
                    ConnectionError::Content(ContentError::WrongPack(descriptor.pak_name.clone()))
                })?;
            if mounted.size_bytes != descriptor.size_bytes {
                return Err(ConnectionError::Content(ContentError::WrongPack(
                    descriptor.pak_name.clone(),
                )));
            }
            state.missing.pop_front();
            state.waiting_request = None;
            state.progress = None;
        }
    }
    if state.missing.is_empty() {
        let DownloadingContent { core, spec, .. } = state;
        return Ok(ClientPhase::Loading(ClientConn {
            state: Loading { core, spec },
        }));
    }
    if state.waiting_request.is_none() {
        let descriptor = state
            .missing
            .front()
            .expect("missing queue checked")
            .clone();
        let url = state
            .spec
            .content_http_url
            .clone()
            .ok_or(ConnectionError::MissingContent)?;
        let directory = state
            .core
            .config
            .downloads_dir
            .clone()
            .unwrap_or_else(|| PathBuf::from("downloads"));
        let id = resources.issue_download(
            url,
            descriptor,
            state.core.client_id,
            state.core.token,
            directory,
        )?;
        state.waiting_request = Some(id);
    }
    Ok(ClientPhase::DownloadingContent(ClientConn { state }))
}
fn advance_loading(
    mut conn: ClientConn<Loading>,
    now: MonoTime,
    resources: &mut ClientResources,
) -> Result<ClientPhase, ConnectionError> {
    if now.0 < conn.state.core.last_now.0 {
        return Err(ConnectionError::ClockRegression);
    }
    conn.state.core.last_now = now;
    if let Some(message) = conn.state.core.disconnected.clone() {
        return Err(ConnectionError::Disconnected(message));
    }
    if conn.state.core.timed_out
        || now.saturating_sub(conn.state.core.last_receive) >= Duration::from_secs(10)
    {
        return Err(ConnectionError::Timeout);
    }
    let assets = resources.assets.take().ok_or_else(|| {
        ConnectionError::Content(ContentError::InvalidSpec(
            "asset manager already consumed".into(),
        ))
    })?;
    let preloaded = resources.preloaded.take();
    let verified = verify_server_content(
        &conn.state.spec,
        conn.state.core.client_id,
        conn.state.core.token,
        assets,
        preloaded,
    )
    .map_err(ConnectionError::Content)?;
    conn.send_begin(verified)
        .map(ClientPhase::ReadyForFirstSnap)
}

fn role_from_world(world: &AuthoritativeWorldState, camera: SpectatorMode) -> RoleState {
    if world.local_player.team == Team::Spectator {
        RoleState::Spectating(camera)
    } else {
        RoleState::Playing {
            alive: world.local_player.alive,
            can_shoot: world.local_player.can_shoot,
        }
    }
}

fn advance_first_snapshot(
    conn: ClientConn<ReadyForFirstSnap>,
    now: MonoTime,
) -> Result<ClientPhase, ConnectionError> {
    let mut state = conn.state;
    if now.0 < state.core.last_now.0 {
        return Err(ConnectionError::ClockRegression);
    }
    state.core.last_now = now;
    if let Some(message) = state.core.disconnected.clone() {
        return Err(ConnectionError::Disconnected(message));
    }
    if state.core.timed_out
        || now.saturating_sub(state.core.last_receive) >= Duration::from_secs(10)
    {
        return Err(ConnectionError::Timeout);
    }
    while let Some(packet) = state.core.snapshots.pop_front() {
        match state.history.apply(&packet) {
            world::ApplySnapshot::Stale => {}
            world::ApplySnapshot::NeedFullSnapshot => {
                if !state.core.full_snapshot_requested && !state.core.full_snapshot_retry_pending {
                    state.core.full_snapshot_retry_pending = true;
                    state.metrics.baseline_fallback_count =
                        state.metrics.baseline_fallback_count.saturating_add(1);
                }
                retry_full_snapshot_request(&mut state.core)?;
            }
            world::ApplySnapshot::Applied(world) => {
                state.core.tick = world.server_tick;
                state.interp.push(now, &world);
                if packet.base_tick.is_none() {
                    state.core.full_snapshot_requested = false;
                    state.core.full_snapshot_retry_pending = false;
                    let ReadyForFirstSnap {
                        core,
                        spec,
                        content,
                        history,
                        interp,
                        metrics,
                        options_values,
                        server_info,
                        prints,
                        effects,
                        camera,
                    } = state;
                    let role = role_from_world(&world, camera);
                    let prediction = ClientPrediction::new(&world.local_player, role);
                    let presented_visibility =
                        initial_presented_visibility(&world, &content.candidate_lump_indices);
                    let mut active = Active {
                        core,
                        spec,
                        content,
                        world,
                        history,
                        interp,
                        presentation: None,
                        prediction,
                        metrics,
                        options_values,
                        server_info,
                        prints,
                        effects,
                        accumulator: Duration::ZERO,
                        next_cmd_seq: 0,
                        local_tick: 0,
                        recording_discontinuity_pending: false,
                        camera,
                        initial_visibility_pending: true,
                        presented_visibility,
                        local_presentation_from: None,
                        local_presentation_to: None,
                        shot_echo_credits: VecDeque::with_capacity(MAX_SHOT_ECHO_CREDITS),
                        pending_shot_preview: None,
                        action_edge_intents: VecDeque::with_capacity(MAX_ACTION_EDGE_INTENTS),
                        input_reset_pending: false,
                    };
                    active.next_cmd_seq = active.world.acked_cmd_seq.wrapping_add(1);
                    active.local_tick = active.world.server_tick;
                    let initial_pose = presentation_pose(&active.prediction);
                    active.local_presentation_from = Some(initial_pose);
                    active.local_presentation_to = Some(initial_pose);
                    active.presentation = active.interp.sample(now);
                    return Ok(ClientPhase::Active(ClientConn { state: active }));
                }
            }
        }
    }
    retry_full_snapshot_request(&mut state.core)?;
    Ok(ClientPhase::ReadyForFirstSnap(ClientConn { state }))
}
fn advance_active(
    mut conn: ClientConn<Active>,
    now: MonoTime,
) -> Result<ClientPhase, ConnectionError> {
    if now.0 < conn.state.core.last_now.0 {
        return Err(ConnectionError::ClockRegression);
    }
    conn.state.core.last_now = now;
    if let Some(message) = conn.state.core.disconnected.clone() {
        return Err(ConnectionError::Disconnected(message));
    }
    if conn.state.core.timed_out
        || now.saturating_sub(conn.state.core.last_receive) >= Duration::from_secs(10)
    {
        return Err(ConnectionError::Timeout);
    }
    process_active_reliable(&mut conn.state, now)?;
    let _ = process_active_snapshots(&mut conn.state, now)?;
    conn.state.presentation = conn.state.interp.sample(now);
    Ok(ClientPhase::Active(conn))
}
fn catchup_weapon(first: &PlayerInput, tick_index: usize, fire_held: bool) -> PlayerInput {
    if tick_index == 0 {
        *first
    } else {
        PlayerInput {
            fire: fire_held,
            select: None,
            cycle: 0,
        }
    }
}

fn process_active_reliable(active: &mut Active, now: MonoTime) -> Result<(), ConnectionError> {
    while let Some(message) = active.core.reliable.pop_front() {
        match message {
            S2CReliable::ServerData { spawn_count, .. } => {
                if spawn_count != active.spec.spawn_count {
                    return Err(ConnectionError::GenerationChanged {
                        expected: active.spec.spawn_count,
                        received: spawn_count,
                    });
                }
            }
            S2CReliable::ServerInfoUpdate { changed } => {
                for (key, value) in changed {
                    if value.is_empty() {
                        active.server_info.remove(&key);
                    } else {
                        active.server_info.insert(key, value);
                    }
                }
            }
            S2CReliable::OptionsStatus { values } => {
                active.options_values = values.into_iter().collect();
            }
            S2CReliable::ServerPrint { kind, text } => {
                if active.prints.len() == MAX_PRINTS {
                    active.prints.pop_front();
                }
                active.prints.push_back((kind, text));
            }
            S2CReliable::Events {
                server_tick,
                events,
            } => {
                for event in events {
                    apply_net_event_with_echo(
                        &mut active.effects,
                        event,
                        NetEventContext {
                            local_slot: usize::from(active.spec.local_slot.as_u8()),
                            server_tick,
                            now,
                            shot_echo_credits: &mut active.shot_echo_credits,
                            presented_visibility: &mut active.presented_visibility,
                            emit_visibility_changes: !active.initial_visibility_pending,
                        },
                    );
                }
            }
        }
    }
    Ok(())
}
#[cfg(test)]
fn apply_net_event(
    output: &mut SessionStepOutput,
    event: NetGameEvent,
    local_slot: usize,
    server_tick: u32,
    presented_visibility: &mut BTreeMap<u16, (bool, u32, bool)>,
    emit_visibility_changes: bool,
) {
    let mut shot_echo_credits = VecDeque::new();
    apply_net_event_with_echo(
        output,
        event,
        NetEventContext {
            local_slot,
            server_tick,
            now: MonoTime::ZERO,
            shot_echo_credits: &mut shot_echo_credits,
            presented_visibility,
            emit_visibility_changes,
        },
    );
}

struct NetEventContext<'a> {
    local_slot: usize,
    server_tick: u32,
    now: MonoTime,
    shot_echo_credits: &'a mut VecDeque<ShotEchoCredit>,
    presented_visibility: &'a mut BTreeMap<u16, (bool, u32, bool)>,
    emit_visibility_changes: bool,
}

fn apply_net_event_with_echo(
    output: &mut SessionStepOutput,
    event: NetGameEvent,
    context: NetEventContext<'_>,
) {
    match event {
        NetGameEvent::Weapon(event) => {
            if !consume_local_shot_echo(
                context.shot_echo_credits,
                &event,
                context.local_slot,
                context.server_tick,
                context.now,
            ) {
                output.events.weapons.push(event);
            }
        }
        NetGameEvent::Trigger(event) => {
            output.events.triggers.push(event);
        }
        NetGameEvent::Pmove {
            actor,
            kind,
            origin,
        } => {
            output
                .events
                .attributed_movement
                .push(AttributedMovementEvent {
                    actor: usize::from(actor.as_u8()),
                    kind,
                    origin,
                });
        }
        NetGameEvent::VictimDamage {
            victim,
            applied_damage,
        } => {
            output.combat_feedback.push(CombatFeedback::VictimDamage {
                victim: usize::from(victim.as_u8()),
                applied_damage,
            });
        }
        NetGameEvent::HitConfirm {
            attacker,
            victim,
            applied_damage,
        } => {
            output.combat_feedback.push(CombatFeedback::HitConfirm {
                attacker: usize::from(attacker.as_u8()),
                victim: usize::from(victim.as_u8()),
                applied_damage,
            });
        }
        NetGameEvent::Pickup { event, origin } => {
            let (pickup, visible) = match &event {
                qf_sim::combat::pickups::PickupEvent::PickedUp { pickup, .. } => (*pickup, false),
                qf_sim::combat::pickups::PickupEvent::Respawned { pickup, .. } => (*pickup, true),
            };
            if let Ok(index) = u16::try_from(pickup) {
                let previous = context.presented_visibility.get(&index).copied();
                let applies = match previous {
                    None => true,
                    Some((_, tick, from_snapshot)) => {
                        qf_protocol::sequence_is_newer(context.server_tick, tick)
                            || (context.server_tick == tick && !from_snapshot)
                    }
                };
                if applies {
                    if context.emit_visibility_changes
                        && (previous
                            .is_some_and(|(previous_visible, _, _)| previous_visible != visible)
                            || previous.is_none() && visible)
                    {
                        output.events.visibility.push((usize::from(index), visible));
                    }
                    context
                        .presented_visibility
                        .insert(index, (visible, context.server_tick, false));
                }
            }
            output.events.pickup_events.push(event);
            output
                .events
                .pickup_sounds
                .push(qf_sim::sound::sound_for_pickup_event(
                    &event,
                    origin,
                    context.local_slot,
                ));
        }
        NetGameEvent::Sound(event) => output.events.sounds.push(event),
        NetGameEvent::Explosion { origin } => output.explosions.push(origin),
        NetGameEvent::KillFeed {
            attacker,
            victim,
            weapon,
        } => output.kills.push(crate::session::types::KillFeedEntry {
            attacker: attacker.map(|slot| usize::from(slot.as_u8())),
            victim: usize::from(victim.as_u8()),
            weapon,
        }),
        NetGameEvent::Announcement { text } => output.announcements.push(text),
    }
}

fn append_presented_visibility(
    output: &mut Vec<(usize, bool)>,
    presented: &BTreeMap<u16, (bool, u32, bool)>,
) {
    output.extend(
        presented
            .iter()
            .map(|(index, (visible, _, _))| (usize::from(*index), *visible)),
    );
}

fn initial_presented_visibility(
    world: &AuthoritativeWorldState,
    candidate_lump_indices: &[usize],
) -> BTreeMap<u16, (bool, u32, bool)> {
    let mut presented: BTreeMap<_, _> = candidate_lump_indices
        .iter()
        .filter_map(|&index| u16::try_from(index).ok())
        .map(|index| (index, (false, world.server_tick, true)))
        .collect();
    for (&index, &visible) in &world.visibility {
        presented.insert(index, (visible, world.server_tick, true));
    }
    presented
}
fn reconcile_presented_visibility(
    output: &mut Vec<(usize, bool)>,
    presented: &mut BTreeMap<u16, (bool, u32, bool)>,
    authoritative: &BTreeMap<u16, bool>,
    server_tick: u32,
    emit_changes: bool,
) {
    for (&index, &visible) in authoritative {
        match presented.get(&index).copied() {
            Some((_, tick, _)) if qf_protocol::sequence_is_newer(tick, server_tick) => {}
            Some((previous, _, _)) => {
                if emit_changes && previous != visible {
                    output.push((usize::from(index), visible));
                }
                presented.insert(index, (visible, server_tick, true));
            }
            None => {
                if emit_changes && visible {
                    output.push((usize::from(index), true));
                }
                presented.insert(index, (visible, server_tick, true));
            }
        }
    }
}

fn project_loadout(
    schema: &[qf_protocol::GametypeOptionDef],
    values: &BTreeMap<String, String>,
) -> crate::session::Loadout {
    let mut loadout = crate::session::Loadout::default();
    for option in schema {
        let value = values
            .get(&option.id)
            .or_else(|| values.get(&option.command));
        let Some(value) = value else {
            continue;
        };
        match option.command.as_str() {
            "primary" => {
                let mut selected = value.split_ascii_whitespace();
                let (Some(first), Some(second), None) =
                    (selected.next(), selected.next(), selected.next())
                else {
                    continue;
                };
                if let Some(pair) = crate::session::Loadout::PRIMARY_PAIRS.iter().find(|pair| {
                    (pair[0] == first && pair[1] == second)
                        || (pair[0] == second && pair[1] == first)
                }) {
                    loadout.primary = if pair[0] == first {
                        *pair
                    } else {
                        [pair[1], pair[0]]
                    };
                }
            }
            "secondary" if crate::session::Loadout::is_valid_secondary(value) => {
                loadout.secondary = crate::session::Loadout::SECONDARIES
                    .iter()
                    .copied()
                    .find(|weapon| *weapon == value)
                    .unwrap_or(loadout.secondary);
            }
            "carrier" | "carrier_pref" => {
                if matches!(value.as_str(), "on" | "1" | "true" | "yes") {
                    loadout.carrier_pref = true;
                } else if matches!(value.as_str(), "off" | "0" | "false" | "no") {
                    loadout.carrier_pref = false;
                }
            }
            _ => {}
        }
    }
    loadout
}
fn process_active_snapshots(active: &mut Active, now: MonoTime) -> Result<bool, ConnectionError> {
    let mut discontinuity = false;
    while let Some(packet) = active.core.snapshots.pop_front() {
        if packet.spawn_count != active.spec.spawn_count {
            return Err(ConnectionError::GenerationChanged {
                expected: active.spec.spawn_count,
                received: packet.spawn_count,
            });
        }
        match active.history.apply(&packet) {
            world::ApplySnapshot::Stale => {}
            world::ApplySnapshot::NeedFullSnapshot => {
                if !active.core.full_snapshot_requested && !active.core.full_snapshot_retry_pending
                {
                    active.core.full_snapshot_retry_pending = true;
                    active.metrics.baseline_fallback_count =
                        active.metrics.baseline_fallback_count.saturating_add(1);
                }
                retry_full_snapshot_request(&mut active.core)?;
            }
            world::ApplySnapshot::Applied(world) => {
                if world.local_player.team != Team::Spectator {
                    active.camera = SpectatorMode::FreeFly;
                }
                reconcile_presented_visibility(
                    &mut active.effects.events.visibility,
                    &mut active.presented_visibility,
                    &world.visibility,
                    world.server_tick,
                    !active.initial_visibility_pending,
                );
                active.core.tick = world.server_tick;
                active.core.full_snapshot_requested = false;
                active.core.full_snapshot_retry_pending = false;
                let mover_poses = visible_mover_poses(&world);
                let map = Arc::clone(&active.content.map);
                let bsp_world = BspWorld::new(&map.bsp);
                let collision = MoverWorld::new(&bsp_world, map.bsp.as_ref(), &mover_poses);
                let role = role_from_world(&world, active.camera);
                let role_changed = active.prediction.role() != role;
                let authoritative_discontinuity = world.local_player.teleport_seq
                    != active.world.local_player.teleport_seq
                    || world.local_player.alive != active.world.local_player.alive
                    || world.local_player.team != active.world.local_player.team;
                if world.local_player.alive != active.world.local_player.alive
                    || world.local_player.team != active.world.local_player.team
                {
                    active.input_reset_pending = true;
                }

                if role_changed {
                    active.shot_echo_credits.clear();
                }
                let previous_state = active.prediction.walk_state();
                let previous_teleport_seq = active.prediction.teleport_seq();
                let was_walking = active.prediction.is_walking();
                let reconcile = active.prediction.reconcile(
                    &collision,
                    &world.local_player,
                    world.acked_cmd_seq,
                    role,
                )?;
                invalidate_stale_shot_preview(active);
                if reconcile.error_dist > 0.001 {
                    active.metrics.correction_count =
                        active.metrics.correction_count.saturating_add(1);
                    active.metrics.max_error_dist =
                        active.metrics.max_error_dist.max(reconcile.error_dist);
                }
                active.effects.view_rewritten |= reconcile.view_rewritten;
                if reconcile.error_dist > 0.001
                    || reconcile.view_rewritten
                    || authoritative_discontinuity
                {
                    reset_local_presentation(active);
                }
                let current_state = active.prediction.walk_state();
                let current_teleport_seq = active.prediction.teleport_seq();
                let snapshot_discontinuity = reconcile_breaks_recording(
                    previous_state,
                    current_state,
                    previous_teleport_seq,
                    current_teleport_seq,
                    reconcile,
                    was_walking,
                    active.prediction.is_walking(),
                );
                discontinuity |= snapshot_discontinuity;
                active.recording_discontinuity_pending |= snapshot_discontinuity;
                active.interp.push(now, &world);
                active.world = world;
            }
        }
    }
    retry_full_snapshot_request(&mut active.core)?;
    active.presentation = active.interp.sample(now);
    Ok(discontinuity)
}

fn reconcile_breaks_recording(
    previous_state: Option<PmoveState>,
    current_state: Option<PmoveState>,
    previous_teleport_seq: u8,
    current_teleport_seq: u8,
    reconcile: crate::session::predict::ReconcileResult,
    was_walking: bool,
    is_walking: bool,
) -> bool {
    reconcile.error_dist > 0.0
        || reconcile.view_rewritten
        || previous_teleport_seq != current_teleport_seq
        || previous_state != current_state
        || (was_walking && !is_walking)
}

fn flush_generation_recording(recorder: &mut MovementRecorder, error: &ConnectionError) {
    if matches!(error, ConnectionError::GenerationChanged { .. }) && recorder.is_recording() {
        let event = recorder.stop_recording();
        tracing::info!(?event, "recording flushed after server generation changed");
    }
}
fn bounded_accumulator(accumulator: Duration, elapsed: Duration) -> Duration {
    let tick_nanos = FIXED_TICK.as_nanos();
    let remainder = Duration::from_nanos((accumulator.as_nanos() % tick_nanos) as u64);
    remainder.saturating_add(elapsed.min(MAX_CATCH_UP))
}

fn visible_mover_poses(world: &AuthoritativeWorldState) -> Vec<MoverPose> {
    world
        .movers
        .iter()
        .filter(|(entity, _)| {
            world.movers.contains_key(*entity)
                && world
                    .visibility
                    .get(&u16::try_from(**entity).unwrap_or(u16::MAX))
                    != Some(&false)
        })
        .map(|(_, mover)| *mover)
        .collect()
}

fn apply_local_player_prediction(
    player: &mut SessionPlayer,
    prediction: &ClientPrediction,
    predicted_angles: [f32; 3],
) {
    player.origin = prediction.origin();
    player.yaw = predicted_angles[1];
    player.pitch = predicted_angles[0];
}

fn update_camera_role(active: &mut Active) {
    let role = role_from_world(&active.world, active.camera);
    let role_changed = active.prediction.role() != role;
    if role_changed {
        cancel_pending_shot_preview(active);
        active.shot_echo_credits.clear();
        active.action_edge_intents.clear();
    }
    active.effects.view_rewritten |= active.prediction.set_role_and_report_view_rewrite(role);
    if role_changed {
        reset_local_presentation(active);
    }
}

fn project_roster(active: &Active) -> Vec<SessionRosterEntry> {
    let mut roster: Vec<_> = active
        .world
        .players
        .values()
        .map(|player| {
            let slot = usize::from(player.slot.as_u8());
            SessionRosterEntry {
                slot,
                name: player
                    .name
                    .clone()
                    .unwrap_or_else(|| format!("PLAYER {slot}")),
                team: player.team,
                alive: player.alive,
                ready: player.ready,
                is_bot: player.is_bot,
                is_carrier: player.is_carrier,
                is_local: slot == usize::from(active.spec.local_slot.as_u8()),
            }
        })
        .collect();
    let local = &active.world.local_player;
    let local_slot = usize::from(active.spec.local_slot.as_u8());
    if !roster.iter().any(|entry| entry.is_local) {
        roster.push(SessionRosterEntry {
            slot: local_slot,
            name: active.core.config.name.clone(),
            team: local.team,
            alive: local.alive,
            ready: local.is_ready,
            is_bot: false,
            is_carrier: false,
            is_local: true,
        });
    }
    roster.sort_by_key(|entry| entry.slot);
    roster
}

fn presentation_pose(prediction: &ClientPrediction) -> PresentationPose {
    let (eye, angles) = prediction.view();
    PresentationPose { eye, angles }
}

fn reset_local_presentation(active: &mut Active) {
    let pose = presentation_pose(&active.prediction);
    active.local_presentation_from = Some(pose);
    active.local_presentation_to = Some(pose);
}

fn interpolated_local_presentation(active: &Active) -> PresentationPose {
    let from = active
        .local_presentation_from
        .unwrap_or_else(|| presentation_pose(&active.prediction));
    let to = active.local_presentation_to.unwrap_or(from);
    let alpha = (active.accumulator.as_nanos() as f64 / FIXED_TICK.as_nanos() as f64)
        .clamp(0.0, 1.0) as f32;
    let from_eye = Vec3::from_array(from.eye);
    let to_eye = Vec3::from_array(to.eye);
    let angles = std::array::from_fn(|index| {
        interpolate_client_angle(from.angles[index], to.angles[index], alpha)
    });
    PresentationPose {
        eye: (from_eye + (to_eye - from_eye) * alpha).to_array(),
        angles,
    }
}

fn interpolate_client_angle(from: f32, to: f32, alpha: f32) -> f32 {
    let delta = (to - from + 180.0).rem_euclid(360.0) - 180.0;
    from + delta * alpha
}

fn cancel_pending_shot_preview(active: &mut Active) {
    if active.pending_shot_preview.take().is_some() {
        active
            .shot_echo_credits
            .retain(|credit| !credit.speculative);
    }
}

fn pending_shot_preview_is_valid(active: &Active) -> bool {
    let Some(preview) = active.pending_shot_preview else {
        return true;
    };
    if active.input_reset_pending
        || preview.command_seq != active.next_cmd_seq
        || !matches!(
            active.prediction.role(),
            RoleState::Playing {
                alive: true,
                can_shoot: true
            }
        )
    {
        return false;
    }
    let Some(mut inventory) = active.prediction.inventory().cloned() else {
        return false;
    };
    let mut input = preview.input;
    advance_shooter_weapon(&mut inventory, &mut input, FIXED_TICK.as_millis() as u32)
        == Some(preview.weapon)
}

fn invalidate_stale_shot_preview(active: &mut Active) {
    if active.pending_shot_preview.is_some() && !pending_shot_preview_is_valid(active) {
        cancel_pending_shot_preview(active);
    }
}

fn add_shot_echo_credit(
    active: &mut Active,
    weapon: WeaponId,
    kind: ShotEchoKind,
    now: MonoTime,
    speculative: bool,
) {
    if active.shot_echo_credits.len() == MAX_SHOT_ECHO_CREDITS {
        active.shot_echo_credits.pop_front();
    }
    active.shot_echo_credits.push_back(ShotEchoCredit {
        weapon,
        kind,
        server_tick: active.world.server_tick,
        emitted_at: now,
        speculative,
    });
}

fn append_local_shot_events(
    active: &mut Active,
    weapon: WeaponId,
    now: MonoTime,
    speculative: bool,
    angles: [f32; 3],
    output: &mut Vec<WeaponEvent>,
) {
    let view_height = active
        .prediction
        .pmove_state()
        .map_or(30.0, |state| state.view_height);
    let origin = qf_sim::combat::firing::muzzle(active.prediction.origin(), view_height);
    let direction = ViewAngles::from_array(angles).forward();
    let player = usize::from(active.spec.local_slot.as_u8());
    output.push(WeaponEvent::Fired {
        player,
        weapon,
        origin,
        direction,
    });
    add_shot_echo_credit(active, weapon, ShotEchoKind::Fired, now, speculative);

    if matches!(
        weapon,
        WeaponId::Electrobolt | WeaponId::Instagun | WeaponId::Machinegun
    ) {
        // Machinegun spread and player impacts remain server-only; this is a visual world trace.
        let end = origin + direction * weapon.def().ray_range;
        let movers = visible_mover_poses(&active.world);
        let map = Arc::clone(&active.content.map);
        let bsp = BspWorld::new(&map.bsp);
        let trace = MoverWorld::new(&bsp, map.bsp.as_ref(), &movers).trace(
            origin,
            Vec3::ZERO,
            Vec3::ZERO,
            end,
            qf_sim::movement::pmove::CONTENTS_SOLID,
        );
        output.push(WeaponEvent::Tracer {
            player,
            weapon,
            from: origin,
            to: trace.end_position,
        });
        add_shot_echo_credit(active, weapon, ShotEchoKind::Tracer, now, speculative);
    }
}

fn preview_local_shot(
    active: &mut Active,
    input: PlayerInput,
    view_angles: ViewAngles,
    now: MonoTime,
    output: &mut Vec<WeaponEvent>,
) {
    if let Some(pending) = active.pending_shot_preview
        && pending.input == input
        && pending_shot_preview_is_valid(active)
    {
        return;
    }
    if active.pending_shot_preview.is_some() {
        cancel_pending_shot_preview(active);
    }
    if !matches!(
        active.prediction.role(),
        RoleState::Playing {
            alive: true,
            can_shoot: true
        }
    ) {
        cancel_pending_shot_preview(active);
        return;
    }
    let Some(mut inventory) = active.prediction.inventory().cloned() else {
        cancel_pending_shot_preview(active);
        return;
    };
    let mut preview_input = input;
    if let Some(weapon) = advance_shooter_weapon(
        &mut inventory,
        &mut preview_input,
        FIXED_TICK.as_millis() as u32,
    ) {
        active.pending_shot_preview = Some(PendingShotPreview {
            weapon,
            input,
            command_seq: active.next_cmd_seq,
        });
        append_local_shot_events(active, weapon, now, true, view_angles.to_array(), output);
    }
}

fn retain_action_edge_intent(active: &mut Active, intent: ActionEdgeIntent) {
    if active.action_edge_intents.len() == MAX_ACTION_EDGE_INTENTS {
        if let Some(last) = active.action_edge_intents.back_mut() {
            last.sequence = intent.sequence;
            last.jump |= intent.jump;
            last.special |= intent.special;
            return;
        }
        active.action_edge_intents.pop_front();
    }
    active.action_edge_intents.push_back(intent);
}

fn action_edge_handoff_complete(active: &mut Active) -> (bool, bool) {
    let Some(handed_off) = active.core.last_handed_off_cmd_seq else {
        return (false, false);
    };
    let mut accepted = (false, false);
    while active.action_edge_intents.front().is_some_and(|intent| {
        intent.sequence == handed_off || sequence_is_newer(handed_off, intent.sequence)
    }) {
        if let Some(intent) = active.action_edge_intents.pop_front() {
            accepted.0 |= intent.jump;
            accepted.1 |= intent.special;
        }
    }
    accepted
}

fn echo_tick_matches(credit_tick: u32, event_tick: u32) -> bool {
    let delta = event_tick.wrapping_sub(credit_tick);
    let distance = if delta < 0x8000_0000 {
        delta
    } else {
        0_u32.wrapping_sub(delta)
    };
    distance <= SHOT_ECHO_TICK_WINDOW
}

fn consume_local_shot_echo(
    credits: &mut VecDeque<ShotEchoCredit>,
    event: &WeaponEvent,
    local_slot: usize,
    server_tick: u32,
    now: MonoTime,
) -> bool {
    credits.retain(|credit| now.saturating_sub(credit.emitted_at) <= SHOT_ECHO_LIFETIME);
    let (player, weapon, kind) = match event {
        WeaponEvent::Fired { player, weapon, .. } => (*player, *weapon, ShotEchoKind::Fired),
        WeaponEvent::Tracer { player, weapon, .. } => (*player, *weapon, ShotEchoKind::Tracer),
        _ => return false,
    };
    if player != local_slot {
        return false;
    }
    let Some(index) = credits.iter().position(|credit| {
        credit.weapon == weapon
            && credit.kind == kind
            && echo_tick_matches(credit.server_tick, server_tick)
    }) else {
        return false;
    };
    credits.remove(index);
    true
}

fn retry_full_snapshot_request(core: &mut EstablishedCore) -> Result<(), ConnectionError> {
    if !core.full_snapshot_retry_pending || core.full_snapshot_requested {
        return Ok(());
    }
    match core
        .endpoint
        .queue_reliable(&C2SReliable::RequestFullSnapshot)
    {
        Ok(()) => {
            core.full_snapshot_retry_pending = false;
            core.full_snapshot_requested = true;
        }
        Err(qf_protocol::ProtocolError::BufferFull) => {}
        Err(error) => return Err(error.into()),
    }
    Ok(())
}

fn merge_step_output(output: &mut SessionStepOutput, mut additional: SessionStepOutput) {
    output.events.ticks = output.events.ticks.saturating_add(additional.events.ticks);
    output
        .events
        .triggers
        .append(&mut additional.events.triggers);
    output.events.weapons.append(&mut additional.events.weapons);
    output
        .events
        .movement
        .append(&mut additional.events.movement);
    output
        .events
        .attributed_movement
        .append(&mut additional.events.attributed_movement);
    output
        .events
        .visibility
        .append(&mut additional.events.visibility);
    output
        .events
        .pickup_events
        .append(&mut additional.events.pickup_events);
    output
        .events
        .pickup_sounds
        .append(&mut additional.events.pickup_sounds);
    output.events.sounds.append(&mut additional.events.sounds);
    output.recorder_event = additional.recorder_event.or(output.recorder_event.take());
    output.view_rewritten |= additional.view_rewritten;
    output.explosions.append(&mut additional.explosions);
    output.kills.append(&mut additional.kills);
    output
        .combat_feedback
        .append(&mut additional.combat_feedback);
    output.roster = additional.roster;
    output.committed_action_edges.0 |= additional.committed_action_edges.0;
    output.committed_action_edges.1 |= additional.committed_action_edges.1;
    output.input_reset |= additional.input_reset;
    output.announcements.append(&mut additional.announcements);
}

fn drain_active_effects(active: &mut Active) -> SessionStepOutput {
    let mut output = std::mem::take(&mut active.effects);
    output.roster = project_roster(active);
    if active.initial_visibility_pending {
        output.events.visibility.extend(
            active
                .content
                .candidate_lump_indices
                .iter()
                .map(|&index| (index, false)),
        );
        append_presented_visibility(&mut output.events.visibility, &active.presented_visibility);
        active.initial_visibility_pending = false;
    }
    output
}

impl ClientConn<Active> {
    /// Returns the complete predicted local pmove state while in walking mode.
    pub fn local_walk_pmove_state(&self) -> Option<PmoveState> {
        self.state.prediction.walk_state()
    }

    /// Clears an already processed snapshot discontinuity when starting a new segment.
    pub fn clear_pending_recording_discontinuity(&mut self) {
        self.state.recording_discontinuity_pending = false;
    }

    /// Advances fixed-tick prediction, queues commands, and drains effects once.
    pub fn step(
        &mut self,
        now: MonoTime,
        elapsed: Duration,
        walk: WalkCommand,
        take_weapon_input: &mut dyn FnMut() -> PlayerInput,
        recorder: &mut MovementRecorder,
    ) -> Result<StepOutput, ConnectionError> {
        self.step_with_input(
            now,
            elapsed,
            SessionInput::from_walk(walk),
            take_weapon_input,
            recorder,
        )
    }

    /// Advances with explicit tap, held-state, and zero-tick preview input from the frame owner.
    pub fn step_with_input(
        &mut self,
        now: MonoTime,
        elapsed: Duration,
        input: SessionInput,
        take_weapon_input: &mut dyn FnMut() -> PlayerInput,
        recorder: &mut MovementRecorder,
    ) -> Result<StepOutput, ConnectionError> {
        let active = &mut self.state;
        if now.0 < active.core.last_now.0 {
            return Err(ConnectionError::ClockRegression);
        }
        active.core.last_now = now;
        if let Err(error) = process_active_reliable(active, now) {
            flush_generation_recording(recorder, &error);
            return Err(error);
        }
        if let Err(error) = process_active_snapshots(active, now) {
            flush_generation_recording(recorder, &error);
            return Err(error);
        }
        let discontinuity_pending = std::mem::take(&mut active.recording_discontinuity_pending);
        let generation_changed = recorder
            .spawn_count()
            .is_some_and(|recording_spawn| recording_spawn != active.spec.spawn_count);
        let mut recorder_event = if recorder.is_recording()
            && (discontinuity_pending || generation_changed || !active.prediction.is_walking())
        {
            Some(recorder.stop_recording())
        } else {
            None
        };
        let input_reset = std::mem::take(&mut active.input_reset_pending);
        let input = if input_reset {
            cancel_pending_shot_preview(active);
            active.action_edge_intents.clear();
            SessionInput::from_walk(WalkCommand::default())
        } else {
            input
        };
        let role = role_from_world(&active.world, active.camera);
        let role_changed = active.prediction.role() != role;
        if role_changed {
            cancel_pending_shot_preview(active);
            active.shot_echo_credits.clear();
            active.action_edge_intents.clear();
        }
        active.effects.view_rewritten |= active.prediction.set_role_and_report_view_rewrite(role);
        if role_changed {
            reset_local_presentation(active);
        }
        let committed_action_edges = action_edge_handoff_complete(active);
        if recorder.is_recording() && !active.prediction.is_walking() {
            recorder_event = Some(recorder.stop_recording());
        }
        active.accumulator = bounded_accumulator(active.accumulator, elapsed);
        let due = usize::try_from(active.accumulator.as_nanos() / FIXED_TICK.as_nanos())
            .unwrap_or(usize::MAX);
        let ticks = due.min(MAX_CATCH_UP_TICKS);
        let first_weapon = if ticks > 0 {
            Some(if input_reset {
                PlayerInput::default()
            } else {
                take_weapon_input()
            })
        } else {
            None
        };
        let fire_held = input
            .fire_held
            .unwrap_or_else(|| first_weapon.as_ref().is_some_and(|weapon| weapon.fire));
        let movers = visible_mover_poses(&active.world);
        let map = Arc::clone(&active.content.map);
        let bsp_world = BspWorld::new(&map.bsp);
        let collision = MoverWorld::new(&bsp_world, map.bsp.as_ref(), &movers);
        let mut fresh_events = Vec::new();
        let mut fresh_weapons = Vec::new();
        let mut completed_ticks = 0_usize;
        let already_pending_jump = active.action_edge_intents.iter().any(|intent| intent.jump);
        let already_pending_special = active
            .action_edge_intents
            .iter()
            .any(|intent| intent.special);
        let new_action_edges = (
            input.action_edges.0 && !already_pending_jump && !committed_action_edges.0,
            input.action_edges.1 && !already_pending_special && !committed_action_edges.1,
        );
        let mut first_walk = input.walk;
        let mut held_walk = input.held_walk;
        if input.action_edges.0 && !new_action_edges.0 {
            first_walk.up = held_walk.up;
        }
        if input.action_edges.1 && !new_action_edges.1 {
            first_walk.special = held_walk.special;
        }
        if active.world.local_player.team == Team::Spectator
            && matches!(active.camera, SpectatorMode::Chase { .. })
        {
            first_walk = WalkCommand::default();
            held_walk = WalkCommand::default();
        }
        for index in 0..ticks {
            let weapon = first_weapon
                .as_ref()
                .map_or_else(PlayerInput::default, |first| {
                    catchup_weapon(first, index, fire_held)
                });
            let command = qf_protocol::UserCmd {
                cmd_seq: active.next_cmd_seq,
                client_tick: active.local_tick,
                walk: if index == 0 { first_walk } else { held_walk },
                weapon,
            };
            let pre_pose = presentation_pose(&active.prediction);
            let pre_step_pmove_state = recorder
                .is_recording()
                .then(|| active.prediction.walk_state())
                .flatten();
            let tick = match active.prediction.predict(&collision, command) {
                Ok(tick) => tick,
                Err(error) => {
                    if let Some(gap) = active
                        .core
                        .enqueue_prediction_commands(&active.prediction)?
                    {
                        active.prediction.mark_replay_gap(gap);
                    }
                    active.core.tick = active.local_tick;
                    active.effects.events.ticks =
                        active.effects.events.ticks.saturating_add(completed_ticks);
                    active.effects.events.movement.append(&mut fresh_events);
                    active.presentation = active.interp.sample(now);
                    return Err(error.into());
                }
            };
            let post_pose = presentation_pose(&active.prediction);
            active.local_presentation_from = Some(pre_pose);
            active.local_presentation_to = Some(post_pose);
            fresh_events.extend(tick.movement);
            if let Some(fired_weapon) = tick.fired_weapon {
                let preview_matches = index == 0
                    && active.pending_shot_preview.is_some_and(|preview| {
                        preview.weapon == fired_weapon
                            && preview.command_seq == active.next_cmd_seq
                            && first_weapon.is_some_and(|first| preview.input == first)
                    });
                if preview_matches {
                    active.pending_shot_preview = None;
                    for credit in &mut active.shot_echo_credits {
                        if credit.speculative {
                            credit.speculative = false;
                        }
                    }
                } else {
                    cancel_pending_shot_preview(active);
                    let firing_angles = active.prediction.view().1;
                    append_local_shot_events(
                        active,
                        fired_weapon,
                        now,
                        false,
                        firing_angles,
                        &mut fresh_weapons,
                    );
                }
            } else if index == 0 {
                cancel_pending_shot_preview(active);
            }
            if index == 0 && (new_action_edges.0 || new_action_edges.1) {
                let sequence = active.next_cmd_seq;
                retain_action_edge_intent(
                    active,
                    ActionEdgeIntent {
                        sequence,
                        jump: new_action_edges.0,
                        special: new_action_edges.1,
                    },
                );
            }
            if let Some(record) = tick.record
                && let Some(mut shadow) = pre_step_pmove_state
            {
                let shadow_outcome = pmove(
                    &bsp_world,
                    &PmoveRules::default(),
                    &mut shadow,
                    &record.outcome.command,
                );
                let expected = TickResult::from_state(
                    &record.state,
                    &record.outcome.result,
                    record.trigger_events > 0,
                );
                let replayed =
                    TickResult::from_state(&shadow, &shadow_outcome, record.trigger_events > 0);
                if expected != replayed || shadow != record.state {
                    recorder_event = Some(recorder.stop_recording());
                } else {
                    recorder.push_tick(&record);
                }
            }
            active.next_cmd_seq = active.next_cmd_seq.wrapping_add(1);
            active.local_tick = active.local_tick.wrapping_add(1);
            active.accumulator = active.accumulator.saturating_sub(FIXED_TICK);
            completed_ticks = completed_ticks.saturating_add(1);
        }
        if ticks == 0 && !input_reset {
            preview_local_shot(
                active,
                input.preview_weapon,
                input.walk.view_angles,
                now,
                &mut fresh_weapons,
            );
        }
        if let Some(gap) = active
            .core
            .enqueue_prediction_commands(&active.prediction)?
        {
            active.prediction.mark_replay_gap(gap);
        }
        active.core.tick = active.local_tick;
        let mut output = drain_active_effects(active);
        output.recorder_event = recorder_event;
        output.events.ticks = output.events.ticks.saturating_add(ticks);
        output.events.movement.extend(fresh_events);
        output.events.weapons.extend(fresh_weapons);
        output.committed_action_edges = committed_action_edges;
        output.input_reset = input_reset;
        active.presentation = active.interp.sample(now);
        Ok(output)
    }

    /// Returns the active point-in-time presentation snapshot.
    pub fn snapshot(&self) -> SessionSnapshot {
        let active = &self.state;
        let local = &active.world.local_player;
        let interpolated = active.presentation.as_ref();
        let players_wire: Vec<_> = interpolated
            .map(|p| p.players.clone())
            .unwrap_or_else(|| active.world.players.values().cloned().collect());
        let mut players: Vec<SessionPlayer> = players_wire
            .iter()
            .filter_map(|player| {
                let pose = player.pose.as_ref()?;
                Some(SessionPlayer {
                    slot: usize::from(player.slot.as_u8()),
                    name: player
                        .name
                        .clone()
                        .unwrap_or_else(|| format!("PLAYER {}", player.slot.as_u8())),
                    team: player.team,
                    origin: pose.origin,
                    yaw: pose.yaw,
                    pitch: pose.pitch,
                    alive: player.alive,
                    is_local: player.slot.as_u8() == active.spec.local_slot.as_u8(),
                })
            })
            .collect();
        if !players.iter().any(|player| player.is_local) {
            players.push(SessionPlayer {
                slot: usize::from(active.spec.local_slot.as_u8()),
                name: active.core.config.name.clone(),
                team: local.team,
                origin: local.pmove.origin,
                yaw: local.pmove.view_angles[1],
                pitch: local.pmove.view_angles[0],
                alive: local.alive,
                is_local: true,
            });
            players.sort_by_key(|player| player.slot);
        }
        let local_slot = usize::from(active.spec.local_slot.as_u8());
        let mut counts = (0_usize, 0_usize);
        let mut alive_counts = (0_i32, 0_i32);
        let mut has_local = false;
        for player in active.world.players.values() {
            has_local |= player.slot == active.spec.local_slot;
            match player.team {
                Team::Alpha => {
                    counts.0 += 1;
                    if player.alive {
                        alive_counts.0 += 1;
                    }
                }
                Team::Beta => {
                    counts.1 += 1;
                    if player.alive {
                        alive_counts.1 += 1;
                    }
                }
                Team::Spectator => {}
            }
        }
        if !has_local {
            match local.team {
                Team::Alpha => {
                    counts.0 += 1;
                    alive_counts.0 += i32::from(local.alive);
                }
                Team::Beta => {
                    counts.1 += 1;
                    alive_counts.1 += i32::from(local.alive);
                }
                Team::Spectator => {}
            }
        }
        let chase = match active.camera {
            SpectatorMode::Chase { target } => active
                .world
                .players
                .get(&(target as u8))
                .filter(|player| player.alive && player.pose.is_some())
                .and_then(|_| {
                    players_wire.iter().find(|player| {
                        usize::from(player.slot.as_u8()) == target
                            && player.alive
                            && player.pose.is_some()
                    })
                }),
            SpectatorMode::FreeFly => None,
        };
        let (_, predicted_angles) = active.prediction.view();
        let local_presentation = interpolated_local_presentation(active);
        let (eye, view_angles, velocity, health, armor, alive, inventory) = if let Some(target) =
            chase
        {
            let pose = target.pose.as_ref().expect("chase target has a pose");
            let eye = pose.origin + Vec3::new(0.0, 0.0, 30.0);
            (
                eye.to_array(),
                [pose.pitch, pose.yaw, 0.0],
                pose.velocity,
                i32::from(pose.health),
                i32::from(pose.armor),
                target.alive,
                pose.inventory.as_ref().cloned(),
            )
        } else if local.team == Team::Spectator && matches!(active.camera, SpectatorMode::FreeFly) {
            (
                local_presentation.eye,
                predicted_angles,
                Vec3::ZERO,
                0,
                0,
                false,
                None,
            )
        } else {
            (
                local_presentation.eye,
                local_presentation.angles,
                active.prediction.velocity(),
                i32::from(local.health),
                i32::from(local.armor),
                local.alive,
                active.prediction.inventory().cloned(),
            )
        };
        if let Some(local_player) = players.iter_mut().find(|player| player.is_local) {
            apply_local_player_prediction(local_player, &active.prediction, predicted_angles);
        }
        let chase_target = chase.map(|_| match active.camera {
            SpectatorMode::Chase { target } => target,
            SpectatorMode::FreeFly => 0,
        });
        let chase_target_name = chase_target.map(|slot| {
            players
                .iter()
                .find(|p| p.slot == slot)
                .map(|p| p.name.clone())
                .unwrap_or_else(|| format!("PLAYER {slot}"))
        });
        let chase_team = chase.map(|target| target.team);
        let projectiles = interpolated
            .map(|p| p.projectiles.clone())
            .unwrap_or_else(|| active.world.projectiles.values().cloned().collect());
        let movers = match interpolated {
            Some(p) => p
                .movers
                .iter()
                .copied()
                .filter(|mover| {
                    active.world.movers.contains_key(&mover.entity)
                        && active
                            .world
                            .visibility
                            .get(&u16::try_from(mover.entity).unwrap_or(u16::MAX))
                            != Some(&false)
                })
                .collect(),
            None => visible_mover_poses(&active.world),
        };
        let dynamic_models = active
            .world
            .dynamic_models
            .values()
            .map(|model| DynamicModelView {
                id: model.id,
                origin: model.origin,
                yaw_degrees: model.yaw_degrees,
                models: vec![EntityModelReference {
                    model: model.model_path.clone(),
                    attach_to_tag: None,
                    animated: false,
                }],
                skin: model.skin.clone(),
            })
            .collect();
        let is_spectating = local.team == Team::Spectator;
        let spectator_mode = is_spectating.then_some(active.camera);
        let team_choice = match local.team {
            Team::Alpha => crate::command::TeamChoice::Alpha,
            Team::Beta => crate::command::TeamChoice::Beta,
            Team::Spectator => crate::command::TeamChoice::Spectator,
        };
        let bomb_hud = match (&active.content.gametype, active.world.gametype_hud.as_ref()) {
            (GametypeKind::Bomb, Some(qf_protocol::GametypeHudWire::Bomb(wire))) => Some(BombHud {
                match_state: wire.match_state.clone(),
                round_state: wire.round_state.clone(),
                round: i64::from(wire.round),
                clock_ms: i64::from(wire.clock_ms),
                score: [i64::from(wire.score[0]), i64::from(wire.score[1])],
                team: match local.team {
                    Team::Alpha => 1,
                    Team::Beta => 2,
                    Team::Spectator => 0,
                },
                attacker: wire.attacker,
                alive: local.alive,
                health: i64::from(local.health),
                armor: i64::from(local.armor),
                carrying: wire.carrying,
                bomb: wire.bomb.clone(),
                bomb_origin: wire.bomb_origin,
                site: wire.site.clone(),
                plant_site: wire.plant_site.clone(),
                progress: wire.progress,
                winner: i64::from(wire.winner),
                can_shoot: local.can_shoot,
                ready: local.is_ready,
                carrier_pref: wire.carrier_pref,
                spectating: is_spectating || wire.spectating,
            }),
            _ => None,
        };
        SessionSnapshot {
            gametype: active.content.gametype.clone(),
            match_state: match &active.content.gametype {
                GametypeKind::Bomb => bomb_hud
                    .as_ref()
                    .map(|hud| hud.match_state.clone())
                    .unwrap_or_else(|| "warmup".into()),
                GametypeKind::Freeplay | GametypeKind::Custom(_) => "playing".into(),
            },
            is_ready: local.is_ready,
            can_ready: local.can_ready,
            spectator_mode,
            chase_target,
            chase_target_name,
            chase_team,
            team_counts: counts,
            local_slot,
            local_team: local.team,
            eye,
            sim_view_angles: view_angles,
            velocity,
            zoom_time: active.prediction.zoom_time(),
            health,
            armor,
            alive,
            is_walking: active.prediction.is_walking(),
            is_spectating,
            can_shoot: local.can_shoot,
            inventory,
            projectiles,
            movers,
            dynamic_models,
            entity_assets: active.content.entity_assets.clone(),
            players,
            team_alive_counts: alive_counts,
            team_choice,
            bomb_hud,
            loadout: (active.content.gametype == GametypeKind::Bomb)
                .then(|| project_loadout(&active.spec.options_schema, &active.options_values)),
        }
    }

    /// Server spawn generation that owns this active session.
    pub fn spawn_count(&self) -> SpawnCount {
        self.state.spec.spawn_count
    }

    /// Audio and content setup captured after final mount/pure configuration.
    pub fn audio_init_data(&self) -> &AudioInitData {
        &self.state.content.audio
    }
    /// Server-declared generic gametype option schema.
    pub fn options_schema(&self) -> &[qf_protocol::GametypeOptionDef] {
        &self.state.spec.options_schema
    }
    /// Latest server-authoritative generic option values.
    pub fn options_values(&self) -> &BTreeMap<String, String> {
        &self.state.options_values
    }
    /// Latest server information values.
    pub fn server_info(&self) -> &BTreeMap<String, String> {
        &self.state.server_info
    }
    /// Drains the bounded server print queue in arrival order.
    pub fn drain_server_prints(&mut self) -> Vec<(qf_protocol::PrintKind, String)> {
        self.state.prints.drain(..).collect()
    }
    /// Returns protocol transport statistics separately from prediction metrics.
    pub fn net_stats(&self) -> NetStats {
        self.state.core.endpoint.stats()
    }
    /// Returns client correction and baseline-fallback counters.
    pub fn metrics(&self) -> ClientNetMetrics {
        self.state.metrics
    }
    /// Returns the stable slot-sorted network player extensions.
    pub fn network_players(&self) -> Vec<NetPlayerView> {
        self.state
            .world
            .players
            .values()
            .filter_map(|p| {
                let pose = p.pose.as_ref()?;
                Some(NetPlayerView {
                    slot: p.slot.as_u8(),
                    is_bot: p.is_bot,
                    is_carrier: p.is_carrier,
                    firing_laser: pose.firing_laser,
                    teleport_seq: p.teleport_seq,
                    velocity: pose.velocity,
                    health: pose.health,
                    armor: pose.armor,
                    inventory: pose.inventory.as_ref().cloned(),
                })
            })
            .collect()
    }
    /// Returns complete current entity visibility, not only the latest delta.
    pub fn visibility(&self) -> Vec<(usize, bool)> {
        let mut visibility: BTreeMap<usize, bool> = self
            .state
            .content
            .candidate_lump_indices
            .iter()
            .map(|&index| (index, false))
            .collect();
        for (&index, (visible, _, _)) in &self.state.presented_visibility {
            visibility.insert(usize::from(index), *visible);
        }
        visibility.into_iter().collect()
    }
    /// Loaded, server-verified map.
    pub fn loaded_map(&self) -> &LoadedMap {
        self.state.content.map.as_ref()
    }
    /// Shared loaded, server-verified map for renderer-safe session snapshots.
    pub fn loaded_map_arc(&self) -> Arc<LoadedMap> {
        Arc::clone(&self.state.content.map)
    }
    /// Frozen asset manager after final pure filtering and shader loading.
    pub fn assets(&self) -> &Arc<AssetManager> {
        &self.state.content.assets
    }
    /// Traces static BSP and current server-authoritative movers.
    pub fn trace_solid(
        &self,
        start: Vec3,
        mins: Vec3,
        maxs: Vec3,
        end: Vec3,
    ) -> qf_sim::movement::pmove::PmTrace {
        let movers = visible_mover_poses(&self.state.world);
        let bsp_world = BspWorld::new(&self.state.content.map.bsp);
        MoverWorld::new(&bsp_world, self.state.content.map.bsp.as_ref(), &movers).trace(
            start,
            mins,
            maxs,
            end,
            qf_sim::movement::pmove::CONTENTS_SOLID,
        )
    }
    /// Requests a team change from the authoritative server.
    pub fn join_team(&mut self, team: qf_protocol::TeamChoiceWire) -> Result<(), ConnectionError> {
        self.state
            .core
            .endpoint
            .queue_reliable(&C2SReliable::JoinTeam(team))?;
        Ok(())
    }
    /// Toggles replicated server-side ready state.
    pub fn toggle_ready(&mut self) -> Result<(), ConnectionError> {
        self.state
            .core
            .endpoint
            .queue_reliable(&C2SReliable::ToggleReady)?;
        Ok(())
    }
    /// Sets a schema-validated generic gametype option request.
    pub fn set_option(&mut self, command: String, args: String) -> Result<(), ConnectionError> {
        if !self
            .state
            .spec
            .options_schema
            .iter()
            .any(|option| option.command == command)
        {
            return Err(ConnectionError::InvalidServerData(format!(
                "unknown option command {command}"
            )));
        }
        self.state
            .core
            .endpoint
            .queue_reliable(&C2SReliable::SetOption { command, args })?;
        Ok(())
    }
    /// Sends a server game command.
    pub fn send_game_command(&mut self, name: String, args: String) -> Result<(), ConnectionError> {
        self.state
            .core
            .endpoint
            .queue_reliable(&C2SReliable::GameCommand { name, args })?;
        Ok(())
    }
    /// Updates changed client user-info values.
    pub fn update_user_info(
        &mut self,
        changed: Vec<(String, String)>,
    ) -> Result<(), ConnectionError> {
        self.state
            .core
            .endpoint
            .queue_reliable(&C2SReliable::UpdateUserInfo { changed })?;
        Ok(())
    }
    /// Cycles to the next living remote roster entry without sending a wire command.
    pub fn cycle_spectate_target(&mut self) {
        let local = self.state.spec.local_slot.as_u8();
        let eligible: Vec<u8> = self
            .state
            .world
            .players
            .iter()
            .filter_map(|(slot, player)| (*slot != local && player.alive).then_some(*slot))
            .collect();
        if eligible.is_empty() {
            self.state.camera = SpectatorMode::FreeFly;
        } else {
            let current = match self.state.camera {
                SpectatorMode::Chase { target } => Some(target as u8),
                _ => None,
            };
            let next = current
                .and_then(|slot| {
                    eligible
                        .iter()
                        .position(|candidate| *candidate == slot)
                        .map(|index| eligible[(index + 1) % eligible.len()])
                })
                .unwrap_or(eligible[0]);
            self.state.camera = SpectatorMode::Chase {
                target: usize::from(next),
            };
        }
        update_camera_role(&mut self.state);
    }
    /// Toggles between local free-fly and chase presentation without a wire command.
    pub fn toggle_spectate_mode(&mut self) {
        self.state.camera = match self.state.camera {
            SpectatorMode::FreeFly => {
                let target = self
                    .state
                    .world
                    .players
                    .iter()
                    .find(|(slot, player)| {
                        **slot != self.state.spec.local_slot.as_u8() && player.alive
                    })
                    .map(|(slot, _)| usize::from(*slot));
                target.map_or(SpectatorMode::FreeFly, |target| SpectatorMode::Chase {
                    target,
                })
            }
            SpectatorMode::Chase { .. } => SpectatorMode::FreeFly,
        };
        self.state.effects.view_rewritten |= self
            .state
            .prediction
            .set_role_and_report_view_rewrite(role_from_world(
                &self.state.world,
                self.state.camera,
            ));
    }
}
/// Runtime owner that pumps one connected nonblocking UDP socket and optional HTTP worker.
pub struct NetworkSession {
    phase: ClientPhase,
    socket: UdpSocket,
    resources: ClientResources,
    worker: Option<PackDownloadWorker>,
    worker_request_id: Option<u64>,
    recorder: MovementRecorder,
    local_server: Option<crate::session::LocalServerProcess>,
    clock_origin: Instant,
    shutdown: bool,
}

impl NetworkSession {
    /// Creates a runtime around an already bound UDP socket and Sans-I/O phase machine.
    pub fn new(
        socket: UdpSocket,
        phase: ClientPhase,
        resources: ClientResources,
        local_server: Option<crate::session::LocalServerProcess>,
    ) -> Result<Self, ConnectionError> {
        let address = phase.peer_addr().ok_or_else(|| {
            ConnectionError::InvalidServerData("cannot run a disconnected phase".into())
        })?;
        socket
            .connect(address)
            .map_err(|error| ConnectionError::Io(error.to_string()))?;
        socket
            .set_nonblocking(true)
            .map_err(|error| ConnectionError::Io(error.to_string()))?;
        Ok(Self {
            phase,
            socket,
            resources,
            worker: None,
            worker_request_id: None,
            recorder: MovementRecorder::default(),
            local_server,
            clock_origin: Instant::now(),
            shutdown: false,
        })
    }

    /// Processes bounded UDP input, phase work, download progress, and pending output.
    pub fn pump(&mut self, now: MonoTime) -> Result<(), ConnectionError> {
        if self.shutdown {
            return Ok(());
        }
        if let Some(server) = self.local_server.as_mut()
            && let Err(server_error) = server.check_alive()
        {
            let error = ConnectionError::LocalServerCrashed(server_error.to_string());
            self.phase = ClientPhase::Failed(error.clone());
            flush_generation_recording(&mut self.recorder, &error);
            self.cancel_worker();
            return Err(error);
        }
        let mut buffer = [0_u8; MAX_DATAGRAM + 1];
        for _ in 0..MAX_DATAGRAMS_PER_PUMP {
            match self.socket.recv(&mut buffer) {
                Ok(length) if length <= MAX_DATAGRAM => {
                    if let Err(error) = self.phase.handle_datagram(now, &buffer[..length]) {
                        flush_generation_recording(&mut self.recorder, &error);
                        self.cancel_worker();
                        return Err(error);
                    }
                }
                Ok(_) => {}
                Err(error) if matches!(error.kind(), io::ErrorKind::WouldBlock) => break,
                Err(error)
                    if matches!(
                        error.kind(),
                        io::ErrorKind::Interrupted | io::ErrorKind::ConnectionReset
                    ) =>
                {
                    continue;
                }
                Err(error) => return Err(ConnectionError::Io(error.to_string())),
            }
        }
        if let Err(error) = self.phase.advance(now, &mut self.resources) {
            flush_generation_recording(&mut self.recorder, &error);
            self.cancel_worker();
            return Err(error);
        }
        if let Err(error) = self.poll_download_worker() {
            flush_generation_recording(&mut self.recorder, &error);
            self.cancel_worker();
            return Err(error);
        }
        if let Err(error) = self.phase.advance(now, &mut self.resources) {
            flush_generation_recording(&mut self.recorder, &error);
            self.cancel_worker();
            return Err(error);
        }
        let mut scratch = [0_u8; MAX_DATAGRAM];
        for _ in 0..MAX_DATAGRAMS_PER_PUMP {
            let length = match self.phase.poll_transmit(now, &mut scratch) {
                Ok(length) => length,
                Err(error) => {
                    flush_generation_recording(&mut self.recorder, &error);
                    self.cancel_worker();
                    return Err(error);
                }
            };
            let Some(length) = length else {
                break;
            };
            match self.socket.send(&scratch[..length]) {
                Ok(sent) if sent == length => self.phase.confirm_transmit(true),
                Ok(_) => {
                    self.phase.confirm_transmit(false);
                    return Err(ConnectionError::Io("partial UDP datagram send".into()));
                }
                Err(error)
                    if matches!(
                        error.kind(),
                        io::ErrorKind::WouldBlock | io::ErrorKind::ConnectionReset
                    ) =>
                {
                    self.phase.confirm_transmit(false);
                    break;
                }
                Err(error) if error.kind() == io::ErrorKind::Interrupted => {
                    self.phase.confirm_transmit(false);
                    continue;
                }
                Err(error) => {
                    self.phase.confirm_transmit(false);
                    return Err(ConnectionError::Io(error.to_string()));
                }
            }
        }
        let _elapsed = self.clock_origin.elapsed();
        Ok(())
    }

    fn poll_download_worker(&mut self) -> Result<(), ConnectionError> {
        if self.worker.is_none()
            && let Some(request) = self.resources.take_download_request()
        {
            let id = request.request_id;
            match PackDownloadWorker::start(request) {
                Ok(worker) => {
                    self.worker = Some(worker);
                    self.worker_request_id = Some(id);
                }
                Err(error) => self.resources.complete_download(id, Err(error))?,
            }
        }
        let Some(worker) = self.worker.as_mut() else {
            return Ok(());
        };
        let id = self.worker_request_id.ok_or_else(|| {
            ConnectionError::InvalidServerData("download worker lost its request id".into())
        })?;
        match worker.poll() {
            DownloadPoll::Pending(progress) => {
                self.resources.report_download_progress(id, progress)
            }
            DownloadPoll::Complete(path) => {
                self.resources.complete_download(id, Ok(path))?;
                self.worker = None;
                self.worker_request_id = None;
                Ok(())
            }
            DownloadPoll::Failed(error) => {
                self.resources.complete_download(id, Err(error))?;
                self.worker = None;
                self.worker_request_id = None;
                Ok(())
            }
        }
    }

    /// Returns the active server spawn generation, if a session has reached Active.
    pub fn spawn_count(&self) -> Option<SpawnCount> {
        self.active().map(|active| active.spawn_count())
    }

    /// Returns the current coarse connection status.
    pub fn status(&self) -> ConnectionUiStatus {
        self.phase.status()
    }
    /// Borrows the active session, if available.
    pub fn active(&self) -> Option<&ClientConn<Active>> {
        self.phase.active()
    }
    /// Mutably borrows the active session, if available.
    pub fn active_mut(&mut self) -> Option<&mut ClientConn<Active>> {
        self.phase.active_mut()
    }

    /// Pumps networking and drains authoritative output without advancing prediction.
    pub fn pump_with_output(
        &mut self,
        now: MonoTime,
    ) -> Result<SessionStepOutput, ConnectionError> {
        self.pump(now)?;
        let active = self
            .phase
            .active_mut()
            .ok_or_else(|| ConnectionError::InvalidServerData("session is not active".into()))?;
        Ok(drain_active_effects(&mut active.state))
    }
    /// Pumps networking, then advances the active session and its owned recorder.
    pub fn step(
        &mut self,
        now: MonoTime,
        elapsed: Duration,
        walk: WalkCommand,
        take_weapon_input: &mut dyn FnMut() -> PlayerInput,
    ) -> Result<StepOutput, ConnectionError> {
        self.step_with_input(
            now,
            elapsed,
            SessionInput::from_walk(walk),
            take_weapon_input,
        )
    }

    /// Worker-facing frame step with edge-aware input and presentation-only no-tick preview.
    pub fn step_with_input(
        &mut self,
        now: MonoTime,
        elapsed: Duration,
        input: SessionInput,
        take_weapon_input: &mut dyn FnMut() -> PlayerInput,
    ) -> Result<StepOutput, ConnectionError> {
        self.pump(now)?;
        let mut output = {
            let active = self.phase.active_mut().ok_or_else(|| {
                ConnectionError::InvalidServerData("session is not active".into())
            })?;
            active.step_with_input(now, elapsed, input, take_weapon_input, &mut self.recorder)?
        };
        self.pump(now)?;
        let post_pump_discontinuity = if let Some(active) = self.phase.active_mut() {
            merge_step_output(&mut output, drain_active_effects(&mut active.state));
            output.input_reset |= std::mem::take(&mut active.state.input_reset_pending);
            let handed_off = action_edge_handoff_complete(&mut active.state);
            output.committed_action_edges.0 |= handed_off.0;
            output.committed_action_edges.1 |= handed_off.1;
            let discontinuity = std::mem::take(&mut active.state.recording_discontinuity_pending);
            let active_spawn_count = active.state.spec.spawn_count;
            let walking = active.state.prediction.is_walking();
            Some((discontinuity, active_spawn_count, walking))
        } else {
            None
        };
        if let Some((discontinuity, active_spawn_count, walking)) = post_pump_discontinuity
            && self.recorder.is_recording()
            && (discontinuity
                || self.recorder.spawn_count() != Some(active_spawn_count)
                || !walking)
        {
            output.recorder_event = Some(self.recorder.stop_recording());
        }
        Ok(output)
    }

    /// Returns the next protocol-owned wakeup for a background network worker.
    pub fn next_network_deadline(&self) -> Option<MonoTime> {
        self.phase.poll_timeout()
    }
    /// Borrows the network session's movement recorder.
    pub fn recorder_mut(&mut self) -> &mut MovementRecorder {
        &mut self.recorder
    }

    /// Sends a token-bound Disconnect, cancels downloads, and shuts down the child process.
    pub fn shutdown(&mut self) {
        if self.shutdown {
            return;
        }
        if self.recorder.is_recording() {
            let event = self.recorder.stop_recording();
            tracing::info!(?event, "recording flushed during network shutdown");
        }
        if let Some(message) = self.phase.disconnect_handshake() {
            let header = PacketHeader {
                kind: PacketKind::Handshake,
                payload_len: 0,
                sequence: 0,
                ack: 0,
                ack_bits: 0,
                session_token: match &message {
                    HandshakeMsg::Disconnect { session_token, .. } => session_token.get(),
                    _ => 0,
                },
                tick: 0,
            };
            let mut datagram = [0_u8; MAX_DATAGRAM];
            if let Ok(length) =
                qf_protocol::encode_handshake_datagram(header, &message, &mut datagram)
            {
                let _ = self.socket.send(&datagram[..length]);
            }
        }
        self.cancel_worker();
        if let Some(server) = self.local_server.as_mut() {
            server.shutdown(Duration::from_millis(250));
        }
        self.local_server = None;
        self.shutdown = true;
    }

    fn cancel_worker(&mut self) {
        if let Some(mut worker) = self.worker.take() {
            worker.cancel();
        }
        if let Some(id) = self.worker_request_id.take() {
            self.resources.invalidate_request(id);
        }
        self.resources.cancel_all();
    }
}

impl Drop for NetworkSession {
    fn drop(&mut self) {
        self.shutdown();
    }
}
#[cfg(test)]
mod tests {
    use super::*;
    use qf_math::Vec3;
    use qf_sim::combat::WeaponId;
    use qf_sim::movement::pmove::{
        PMF_DASHING, PMF_NO_PREDICTION, PMF_ON_GROUND, PmTrace, PmType, PmoveState, PmoveWorld,
    };
    use qf_sim::movement::walk::WalkCommand;
    use std::num::NonZeroU32;
    use std::sync::atomic::{AtomicU64, Ordering};

    #[test]
    fn shutdown_flushes_a_recording_once() {
        use qf_sim::recording::{MapIdentity, Recording};

        struct RecordingFile(std::path::PathBuf);
        impl Drop for RecordingFile {
            fn drop(&mut self) {
                let _ = std::fs::remove_file(&self.0);
            }
        }

        static NEXT_RECORDING_ID: AtomicU64 = AtomicU64::new(0);
        let path = std::env::temp_dir().join(format!(
            "round3-shutdown-recording-{}-{}.qfrec",
            std::process::id(),
            NEXT_RECORDING_ID.fetch_add(1, Ordering::Relaxed)
        ));
        let _file = RecordingFile(path.clone());
        let generation = SpawnCount(NonZeroU32::new(1).unwrap());
        let mut recorder = MovementRecorder::default();
        assert_eq!(
            recorder.start_for_generation(
                MapIdentity::default(),
                Some(PmoveState::new(Vec3::new(1.0, 2.0, 3.0))),
                Some(path.clone()),
                generation,
            ),
            crate::session::RecorderEvent::Started
        );

        let mut session = NetworkSession {
            phase: ClientPhase::Disconnected,
            socket: UdpSocket::bind("127.0.0.1:0").unwrap(),
            resources: ClientResources::new(AssetManager::new(), None),
            worker: None,
            worker_request_id: None,
            recorder,
            local_server: None,
            clock_origin: Instant::now(),
            shutdown: false,
        };
        session.shutdown();
        assert!(session.shutdown);
        let text = std::fs::read_to_string(&path).unwrap();
        assert_eq!(Recording::from_text(&text).unwrap().ticks.len(), 0);
        session.shutdown();
        assert_eq!(std::fs::read_to_string(path).unwrap(), text);
    }
    #[test]
    fn preloaded_unicode_loose_map_matches_server_name_and_entry() {
        struct FixtureFile {
            path: std::path::PathBuf,
            directory: std::path::PathBuf,
        }

        impl Drop for FixtureFile {
            fn drop(&mut self) {
                let _ = std::fs::remove_file(&self.path);
                let _ = std::fs::remove_dir(&self.directory);
            }
        }

        let directory =
            std::env::temp_dir().join(format!("round5-unicode-map-{}", std::process::id()));
        std::fs::create_dir(&directory).unwrap();
        let file = FixtureFile {
            path: directory.join("Ärena.bsp"),
            directory,
        };
        let entities = b"{\n\"classname\" \"worldspawn\"\n}\n{\n\"classname\" \"info_player_start\"\n\"origin\" \"0 0 0\"\n}\n\0";
        let mut model = Vec::new();
        for value in [0.0_f32, 0.0, 0.0, 1.0, 1.0, 1.0] {
            model.extend_from_slice(&value.to_le_bytes());
        }
        for _ in 0..4 {
            model.extend_from_slice(&0_i32.to_le_bytes());
        }
        let mut lumps = vec![Vec::<u8>::new(); 18];
        lumps[0] = entities.to_vec();
        lumps[7] = model;
        let header_len = 8 + 18 * 8;
        let mut bytes = b"IBSP".to_vec();
        bytes.extend_from_slice(&46_i32.to_le_bytes());
        let mut body = Vec::new();
        for lump in lumps {
            let offset = header_len + body.len();
            bytes.extend_from_slice(&(offset as i32).to_le_bytes());
            bytes.extend_from_slice(&(lump.len() as i32).to_le_bytes());
            body.extend_from_slice(&lump);
        }
        bytes.extend_from_slice(&body);
        std::fs::write(&file.path, bytes).unwrap();

        let map = LoadedMap::load(&file.path, None).unwrap();
        assert_eq!(map.identity.name, "Ärena");

        let token = SessionToken(NonZeroU32::new(19).unwrap());
        let client_id = ClientId(NonZeroU32::new(4).unwrap());
        let spec = ServerContentSpec {
            spawn_count: SpawnCount(NonZeroU32::new(1).unwrap()),
            gametype: GametypeWire::Freeplay,
            flags: qf_protocol::ServerFlags {
                pure: false,
                cheats: false,
                instagib: false,
            },
            map_name: "ärena".into(),
            map_entry: "maps/ärena.bsp".into(),
            map_sha256: map.identity.sha256,
            content_manifest: Vec::new(),
            content_http_url: None,
            server_info: Vec::new(),
            max_clients: 8,
            local_slot: SlotId::new(2).unwrap(),
            options_schema: Vec::new(),
        };

        let result = verify_server_content(&spec, client_id, token, AssetManager::new(), Some(map));
        assert!(result.is_ok(), "verification failed: {:?}", result.err());
    }

    #[test]
    fn preloaded_greek_final_sigma_loose_map_matches_server_name_and_entry() {
        struct FixtureFile {
            path: std::path::PathBuf,
            directory: std::path::PathBuf,
        }

        impl Drop for FixtureFile {
            fn drop(&mut self) {
                let _ = std::fs::remove_file(&self.path);
                let _ = std::fs::remove_dir(&self.directory);
            }
        }

        let directory = std::env::temp_dir().join(format!(
            "round5-greek-final-sigma-map-{}",
            std::process::id()
        ));
        std::fs::create_dir(&directory).unwrap();
        let file = FixtureFile {
            path: directory.join("ΟΣ.bsp"),
            directory,
        };
        let entities = b"{\n\"classname\" \"worldspawn\"\n}\n{\n\"classname\" \"info_player_start\"\n\"origin\" \"0 0 0\"\n}\n\0";
        let mut model = Vec::new();
        for value in [0.0_f32, 0.0, 0.0, 1.0, 1.0, 1.0] {
            model.extend_from_slice(&value.to_le_bytes());
        }
        for _ in 0..4 {
            model.extend_from_slice(&0_i32.to_le_bytes());
        }
        let mut lumps = vec![Vec::<u8>::new(); 18];
        lumps[0] = entities.to_vec();
        lumps[7] = model;
        let header_len = 8 + 18 * 8;
        let mut bytes = b"IBSP".to_vec();
        bytes.extend_from_slice(&46_i32.to_le_bytes());
        let mut body = Vec::new();
        for lump in lumps {
            let offset = header_len + body.len();
            bytes.extend_from_slice(&(offset as i32).to_le_bytes());
            bytes.extend_from_slice(&(lump.len() as i32).to_le_bytes());
            body.extend_from_slice(&lump);
        }
        bytes.extend_from_slice(&body);
        std::fs::write(&file.path, bytes).unwrap();

        let map = LoadedMap::load(&file.path, None).unwrap();
        assert_eq!(map.identity.name, "ΟΣ");
        assert_eq!(map.identity.entry, "maps/ΟΣ.bsp");

        let token = SessionToken(NonZeroU32::new(19).unwrap());
        let client_id = ClientId(NonZeroU32::new(4).unwrap());
        let spec = ServerContentSpec {
            spawn_count: SpawnCount(NonZeroU32::new(1).unwrap()),
            gametype: GametypeWire::Freeplay,
            flags: qf_protocol::ServerFlags {
                pure: false,
                cheats: false,
                instagib: false,
            },
            map_name: "οσ".into(),
            map_entry: "maps/οσ.bsp".into(),
            map_sha256: map.identity.sha256,
            content_manifest: Vec::new(),
            server_info: Vec::new(),
            content_http_url: None,
            max_clients: 8,
            local_slot: SlotId::new(2).unwrap(),
            options_schema: Vec::new(),
        };

        let mut mismatched_name = LoadedMap::load(&file.path, None).unwrap();
        mismatched_name.identity.name = "οσ".to_owned();
        assert!(!map_matches_server_spec(&mismatched_name, &spec));
        let mismatch_result = verify_server_content(
            &spec,
            client_id,
            token,
            AssetManager::new(),
            Some(mismatched_name),
        );
        assert!(matches!(
            mismatch_result,
            Err(ContentError::MapHashMismatch)
        ));

        let result = verify_server_content(&spec, client_id, token, AssetManager::new(), Some(map));
        assert!(result.is_ok(), "verification failed: {:?}", result.err());
    }

    #[test]
    fn altered_map_identity_name_is_rejected() {
        let mut active = snapshot_fixture();
        Arc::get_mut(&mut active.state.content.map)
            .expect("fixture map is uniquely owned")
            .identity
            .name
            .push_str("-altered");
        let map = &active.state.content.map;
        let spec = &active.state.spec;
        assert!(!map_matches_server_spec(map, spec));
    }

    #[test]
    fn loaded_map_must_match_the_server_entry_and_bsp_digest() {
        let active = snapshot_fixture();
        let loaded = &active.state.content.map;
        let spec = &active.state.spec;
        assert!(map_matches_server_spec(loaded, spec));

        let mut wrong_digest = spec.clone();
        wrong_digest.map_sha256[0] ^= 1;
        assert!(!map_matches_server_spec(loaded, &wrong_digest));

        let mut wrong_entry = spec.clone();
        wrong_entry.map_entry.push_str("-other");
        assert!(!map_matches_server_spec(loaded, &wrong_entry));

        let mut case_variant = spec.clone();
        case_variant.map_name = case_variant.map_name.to_ascii_uppercase();
        case_variant.map_entry = format!(
            "\\{}\\{}.BSP",
            case_variant
                .map_entry
                .split('/')
                .next()
                .unwrap()
                .to_ascii_uppercase(),
            case_variant
                .map_entry
                .rsplit('/')
                .next()
                .unwrap()
                .trim_end_matches(".bsp")
        );
        assert!(map_matches_server_spec(loaded, &case_variant));
    }
    #[test]
    fn visible_mover_poses_require_membership_and_visible_authority() {
        let mut world = snapshot_fixture().state.world;
        let mover = MoverPose {
            entity: 7,
            model: 1,
            origin: Vec3::new(1.0, 2.0, 3.0),
            angles: Vec3::ZERO,
        };
        world.movers.insert(7, mover);

        assert_eq!(visible_mover_poses(&world), vec![mover]);

        world.visibility.insert(7, false);
        assert!(visible_mover_poses(&world).is_empty());

        world.visibility.insert(7, true);
        world.movers.clear();
        assert!(visible_mover_poses(&world).is_empty());
    }

    #[derive(Clone, Copy)]
    struct OpenWorld;

    impl PmoveWorld for OpenWorld {
        fn trace(
            &self,
            _start: Vec3,
            _mins: Vec3,
            _maxs: Vec3,
            end: Vec3,
            _contents_mask: u32,
        ) -> PmTrace {
            PmTrace::miss(end)
        }

        fn point_contents(&self, _point: Vec3) -> u32 {
            0
        }
    }

    fn snapshot_fixture() -> ClientConn<Active> {
        snapshot_fixture_for_gametype(GametypeWire::Freeplay)
    }

    fn snapshot_fixture_for_gametype(gametype: GametypeWire) -> ClientConn<Active> {
        static NEXT_FIXTURE_ID: AtomicU64 = AtomicU64::new(0);

        struct FixtureFile(std::path::PathBuf);

        impl Drop for FixtureFile {
            fn drop(&mut self) {
                let _ = std::fs::remove_file(&self.0);
            }
        }

        let fixture_id = NEXT_FIXTURE_ID.fetch_add(1, Ordering::Relaxed);
        let file = FixtureFile(std::env::temp_dir().join(format!(
            "round5-snapshot-{}-{fixture_id}.bsp",
            std::process::id(),
        )));
        let entities = b"{\n\"classname\" \"worldspawn\"\n}\n{\n\"classname\" \"info_player_start\"\n\"origin\" \"0 0 0\"\n}\n\0";
        let mut models = Vec::new();
        for value in [0.0_f32, 0.0, 0.0, 1.0, 1.0, 1.0] {
            models.extend_from_slice(&value.to_le_bytes());
        }
        models.extend_from_slice(&[0_u8; 16]);
        for value in [-64.0_f32, -64.0, 0.0, 64.0, 64.0, 8.0] {
            models.extend_from_slice(&value.to_le_bytes());
        }
        for value in [0_i32, 0, 0, 1] {
            models.extend_from_slice(&value.to_le_bytes());
        }
        let mut planes = Vec::new();
        for (normal, distance) in [
            ([1.0_f32, 0.0, 0.0], 64.0_f32),
            ([-1.0, 0.0, 0.0], 64.0),
            ([0.0, 1.0, 0.0], 64.0),
            ([0.0, -1.0, 0.0], 64.0),
            ([0.0, 0.0, 1.0], 8.0),
            ([0.0, 0.0, -1.0], 0.0),
        ] {
            for component in normal {
                planes.extend_from_slice(&component.to_le_bytes());
            }
            planes.extend_from_slice(&distance.to_le_bytes());
        }
        let mut node = vec![0_u8; 36];
        for (offset, value) in [(0, 0_i32), (4, -1), (8, -2)] {
            node[offset..offset + 4].copy_from_slice(&value.to_le_bytes());
        }
        let leafs = vec![0_u8; 96];
        let mut brush_sides = Vec::new();
        for plane in 0_i32..6 {
            brush_sides.extend_from_slice(&plane.to_le_bytes());
            brush_sides.extend_from_slice(&0_i32.to_le_bytes());
        }
        let mut brush = Vec::new();
        for value in [0_i32, 6, 0] {
            brush.extend_from_slice(&value.to_le_bytes());
        }
        let mut lumps = vec![Vec::<u8>::new(); 18];
        lumps[0] = entities.to_vec();
        let mut shader = vec![0_u8; 72];
        shader[68..72].copy_from_slice(&1_i32.to_le_bytes());
        lumps[1] = shader;
        lumps[2] = planes;
        lumps[3] = node;
        lumps[4] = leafs;
        lumps[7] = models;
        lumps[8] = brush;
        lumps[9] = brush_sides;
        let header_len = 8 + 18 * 8;
        let mut bytes = b"IBSP".to_vec();
        bytes.extend_from_slice(&46_i32.to_le_bytes());
        let mut body = Vec::new();
        for lump in lumps {
            let offset = header_len + body.len();
            bytes.extend_from_slice(&(offset as i32).to_le_bytes());
            bytes.extend_from_slice(&(lump.len() as i32).to_le_bytes());
            body.extend_from_slice(&lump);
        }
        bytes.extend_from_slice(&body);
        std::fs::write(&file.0, bytes).unwrap();
        let map = LoadedMap::load(&file.0, None).unwrap();
        let token = SessionToken(NonZeroU32::new(19).unwrap());
        let client_id = ClientId(NonZeroU32::new(4).unwrap());
        let spec = ServerContentSpec {
            spawn_count: SpawnCount(NonZeroU32::new(1).unwrap()),
            gametype,
            flags: qf_protocol::ServerFlags {
                pure: false,
                cheats: false,
                instagib: false,
            },
            map_name: map.identity.name.clone(),
            map_entry: map.identity.entry.clone(),
            map_sha256: map.identity.sha256,
            content_manifest: Vec::new(),
            content_http_url: None,
            server_info: Vec::new(),
            max_clients: 8,
            local_slot: SlotId::new(2).unwrap(),
            options_schema: Vec::new(),
        };
        let content =
            verify_server_content(&spec, client_id, token, AssetManager::new(), Some(map)).unwrap();
        let local_player = qf_protocol::LocalPlayerSnap {
            pmove: PmoveState::new(Vec3::ZERO),
            noclip: false,
            alive: true,
            team: Team::Alpha,
            health: 100,
            armor: 0,
            can_shoot: true,
            movement_locked: false,
            is_ready: false,
            can_ready: false,
            teleport_seq: 0,
            inventory: qf_protocol::InventoryWire::Absent,
        };
        let world = AuthoritativeWorldState {
            spawn_count: spec.spawn_count,
            server_tick: 0,
            acked_cmd_seq: 0,
            local_player: local_player.clone(),
            players: BTreeMap::new(),
            movers: BTreeMap::new(),
            projectiles: BTreeMap::new(),
            visibility: BTreeMap::new(),
            dynamic_models: BTreeMap::new(),
            gametype_hud: None,
        };
        let presented_visibility =
            initial_presented_visibility(&world, &content.candidate_lump_indices);
        ClientConn {
            state: Active {
                core: established_core(token, MonoTime::ZERO),
                spec,
                content,
                world,
                history: world::WorldHistory::new(SpawnCount(NonZeroU32::new(1).unwrap())),
                interp: SnapshotInterpolator::new(20),
                presentation: None,
                prediction: ClientPrediction::new(
                    &local_player,
                    RoleState::Playing {
                        alive: true,
                        can_shoot: true,
                    },
                ),
                metrics: ClientNetMetrics::default(),
                options_values: BTreeMap::new(),
                server_info: BTreeMap::new(),
                prints: VecDeque::new(),
                effects: SessionStepOutput::default(),
                accumulator: Duration::ZERO,
                next_cmd_seq: 0,
                local_tick: 0,
                recording_discontinuity_pending: false,
                camera: SpectatorMode::FreeFly,
                initial_visibility_pending: false,
                presented_visibility,
                local_presentation_from: None,
                local_presentation_to: None,
                shot_echo_credits: VecDeque::with_capacity(MAX_SHOT_ECHO_CREDITS),
                pending_shot_preview: None,
                action_edge_intents: VecDeque::with_capacity(MAX_ACTION_EDGE_INTENTS),
                input_reset_pending: false,
            },
        }
    }
    fn queue_full_snapshot(
        active: &mut ClientConn<Active>,
        server_tick: u32,
        acked_cmd_seq: u32,
        local_player: qf_protocol::LocalPlayerSnap,
    ) {
        active.state.core.snapshots.push_back(SnapshotPacket {
            spawn_count: active.state.spec.spawn_count,
            server_tick,
            base_tick: None,
            acked_cmd_seq,
            local_player,
            roster_upserts: Vec::new(),
            roster_removed: Vec::new(),
            movers: Vec::new(),
            movers_removed: Vec::new(),
            projectiles_upserted: Vec::new(),
            projectiles_removed: Vec::new(),
            entity_visibility: qf_protocol::messages::EntityVisibilityWire::FullBitset {
                lump_count: 0,
                bits: Vec::new(),
            },
            dynamic_models_upserted: Vec::new(),
            dynamic_models_removed: Vec::new(),
            gametype_hud: None,
        });
    }
    #[test]
    fn active_exposes_the_complete_predicted_walking_pmove_state() {
        let mut active = snapshot_fixture();
        let mut expected = PmoveState::new(Vec3::new(1.25, -2.5, 64.75));
        expected.velocity = Vec3::new(321.5, -98.25, 17.75);
        expected.flags = PMF_ON_GROUND | PMF_DASHING;
        expected.pm_time = 17;
        expected.gravity = 925;
        expected.delta_angles = [128, -256, 512];
        expected.view_angles = Vec3::new(-8.5, 147.25, 2.0);
        expected.stats.features = 0x1234;
        expected.stats.zoom_time = 5;
        expected.stats.dash_time = 6;

        let mut local_player = active.state.world.local_player.clone();
        local_player.pmove = expected;
        active.state.prediction = ClientPrediction::new(
            &local_player,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );

        assert_eq!(active.local_walk_pmove_state(), Some(expected));
    }

    #[test]
    fn recording_discontinuity_detector_covers_reconcile_and_role_changes() {
        let state = PmoveState::new(Vec3::new(1.0, 2.0, 3.0));
        let zero = crate::session::predict::ReconcileResult::default();
        let continuous =
            reconcile_breaks_recording(Some(state), Some(state), 4, 4, zero, true, true);
        assert!(!continuous);

        assert!(reconcile_breaks_recording(
            Some(state),
            Some(state),
            4,
            4,
            crate::session::predict::ReconcileResult {
                error_dist: 1.0e-4,
                ..zero
            },
            true,
            true,
        ));
        assert!(reconcile_breaks_recording(
            Some(state),
            Some(state),
            4,
            4,
            crate::session::predict::ReconcileResult {
                error_dist: 1.01e-4,
                ..zero
            },
            true,
            true,
        ));
        assert!(reconcile_breaks_recording(
            Some(state),
            Some(state),
            4,
            4,
            crate::session::predict::ReconcileResult {
                view_rewritten: true,
                ..zero
            },
            true,
            true,
        ));
        assert!(reconcile_breaks_recording(
            Some(state),
            Some(state),
            4,
            5,
            zero,
            true,
            true,
        ));

        for change in 0..15 {
            let mut current = state;
            match change {
                0 => current.origin.x += 0.000_01,
                1 => current.velocity.x += 1.0,
                2 => current.flags ^= PMF_DASHING,
                3 => current.pm_time += 1,
                4 => current.gravity = 400,
                5 => current.delta_angles[0] += 1,
                6 => current.stats.features ^= 1,
                7 => current.stats.max_speed -= 1,
                8 => current.stats.dash_speed -= 1,
                9 => current.stats.zoom_time += 1,
                10 => current.stats.dash_time += 1,
                11 => current.view_height -= 1.0,
                12 => current.mins.x -= 1.0,
                13 => current.maxs.z += 1.0,
                _ => current.pm_type = PmType::Freeze,
            }
            assert!(reconcile_breaks_recording(
                Some(state),
                Some(current),
                4,
                4,
                zero,
                true,
                true,
            ));
        }

        assert!(reconcile_breaks_recording(
            Some(state),
            None,
            4,
            4,
            zero,
            true,
            false,
        ));
        assert!(reconcile_breaks_recording(
            None,
            Some(state),
            4,
            4,
            zero,
            false,
            true,
        ));
    }
    #[test]
    fn launch_and_f9_recording_segments_replay_nonzero_state_without_duplicate_ticks() {
        use qf_sim::recording::{Recording, replay};

        struct RecordingFile(std::path::PathBuf);
        impl Drop for RecordingFile {
            fn drop(&mut self) {
                let _ = std::fs::remove_file(&self.0);
            }
        }

        static NEXT_RECORDING_ID: AtomicU64 = AtomicU64::new(0);
        let mut active = snapshot_fixture();
        let mut initial = PmoveState::new(Vec3::new(32.0, -16.0, 64.0));
        initial.flags = PMF_ON_GROUND;
        initial.velocity = Vec3::new(6.0, -3.0, 0.0);
        initial.pm_time = 9;
        initial.gravity = 925;
        initial.delta_angles = [128, -256, 512];
        initial.view_angles = Vec3::new(4.0, 37.0, 0.0);
        initial.stats.features = 0x1234;
        initial.stats.no_user_control = 2;
        initial.stats.max_speed = 320;
        initial.stats.jump_speed = 270;
        initial.stats.dash_speed = 500;
        active.state.world.local_player.pmove = initial;
        active.state.prediction = ClientPrediction::new(
            &active.state.world.local_player,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );

        let id = NEXT_RECORDING_ID.fetch_add(1, Ordering::Relaxed);
        let launch_path = std::env::temp_dir().join(format!(
            "round3-launch-recording-{}-{id}.qfrec",
            std::process::id()
        ));
        let f9_path = std::env::temp_dir().join(format!(
            "round3-f9-recording-{}-{id}.qfrec",
            std::process::id()
        ));
        let _launch_file = RecordingFile(launch_path.clone());
        let _f9_file = RecordingFile(f9_path.clone());
        let generation = active.spawn_count();
        let identity = active.loaded_map().identity.clone();
        let mut recorder = MovementRecorder::default();
        assert_eq!(
            recorder.start_for_generation(
                identity.clone(),
                Some(initial),
                Some(launch_path.clone()),
                generation,
            ),
            crate::session::RecorderEvent::Started
        );

        for tick in 0..3 {
            let now = MonoTime(Duration::from_millis(tick * 8));
            let output = active
                .step(
                    now,
                    Duration::from_millis(8),
                    WalkCommand {
                        forward: 0.5,
                        right: -0.25,
                        view_angles: qf_math::ViewAngles::new(1.0, 45.0, 0.0),
                        ..WalkCommand::default()
                    },
                    &mut PlayerInput::default,
                    &mut recorder,
                )
                .unwrap();
            assert_eq!(output.recorder_event, None);
        }
        assert_eq!(recorder.tick_count(), 3);
        assert_eq!(
            recorder.stop_recording(),
            crate::session::RecorderEvent::Saved
        );
        assert_eq!(
            recorder.stop_recording(),
            crate::session::RecorderEvent::SaveFailed
        );

        let f9_initial = active.local_walk_pmove_state().unwrap();
        assert_eq!(
            recorder.start_for_generation(
                identity,
                Some(f9_initial),
                Some(f9_path.clone()),
                generation,
            ),
            crate::session::RecorderEvent::Started
        );
        for tick in 3..6 {
            active
                .step(
                    MonoTime(Duration::from_millis(tick * 8)),
                    Duration::from_millis(8),
                    WalkCommand {
                        forward: -0.25,
                        right: 0.5,
                        view_angles: qf_math::ViewAngles::new(-3.0, 117.0, 0.0),
                        ..WalkCommand::default()
                    },
                    &mut PlayerInput::default,
                    &mut recorder,
                )
                .unwrap();
        }
        assert_eq!(recorder.tick_count(), 3);
        assert_eq!(
            recorder.stop_recording(),
            crate::session::RecorderEvent::Saved
        );

        let replay_world = BspWorld::new(&active.state.content.map.bsp);
        for (path, expected_initial) in [(launch_path, initial), (f9_path, f9_initial)] {
            let text = std::fs::read_to_string(path).unwrap();
            let recording = Recording::from_text(&text).unwrap();
            assert_eq!(recording.initial.state, expected_initial);
            assert_eq!(recording.ticks.len(), 3);
            let replayed = replay(
                &replay_world,
                &qf_sim::movement::pmove::PmoveRules::default(),
                &recording,
            );
            assert_eq!(replayed.len(), recording.ticks.len());
            for (replayed, recorded) in replayed.iter().zip(&recording.ticks) {
                assert_eq!(replayed, &recorded.result);
            }
        }
    }

    #[test]
    fn recording_discontinuities_flush_before_bad_ticks_and_leave_replay_clean() {
        use qf_sim::recording::{Recording, replay};

        struct RecordingFiles(Vec<std::path::PathBuf>);
        impl Drop for RecordingFiles {
            fn drop(&mut self) {
                for path in &self.0 {
                    let _ = std::fs::remove_file(path);
                }
            }
        }

        static NEXT_RECORDING_ID: AtomicU64 = AtomicU64::new(0);
        for kind in [
            "correction",
            "subthreshold",
            "gravity",
            "movement-lock",
            "teleport",
            "death",
            "spectator",
            "noclip",
            "nonpredicted",
        ] {
            let mut active = snapshot_fixture();
            let id = NEXT_RECORDING_ID.fetch_add(1, Ordering::Relaxed);
            let prefix = format!("round3-discontinuity-{kind}-{}-{id}", std::process::id());
            let first_path = std::env::temp_dir().join(format!("{prefix}-before.qfrec"));
            let second_path = std::env::temp_dir().join(format!("{prefix}-after.qfrec"));
            let _files = RecordingFiles(vec![first_path.clone(), second_path.clone()]);
            let identity = active.loaded_map().identity.clone();
            let initial = active.local_walk_pmove_state().unwrap();
            let mut recorder = MovementRecorder::default();
            assert_eq!(
                recorder.start_for_generation(
                    identity.clone(),
                    Some(initial),
                    Some(first_path.clone()),
                    active.spawn_count(),
                ),
                crate::session::RecorderEvent::Started
            );

            for tick in 0..2 {
                let output = active
                    .step(
                        MonoTime(Duration::from_millis(tick * 8)),
                        Duration::from_millis(8),
                        WalkCommand {
                            forward: 0.5,
                            right: -0.25,
                            ..WalkCommand::default()
                        },
                        &mut PlayerInput::default,
                        &mut recorder,
                    )
                    .unwrap();
                assert_eq!(output.recorder_event, None);
            }
            assert_eq!(recorder.tick_count(), 2);

            let mut authoritative = active.state.world.local_player.clone();
            authoritative.pmove = active.local_walk_pmove_state().unwrap();
            match kind {
                "correction" => authoritative.pmove.origin.x += 8.0,
                "subthreshold" => authoritative.pmove.origin.x += 0.000_01,
                "gravity" => authoritative.pmove.gravity = 400,
                "movement-lock" => {
                    authoritative.movement_locked = true;
                    authoritative.pmove.stats.features &= !qf_sim::movement::pmove::PMFEAT_WALLJUMP;
                    authoritative.pmove.stats.max_speed = 0;
                    authoritative.pmove.stats.dash_speed = 0;
                }
                "teleport" => {
                    authoritative.teleport_seq = authoritative.teleport_seq.wrapping_add(1)
                }
                "death" => {
                    authoritative.alive = false;
                    authoritative.health = 0;
                    authoritative.pmove.pm_type = PmType::Freeze;
                }
                "spectator" => {
                    authoritative.team = Team::Spectator;
                    authoritative.pmove.pm_type = PmType::Spectator;
                }
                "noclip" => authoritative.noclip = true,
                "nonpredicted" => authoritative.pmove.flags |= PMF_NO_PREDICTION,
                _ => unreachable!(),
            }
            queue_full_snapshot(&mut active, 1, 1, authoritative);

            let output = active
                .step(
                    MonoTime(Duration::from_millis(16)),
                    Duration::from_millis(8),
                    WalkCommand {
                        forward: -0.75,
                        ..WalkCommand::default()
                    },
                    &mut PlayerInput::default,
                    &mut recorder,
                )
                .unwrap();
            assert_eq!(
                output.recorder_event,
                Some(crate::session::RecorderEvent::Saved),
                "{kind}"
            );
            assert!(!recorder.is_recording(), "{kind}");

            let replay_bsp = std::sync::Arc::clone(&active.state.content.map.bsp);
            let replay_world = BspWorld::new(&replay_bsp);
            let replay_segment = |path: &std::path::Path, expected_ticks| {
                let text = std::fs::read_to_string(path).unwrap();
                let recording = Recording::from_text(&text).unwrap();
                assert_eq!(recording.ticks.len(), expected_ticks, "{kind}");
                let replayed = replay(
                    &replay_world,
                    &qf_sim::movement::pmove::PmoveRules::default(),
                    &recording,
                );
                assert_eq!(replayed.len(), recording.ticks.len(), "{kind}");
                for (replayed, recorded) in replayed.iter().zip(&recording.ticks) {
                    assert_eq!(replayed, &recorded.result, "{kind}");
                }
            };
            replay_segment(&first_path, 2);
            if matches!(kind, "death" | "spectator" | "noclip" | "nonpredicted") {
                let mut respawn = active.state.world.local_player.clone();
                respawn.alive = true;
                respawn.health = 100;
                respawn.team = Team::Alpha;
                respawn.pmove = active
                    .state
                    .prediction
                    .pmove_state()
                    .copied()
                    .unwrap_or(respawn.pmove);
                respawn.pmove.pm_type = PmType::Normal;
                respawn.pmove.flags &= !PMF_NO_PREDICTION;
                respawn.noclip = false;
                queue_full_snapshot(&mut active, 2, 2, respawn);
                let output = active
                    .step(
                        MonoTime(Duration::from_millis(24)),
                        Duration::ZERO,
                        WalkCommand::default(),
                        &mut PlayerInput::default,
                        &mut recorder,
                    )
                    .unwrap();
                assert_eq!(output.recorder_event, None);
                assert!(active.local_walk_pmove_state().is_some());
                active.clear_pending_recording_discontinuity();
            }

            let next_initial = active.local_walk_pmove_state().unwrap();
            assert_eq!(
                recorder.start_for_generation(
                    identity,
                    Some(next_initial),
                    Some(second_path.clone()),
                    active.spawn_count(),
                ),
                crate::session::RecorderEvent::Started,
                "{kind}"
            );
            let next_start_ms = if matches!(kind, "death" | "spectator" | "noclip" | "nonpredicted")
            {
                32
            } else {
                24
            };
            for tick in 0..2 {
                active
                    .step(
                        MonoTime(Duration::from_millis(next_start_ms + tick * 8)),
                        Duration::from_millis(8),
                        WalkCommand {
                            forward: -0.25,
                            right: 0.5,
                            ..WalkCommand::default()
                        },
                        &mut PlayerInput::default,
                        &mut recorder,
                    )
                    .unwrap();
            }
            assert_eq!(recorder.tick_count(), 2, "{kind}");
            assert_eq!(
                recorder.stop_recording(),
                crate::session::RecorderEvent::Saved,
                "{kind}"
            );
            replay_segment(&second_path, 2);
        }
    }
    #[test]
    fn authenticated_new_generation_datagrams_flush_and_terminate() {
        use qf_sim::recording::{Recording, replay};

        struct RecordingFile(std::path::PathBuf);
        impl Drop for RecordingFile {
            fn drop(&mut self) {
                let _ = std::fs::remove_file(&self.0);
            }
        }

        static NEXT_RECORDING_ID: AtomicU64 = AtomicU64::new(0);
        for kind in ["reliable", "snapshot"] {
            let active = snapshot_fixture();
            let token = active.state.core.token;
            let expected = active.spawn_count();
            let received = SpawnCount(NonZeroU32::new(2).unwrap());
            let identity = active.loaded_map().identity.clone();
            let initial = active.local_walk_pmove_state().unwrap();
            let bsp = std::sync::Arc::clone(&active.state.content.map.bsp);
            let datagram = match kind {
                "reliable" => encoded_server_reliable(
                    token,
                    MonoTime::ZERO,
                    S2CReliable::ServerData {
                        spawn_count: received,
                        gametype: active.state.spec.gametype.clone(),
                        flags: active.state.spec.flags,
                        map_name: active.state.spec.map_name.clone(),
                        map_entry: active.state.spec.map_entry.clone(),
                        map_sha256: active.state.spec.map_sha256,
                        content_manifest: active.state.spec.content_manifest.clone(),
                        content_http_url: active.state.spec.content_http_url.clone(),
                        server_info: active.state.spec.server_info.clone(),
                        max_clients: active.state.spec.max_clients,
                        local_slot: active.state.spec.local_slot,
                        options_schema: active.state.spec.options_schema.clone(),
                    },
                ),
                "snapshot" => encoded_server_snapshot(
                    token,
                    MonoTime::ZERO,
                    SnapshotPacket {
                        spawn_count: received,
                        server_tick: 1,
                        base_tick: None,
                        acked_cmd_seq: 0,
                        local_player: active.state.world.local_player.clone(),
                        roster_upserts: Vec::new(),
                        roster_removed: Vec::new(),
                        movers: Vec::new(),
                        movers_removed: Vec::new(),
                        projectiles_upserted: Vec::new(),
                        projectiles_removed: Vec::new(),
                        entity_visibility:
                            qf_protocol::messages::EntityVisibilityWire::FullBitset {
                                lump_count: 0,
                                bits: Vec::new(),
                            },
                        dynamic_models_upserted: Vec::new(),
                        dynamic_models_removed: Vec::new(),
                        gametype_hud: None,
                    },
                ),
                _ => unreachable!(),
            };
            let path = std::env::temp_dir().join(format!(
                "round4-generation-{kind}-{}-{}.qfrec",
                std::process::id(),
                NEXT_RECORDING_ID.fetch_add(1, Ordering::Relaxed)
            ));
            let _file = RecordingFile(path.clone());
            let mut recorder = MovementRecorder::default();
            assert_eq!(
                recorder.start_for_generation(
                    identity,
                    Some(initial),
                    Some(path.clone()),
                    expected
                ),
                crate::session::RecorderEvent::Started
            );
            let client_socket = UdpSocket::bind("127.0.0.1:0").unwrap();
            client_socket.set_nonblocking(true).unwrap();
            let client_addr = client_socket.local_addr().unwrap();
            let server_socket = UdpSocket::bind("127.0.0.1:0").unwrap();
            let mut session = NetworkSession {
                phase: ClientPhase::Active(active),
                socket: client_socket,
                resources: ClientResources::new(AssetManager::new(), None),
                worker: None,
                worker_request_id: None,
                recorder,
                local_server: None,
                clock_origin: Instant::now(),
                shutdown: false,
            };
            server_socket.send_to(&datagram, client_addr).unwrap();

            let error = session.pump(MonoTime::ZERO).unwrap_err();
            assert!(matches!(
                error,
                ConnectionError::GenerationChanged { expected: old, received: new }
                    if old == expected && new == received
            ));
            assert!(!session.recorder.is_recording());
            assert!(session.active().is_none());
            assert!(matches!(session.status(), ConnectionUiStatus::Error(_)));
            let recording = Recording::from_text(&std::fs::read_to_string(path).unwrap()).unwrap();
            assert!(recording.ticks.is_empty());
            let replayed = replay(&BspWorld::new(&bsp), &PmoveRules::default(), &recording);
            assert!(replayed.is_empty());
        }
    }
    #[test]
    fn mover_contact_stops_before_the_first_unreplayable_static_tick() {
        use qf_sim::recording::{Recording, replay};

        struct RecordingFile(std::path::PathBuf);
        impl Drop for RecordingFile {
            fn drop(&mut self) {
                let _ = std::fs::remove_file(&self.0);
            }
        }

        static NEXT_RECORDING_ID: AtomicU64 = AtomicU64::new(0);
        let mut active = snapshot_fixture();
        let initial = PmoveState::new(Vec3::new(0.0, 0.0, 32.0));
        active.state.world.local_player.pmove = initial;
        active.state.prediction = ClientPrediction::new(
            &active.state.world.local_player,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );
        active.state.world.movers.insert(
            7,
            MoverPose {
                entity: 7,
                model: 1,
                origin: Vec3::ZERO,
                angles: Vec3::ZERO,
            },
        );
        let path = std::env::temp_dir().join(format!(
            "round4-mover-contact-{}-{}.qfrec",
            std::process::id(),
            NEXT_RECORDING_ID.fetch_add(1, Ordering::Relaxed)
        ));
        let _file = RecordingFile(path.clone());
        let mut recorder = MovementRecorder::default();
        assert_eq!(
            recorder.start_for_generation(
                active.loaded_map().identity.clone(),
                Some(initial),
                Some(path.clone()),
                active.spawn_count(),
            ),
            crate::session::RecorderEvent::Started
        );

        let output = active
            .step(
                MonoTime(Duration::ZERO),
                Duration::from_millis(8),
                WalkCommand::default(),
                &mut PlayerInput::default,
                &mut recorder,
            )
            .unwrap();
        assert_eq!(
            output.recorder_event,
            Some(crate::session::RecorderEvent::Saved)
        );
        assert!(!recorder.is_recording());
        let recording = Recording::from_text(&std::fs::read_to_string(path).unwrap()).unwrap();
        assert_eq!(recording.initial.state, initial);
        assert!(recording.ticks.is_empty());
        let replayed = replay(
            &BspWorld::new(&active.state.content.map.bsp),
            &PmoveRules::default(),
            &recording,
        );
        assert!(replayed.is_empty());
    }
    #[test]
    fn custom_gametype_content_verifies_without_inventing_its_filter() {
        let active = snapshot_fixture_for_gametype(GametypeWire::Custom("arena_script".into()));

        assert_eq!(
            active.state.content.gametype,
            GametypeKind::Custom("arena_script".into())
        );
        assert_eq!(
            active.state.content.spec.gametype,
            GametypeWire::Custom("arena_script".into())
        );
        assert!(active.state.content.audio.initial_speaker_events.is_empty());
        assert!(active.state.content.audio.mover_specs.is_empty());
    }
    #[test]
    fn custom_candidate_visibility_defaults_hidden_beyond_authoritative_bitset() {
        let mut active = snapshot_fixture();
        active.state.content.candidate_lump_indices = vec![5, usize::from(u16::MAX) + 1];
        active.state.presented_visibility.insert(5, (true, 0, true));
        active.state.initial_visibility_pending = true;

        let mut recorder = MovementRecorder::default();
        let output = active
            .step(
                MonoTime::ZERO,
                Duration::ZERO,
                WalkCommand::default(),
                &mut || PlayerInput::default(),
                &mut recorder,
            )
            .unwrap();

        assert_eq!(
            active.visibility(),
            vec![(5, true), (usize::from(u16::MAX) + 1, false)]
        );
        assert!(output.events.visibility.contains(&(5, false)));
        assert!(output.events.visibility.contains(&(5, true)));
        assert!(
            output
                .events
                .visibility
                .contains(&(usize::from(u16::MAX) + 1, false))
        );
    }

    #[test]
    fn redacted_remote_player_has_no_snapshot_or_network_pose_fallback() {
        let mut active = snapshot_fixture();
        let slot = SlotId::new(3).unwrap();
        active.state.world.players.insert(
            slot.as_u8(),
            qf_protocol::PlayerRosterEntry {
                slot,
                name: Some("hidden".into()),
                is_bot: false,
                team: Team::Beta,
                alive: true,
                ready: false,
                is_carrier: true,
                teleport_seq: 0,
                pose: None,
            },
        );

        let snapshot = active.snapshot();
        assert!(!snapshot.players.iter().any(|player| player.slot == 3));
        assert!(
            !active
                .network_players()
                .iter()
                .any(|player| player.slot == 3)
        );
    }
    fn prediction_with_commands(count: usize, first_seq: u32) -> ClientPrediction {
        let snapshot = qf_protocol::LocalPlayerSnap {
            pmove: PmoveState::new(Vec3::ZERO),
            noclip: false,
            alive: true,
            team: Team::Alpha,
            health: 100,
            armor: 0,
            can_shoot: true,
            movement_locked: false,
            is_ready: false,
            can_ready: false,
            teleport_seq: 0,
            inventory: qf_protocol::InventoryWire::Absent,
        };
        let mut prediction = ClientPrediction::new(
            &snapshot,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );
        for index in 0..count {
            let command = qf_protocol::UserCmd {
                cmd_seq: first_seq.wrapping_add(index as u32),
                client_tick: index as u32,
                walk: WalkCommand::default(),
                weapon: PlayerInput::default(),
            };
            prediction.predict(&OpenWorld, command).unwrap();
        }
        prediction
    }

    fn established_core(token: SessionToken, now: MonoTime) -> EstablishedCore {
        EstablishedCore {
            endpoint: SessionEndpoint::<C2SReliable, S2CReliable>::new(token, now),
            client_id: ClientId(NonZeroU32::new(4).unwrap()),
            token,
            slot: SlotId::new(2).unwrap(),
            sim_hz: 125,
            snapshot_hz: 20,
            config: config(),
            last_now: now,
            last_receive: now,
            timed_out: false,
            disconnected: None,
            tick: 0,
            reliable: VecDeque::new(),
            snapshots: VecDeque::new(),
            outbound: VecDeque::with_capacity(MAX_PENDING_USERCMD_BATCHES),
            queued_cmd_seq: None,
            recent_usercmds: VecDeque::with_capacity(4),
            redundant_tail: 0,
            pending_usercmd_handoff: false,
            pending_usercmd_count: 0,
            last_handed_off_cmd_seq: None,
            full_snapshot_retry_pending: false,
            #[cfg(test)]
            force_usercmd_buffer_full: false,
            full_snapshot_requested: false,
        }
    }

    fn receive_usercmd_batch(
        core: &mut EstablishedCore,
        receiver: &mut SessionEndpoint<S2CReliable, C2SReliable>,
        now: MonoTime,
    ) -> Option<qf_protocol::UserCmdBatch> {
        let mut scratch = [0_u8; MAX_DATAGRAM];
        let length = core.poll_transmit(now, &mut scratch).unwrap()?;
        let events = receiver.handle_datagram(now, &scratch[..length]).unwrap();
        core.confirm_transmit(true);
        match events.unreliable {
            Some(UnreliableBody::UserCmdBatch(batch)) => Some(batch),
            _ => None,
        }
    }

    fn wire_batches_for_catch_up(count: usize, first_seq: u32) -> Vec<Vec<u32>> {
        let now = MonoTime::ZERO;
        let token = SessionToken(NonZeroU32::new(8).unwrap());
        let mut sender = established_core(token, now);
        sender
            .enqueue_prediction_commands(&prediction_with_commands(count, first_seq))
            .unwrap();
        let mut receiver = SessionEndpoint::<S2CReliable, C2SReliable>::new(token, now);
        let mut wire_batches = Vec::new();
        let mut now = now;
        while !sender.outbound.is_empty() || sender.redundant_tail > 0 {
            let batch = receive_usercmd_batch(&mut sender, &mut receiver, now).unwrap();
            assert!((1..=4).contains(&batch.cmds.len()));
            wire_batches.push(batch.cmds.iter().map(|command| command.cmd_seq).collect());
            now = MonoTime(now.0 + Duration::from_millis(1));
        }
        wire_batches
    }

    fn first_seen_sequences(wire_batches: &[Vec<u32>]) -> Vec<u32> {
        let mut seen = BTreeSet::new();
        let mut first_seen = Vec::new();
        for batch in wire_batches {
            assert!((1..=4).contains(&batch.len()));
            for sequence in batch {
                if seen.insert(*sequence) {
                    first_seen.push(*sequence);
                }
            }
        }
        first_seen
    }

    fn prediction_with_weapons(
        count: usize,
        first_seq: u32,
        first_weapon: PlayerInput,
    ) -> ClientPrediction {
        let snapshot = qf_protocol::LocalPlayerSnap {
            pmove: PmoveState::new(Vec3::ZERO),
            noclip: false,
            alive: true,
            team: Team::Alpha,
            health: 100,
            armor: 0,
            can_shoot: true,
            movement_locked: false,
            is_ready: false,
            can_ready: false,
            teleport_seq: 0,
            inventory: qf_protocol::InventoryWire::Absent,
        };
        let mut prediction = ClientPrediction::new(
            &snapshot,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );
        for index in 0..count {
            prediction
                .predict(
                    &OpenWorld,
                    qf_protocol::UserCmd {
                        cmd_seq: first_seq.wrapping_add(index as u32),
                        client_tick: index as u32,
                        walk: WalkCommand::default(),
                        weapon: if index == 0 {
                            first_weapon
                        } else {
                            catchup_weapon(&first_weapon, index, first_weapon.fire)
                        },
                    },
                )
                .unwrap();
        }
        prediction
    }

    fn assert_last_fresh_batch_loss_recovery(
        count: usize,
        first_seq: u32,
        first_weapon: PlayerInput,
    ) {
        assert!(count >= 4);
        let token = SessionToken(NonZeroU32::new(9).unwrap());
        let mut sender = established_core(token, MonoTime::ZERO);
        sender
            .enqueue_prediction_commands(&prediction_with_weapons(count, first_seq, first_weapon))
            .unwrap();
        let mut receiver = SessionEndpoint::<S2CReliable, C2SReliable>::new(token, MonoTime::ZERO);
        let mut scratch = [0_u8; MAX_DATAGRAM];
        let mut received = Vec::new();
        let mut selected = None;
        let mut datagram = 0;
        let mut now = MonoTime::ZERO;
        let fresh_datagrams = count.div_ceil(4);
        let baseline_datagrams = fresh_datagrams + 3;
        let dropped = fresh_datagrams - 1;

        while !sender.outbound.is_empty() || sender.redundant_tail > 0 {
            let length = sender.poll_transmit(now, &mut scratch).unwrap().unwrap();
            sender.confirm_transmit(true);
            if datagram != dropped {
                let events = receiver.handle_datagram(now, &scratch[..length]).unwrap();
                if let Some(UnreliableBody::UserCmdBatch(batch)) = events.unreliable {
                    for command in batch.cmds {
                        if received.last().is_none_or(|sequence| {
                            (command.cmd_seq.wrapping_sub(*sequence) as i32) > 0
                        }) {
                            assert_eq!(
                                command.cmd_seq,
                                received
                                    .last()
                                    .map_or(first_seq, |sequence| sequence.wrapping_add(1))
                            );
                            if command.cmd_seq == first_seq {
                                selected = Some(command.weapon);
                            }
                            received.push(command.cmd_seq);
                        }
                    }
                }
            }
            datagram += 1;
            now = MonoTime(now.0 + Duration::from_millis(1));
        }

        assert_eq!(datagram, baseline_datagrams);
        assert_eq!(
            received,
            (0..count)
                .map(|offset| first_seq.wrapping_add(offset as u32))
                .collect::<Vec<_>>()
        );
        assert_eq!(selected, Some(first_weapon));
    }
    fn encoded_server_reliable(
        token: SessionToken,
        now: MonoTime,
        message: S2CReliable,
    ) -> Vec<u8> {
        let mut endpoint = SessionEndpoint::<S2CReliable, C2SReliable>::new(token, now);
        endpoint.queue_reliable(&message).unwrap();
        let mut bytes = [0_u8; MAX_DATAGRAM];
        let length = endpoint
            .poll_transmit(now, 0, None, &mut bytes)
            .unwrap()
            .unwrap();
        bytes[..length].to_vec()
    }

    fn encoded_server_snapshot(
        token: SessionToken,
        now: MonoTime,
        packet: SnapshotPacket,
    ) -> Vec<u8> {
        let mut endpoint = SessionEndpoint::<S2CReliable, C2SReliable>::new(token, now);
        let mut bytes = [0_u8; MAX_DATAGRAM];
        let tick = packet.server_tick;
        let length = endpoint
            .poll_transmit(
                now,
                tick,
                Some(&UnreliableBody::Snapshot(packet)),
                &mut bytes,
            )
            .unwrap()
            .unwrap();
        bytes[..length].to_vec()
    }
    fn config() -> ConnectConfig {
        ConnectConfig {
            addr: "127.0.0.1:27910".parse().unwrap(),
            nonce: 91,
            name: "net-test".into(),
            user_info: vec![("name".into(), "net-test".into())],
            password: None,
            initial_team: Some(Team::Alpha),
            no_downloads: true,
            downloads_dir: None,
        }
    }

    fn handshake_datagram(message: &HandshakeMsg) -> Vec<u8> {
        let session_token = match message {
            HandshakeMsg::Welcome { session_token, .. }
            | HandshakeMsg::Disconnect { session_token, .. } => session_token.get(),
            _ => 0,
        };
        let header = PacketHeader {
            kind: PacketKind::Handshake,
            payload_len: 0,
            sequence: 0,
            ack: 0,
            ack_bits: 0,
            session_token,
            tick: 0,
        };
        let mut bytes = [0_u8; MAX_DATAGRAM];
        let length = qf_protocol::encode_handshake_datagram(header, message, &mut bytes).unwrap();
        bytes[..length].to_vec()
    }

    #[test]
    fn snapshot_projects_exact_local_origin_for_each_movement_mode() {
        let origin = Vec3::new(17.25, -8.5, 91.75);
        let mut frozen = PmoveState::new(origin);
        frozen.pm_type = PmType::Freeze;
        frozen.view_height = 0.0;
        frozen.stats.zoom_time = 11;

        let mut non_predicted = PmoveState::new(origin);
        non_predicted.flags |= PMF_NO_PREDICTION;
        non_predicted.view_height = 19.25;
        non_predicted.stats.zoom_time = 13;

        let mut walking = PmoveState::new(origin);
        walking.stats.zoom_time = 17;

        let noclip = PmoveState::new(origin);
        let cases = [
            ("frozen", frozen, false, false, false, 0, true),
            ("non-predicted", non_predicted, false, false, false, 0, true),
            ("walking", walking, false, true, false, 17, true),
            ("noclip", noclip, true, false, true, 0, false),
        ];
        let mut conn = snapshot_fixture();

        for (name, pmove, authoritative_noclip, is_walking, is_noclip, zoom_time, has_pmove) in
            cases
        {
            let local_player = qf_protocol::LocalPlayerSnap {
                pmove,
                noclip: authoritative_noclip,
                alive: true,
                team: Team::Alpha,
                health: 100,
                armor: 0,
                can_shoot: true,
                movement_locked: false,
                is_ready: false,
                can_ready: false,
                teleport_seq: 0,
                inventory: qf_protocol::InventoryWire::Absent,
            };
            conn.state.world.local_player = local_player.clone();
            conn.state.prediction = ClientPrediction::new(
                &local_player,
                RoleState::Playing {
                    alive: true,
                    can_shoot: true,
                },
            );

            let snapshot = conn.snapshot();
            let local = snapshot
                .players
                .iter()
                .find(|player| player.is_local)
                .expect("local player must be in snapshot");

            assert_eq!(
                conn.state.prediction.origin(),
                origin,
                "{name} predicted origin"
            );
            assert_eq!(local.origin, origin, "{name} snapshot origin");
            assert_eq!(
                conn.state.prediction.is_walking(),
                is_walking,
                "{name} walking mode"
            );
            assert_eq!(
                conn.state.prediction.noclip(),
                is_noclip,
                "{name} noclip mode"
            );
            assert_eq!(
                conn.state.prediction.zoom_time(),
                zoom_time,
                "{name} zoom timer"
            );
            assert_eq!(
                conn.state
                    .prediction
                    .pmove_state()
                    .map(|state| state.origin),
                has_pmove.then_some(origin),
                "{name} pmove state"
            );
        }
    }
    #[test]
    fn five_tick_catch_up_is_encoded_and_received_without_losing_fresh_commands() {
        let wire = wire_batches_for_catch_up(5, 10);
        assert_eq!(
            &wire[..5],
            [
                vec![10, 11, 12, 13],
                vec![11, 12, 13, 14],
                vec![12, 13, 14],
                vec![13, 14],
                vec![14],
            ]
        );
        assert_eq!(wire.len(), 5);
        assert_eq!(first_seen_sequences(&wire), vec![10, 11, 12, 13, 14]);
    }

    #[test]
    fn sixty_four_tick_catch_up_is_encoded_and_received_in_chronological_batches() {
        let wire = wire_batches_for_catch_up(64, 100);
        assert_eq!(wire.len(), 19);
        assert_eq!(wire[0], vec![100, 101, 102, 103]);
        assert!(wire[..16].iter().all(|batch| batch.len() == 4));
        assert_eq!(wire[16], vec![161, 162, 163]);
        assert_eq!(wire[17], vec![162, 163]);
        assert_eq!(wire[18], vec![163]);
        assert_eq!(first_seen_sequences(&wire), (100..164).collect::<Vec<_>>());
        for sequence in 100..164 {
            let positions: Vec<_> = wire
                .iter()
                .enumerate()
                .filter_map(|(index, batch)| batch.contains(&sequence).then_some(index))
                .collect();
            assert!((1..=4).contains(&positions.len()), "sequence {sequence}");
            assert!(positions.windows(2).all(|pair| pair[1] == pair[0] + 1));
        }
    }

    #[test]
    fn full_outbound_queue_coalesces_and_marks_prediction_gap() {
        let mut prediction = prediction_with_commands(MAX_PENDING_USERCMD_BATCHES, 1);
        let mut core = established_core(SessionToken(NonZeroU32::new(8).unwrap()), MonoTime::ZERO);
        assert_eq!(core.enqueue_prediction_commands(&prediction).unwrap(), None);
        prediction
            .predict(
                &OpenWorld,
                qf_protocol::UserCmd {
                    cmd_seq: 129,
                    client_tick: 129,
                    walk: WalkCommand::default(),
                    weapon: PlayerInput::default(),
                },
            )
            .unwrap();
        let gap = core.enqueue_prediction_commands(&prediction).unwrap();
        assert_eq!(gap, Some(1));
        prediction.mark_replay_gap(gap.unwrap());
        assert_eq!(core.outbound.len(), MAX_PENDING_USERCMD_BATCHES);
        assert_eq!(core.outbound.front().unwrap().cmds[0].cmd_seq, 2);
        assert_eq!(prediction.replay_gap(), Some(1));
    }

    #[test]
    fn outbound_coalescing_keeps_latest_walk_and_defined_weapon_aggregate() {
        let older = qf_protocol::UserCmd {
            cmd_seq: 40,
            client_tick: 40,
            walk: WalkCommand {
                forward: 0.25,
                up: 1.0,
                ..WalkCommand::default()
            },
            weapon: PlayerInput {
                fire: true,
                select: Some(WeaponId::RocketLauncher),
                cycle: 2,
            },
        };
        let newer = qf_protocol::UserCmd {
            cmd_seq: 41,
            client_tick: 41,
            walk: WalkCommand {
                forward: 0.75,
                ..WalkCommand::default()
            },
            weapon: PlayerInput {
                fire: false,
                select: None,
                cycle: 1,
            },
        };
        let merged = merge_usercmds(older, newer);
        assert_eq!((merged.cmd_seq, merged.client_tick), (41, 41));
        assert_eq!(merged.walk.forward, 0.75);
        assert_eq!(merged.walk.up, 1.0);
        assert_eq!(merged.weapon.select, Some(WeaponId::RocketLauncher));
        assert_eq!(merged.weapon.cycle, 3);
        assert!(merged.weapon.fire);
    }

    #[test]
    fn catch_up_command_sequences_wrap_without_reordering_or_loss() {
        let first = u32::MAX - 2;
        let wire = wire_batches_for_catch_up(5, first);
        let expected: Vec<_> = (0..5).map(|offset| first.wrapping_add(offset)).collect();
        assert_eq!(first_seen_sequences(&wire), expected);
        assert_eq!(wire.last().unwrap().last(), Some(&1));
    }

    #[test]
    fn redundant_tail_recovers_the_last_command_after_one_dropped_batch() {
        let first_weapon = PlayerInput {
            fire: true,
            select: Some(WeaponId::RocketLauncher),
            cycle: -1,
        };
        assert_last_fresh_batch_loss_recovery(5, 10, first_weapon);
    }

    #[test]
    fn single_datagram_loss_recovery_preserves_wrapped_sequences_and_one_shot_weapon() {
        assert_last_fresh_batch_loss_recovery(
            5,
            u32::MAX - 2,
            PlayerInput {
                fire: true,
                select: Some(WeaponId::Riotgun),
                cycle: 1,
            },
        );
    }

    #[test]
    fn would_block_retries_the_same_sliding_window_without_advancing() {
        let now = MonoTime::ZERO;
        let token = SessionToken(NonZeroU32::new(8).unwrap());
        let mut sender = established_core(token, now);
        sender
            .enqueue_prediction_commands(&prediction_with_commands(5, 70))
            .unwrap();
        let mut scratch = [0_u8; MAX_DATAGRAM];

        let _ = sender.poll_transmit(now, &mut scratch).unwrap().unwrap();
        sender.confirm_transmit(false);
        assert_eq!(sender.outbound.front().unwrap().cmds[0].cmd_seq, 70);

        let retry_now = MonoTime(Duration::from_millis(1));
        let batch = receive_usercmd_batch(
            &mut sender,
            &mut SessionEndpoint::new(token, now),
            retry_now,
        )
        .unwrap();
        assert_eq!(
            batch
                .cmds
                .iter()
                .map(|command| command.cmd_seq)
                .collect::<Vec<_>>(),
            vec![70, 71, 72, 73]
        );
        assert_eq!(sender.outbound.front().unwrap().cmds[0].cmd_seq, 74);
    }

    #[test]
    fn buffer_full_reliable_packet_preserves_the_fresh_cursor() {
        let now = MonoTime::ZERO;
        let token = SessionToken(NonZeroU32::new(8).unwrap());
        let mut sender = established_core(token, now);
        sender.force_usercmd_buffer_full = true;
        sender
            .enqueue_prediction_commands(&prediction_with_commands(5, 80))
            .unwrap();
        let mut scratch = [0_u8; MAX_DATAGRAM];

        assert_eq!(sender.poll_transmit(now, &mut scratch).unwrap(), None);
        assert!(!sender.pending_usercmd_handoff);
        assert_eq!(sender.outbound.front().unwrap().cmds[0].cmd_seq, 80);
        sender.confirm_transmit(true);
        assert_eq!(sender.outbound.front().unwrap().cmds[0].cmd_seq, 80);
    }
    #[test]
    fn failed_handoff_retains_the_same_four_fresh_commands() {
        let start = MonoTime::ZERO;
        let token = SessionToken(NonZeroU32::new(8).unwrap());
        let mut sender = established_core(token, start);
        sender
            .enqueue_prediction_commands(&prediction_with_commands(24, 0))
            .unwrap();
        let mut receiver = SessionEndpoint::<S2CReliable, C2SReliable>::new(token, start);
        let mut scratch = [0_u8; MAX_DATAGRAM];

        let _ = sender.poll_transmit(start, &mut scratch).unwrap().unwrap();
        assert!(sender.pending_usercmd_handoff);
        sender.confirm_transmit(false);
        assert_eq!(sender.outbound.front().unwrap().cmds[0].cmd_seq, 0);

        let retry = receive_usercmd_batch(
            &mut sender,
            &mut receiver,
            MonoTime(Duration::from_millis(1)),
        )
        .unwrap();
        assert_eq!(
            retry.cmds.iter().map(|cmd| cmd.cmd_seq).collect::<Vec<_>>(),
            vec![0, 1, 2, 3]
        );
        assert_eq!(sender.outbound.front().unwrap().cmds[0].cmd_seq, 4);
    }

    #[test]
    fn repeated_hitches_are_capped_and_keep_only_sub_tick_remainder() {
        for remainder_ms in [0_u64, 3, 7] {
            let accumulator = bounded_accumulator(
                Duration::from_millis(remainder_ms),
                Duration::from_millis(2_000),
            );
            assert!(accumulator.as_nanos() / FIXED_TICK.as_nanos() <= 8);
            assert_eq!(
                accumulator.as_nanos() % FIXED_TICK.as_nanos(),
                u128::from(remainder_ms) * 1_000_000
            );
        }
        let normal = bounded_accumulator(Duration::from_millis(3), Duration::from_millis(5));
        assert_eq!(normal, Duration::from_millis(8));
    }

    #[test]
    fn pump_with_output_drains_effects_without_consuming_a_pending_preview() {
        let mut active = snapshot_fixture();
        let mut inventory = qf_sim::combat::Inventory::default();
        inventory.give_weapon(WeaponId::Machinegun, 10);
        inventory.tick(WeaponId::Machinegun.def().switch_up_ms);
        let mut local = active.state.world.local_player.clone();
        local.pmove = PmoveState::new(Vec3::new(0.0, 0.0, 100.0));
        local.inventory = qf_protocol::InventoryWire::Present(inventory.clone());
        active.state.world.local_player = local.clone();
        active.state.prediction = ClientPrediction::new(
            &local,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );
        let input = PlayerInput {
            fire: true,
            ..PlayerInput::default()
        };
        let mut preview_events = Vec::new();
        preview_local_shot(
            &mut active.state,
            input,
            ViewAngles::ZERO,
            MonoTime::ZERO,
            &mut preview_events,
        );
        assert!(active.state.pending_shot_preview.is_some());
        let server_tick = active.state.world.server_tick.wrapping_add(1);
        let acked_cmd_seq = active.state.world.acked_cmd_seq;
        let local = active.state.world.local_player.clone();
        queue_full_snapshot(&mut active, server_tick, acked_cmd_seq, local);
        active
            .state
            .effects
            .announcements
            .push("queued event".into());

        let client_socket = UdpSocket::bind("127.0.0.1:0").unwrap();
        client_socket.set_nonblocking(true).unwrap();
        let server_socket = UdpSocket::bind("127.0.0.1:0").unwrap();
        client_socket
            .connect(server_socket.local_addr().unwrap())
            .unwrap();
        let mut session = NetworkSession {
            phase: ClientPhase::Active(active),
            socket: client_socket,
            resources: ClientResources::new(AssetManager::new(), None),
            worker: None,
            worker_request_id: None,
            recorder: MovementRecorder::default(),
            local_server: None,
            clock_origin: Instant::now(),
            shutdown: false,
        };

        let output = session.pump_with_output(MonoTime::ZERO).unwrap();
        assert_eq!(output.announcements, vec!["queued event"]);
        let active = session.active().unwrap();
        assert!(active.state.pending_shot_preview.is_some());
        assert_eq!(active.state.accumulator, Duration::ZERO);
        assert!(active.state.prediction.usercmd_batch().is_none());

        let output = session
            .step_with_input(
                MonoTime(Duration::from_millis(8)),
                Duration::from_millis(8),
                SessionInput {
                    walk: WalkCommand::default(),
                    held_walk: WalkCommand::default(),
                    action_edges: (false, false),
                    fire_held: Some(false),
                    preview_weapon: input,
                },
                &mut || input,
            )
            .unwrap();
        assert!(output.events.weapons.is_empty());
        let active = session.active().unwrap();
        assert!(active.state.pending_shot_preview.is_none());
        assert_eq!(
            active
                .state
                .prediction
                .inventory()
                .unwrap()
                .ammo(WeaponId::Machinegun),
            9
        );
    }
    #[test]
    fn zero_tick_preview_is_reversible_and_matches_the_next_fresh_tick_once() {
        let mut conn = snapshot_fixture();
        let mut inventory = qf_sim::combat::Inventory::default();
        inventory.give_weapon(WeaponId::Machinegun, 10);
        inventory.tick(WeaponId::Machinegun.def().switch_up_ms);
        let mut local = conn.state.world.local_player.clone();
        local.pmove = PmoveState::new(Vec3::new(0.0, 0.0, 100.0));
        local.inventory = qf_protocol::InventoryWire::Present(inventory.clone());
        conn.state.world.local_player = local.clone();
        conn.state.prediction = ClientPrediction::new(
            &local,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );
        let input = PlayerInput {
            fire: true,
            ..PlayerInput::default()
        };
        let mut preview_events = Vec::new();
        preview_local_shot(
            &mut conn.state,
            input,
            ViewAngles::ZERO,
            MonoTime::ZERO,
            &mut preview_events,
        );
        assert_eq!(preview_events.len(), 2);
        assert!(matches!(
            preview_events[0],
            WeaponEvent::Fired {
                weapon: WeaponId::Machinegun,
                ..
            }
        ));
        assert!(matches!(
            preview_events[1],
            WeaponEvent::Tracer {
                weapon: WeaponId::Machinegun,
                ..
            }
        ));
        assert_eq!(conn.state.prediction.inventory(), Some(&inventory));
        assert!(conn.state.prediction.usercmd_batch().is_none());

        let mut repeated_preview = Vec::new();
        preview_local_shot(
            &mut conn.state,
            input,
            ViewAngles::ZERO,
            MonoTime::ZERO,
            &mut repeated_preview,
        );
        assert!(repeated_preview.is_empty());

        let mut recorder = MovementRecorder::default();
        let output = conn
            .step_with_input(
                MonoTime(Duration::from_millis(8)),
                Duration::from_millis(8),
                SessionInput {
                    walk: WalkCommand::default(),
                    held_walk: WalkCommand::default(),
                    action_edges: (false, false),
                    fire_held: Some(false),
                    preview_weapon: input,
                },
                &mut || input,
                &mut recorder,
            )
            .unwrap();
        assert!(output.events.weapons.is_empty());
        assert!(conn.state.pending_shot_preview.is_none());
        assert_eq!(
            conn.state
                .prediction
                .inventory()
                .unwrap()
                .ammo(WeaponId::Machinegun),
            9
        );
    }

    #[test]
    fn zero_tick_preview_uses_current_angles_and_survives_snapshot_echo_ordering() {
        let mut conn = snapshot_fixture();
        let mut inventory = qf_sim::combat::Inventory::default();
        inventory.give_weapon(WeaponId::Machinegun, 10);
        inventory.tick(WeaponId::Machinegun.def().switch_up_ms);
        let mut local = conn.state.world.local_player.clone();
        local.pmove = PmoveState::new(Vec3::new(0.0, 0.0, 100.0));
        local.inventory = qf_protocol::InventoryWire::Present(inventory.clone());
        conn.state.world.local_player = local.clone();
        conn.state.prediction = ClientPrediction::new(
            &local,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );
        let weapon_input = PlayerInput {
            fire: true,
            ..PlayerInput::default()
        };
        let view_angles = ViewAngles::new(12.0, 91.0, 0.0);
        let frame_input = SessionInput {
            walk: WalkCommand {
                view_angles,
                ..WalkCommand::default()
            },
            held_walk: WalkCommand {
                view_angles,
                ..WalkCommand::default()
            },
            action_edges: (false, false),
            fire_held: Some(false),
            preview_weapon: weapon_input,
        };
        let mut recorder = MovementRecorder::default();
        let preview = conn
            .step_with_input(
                MonoTime::ZERO,
                Duration::ZERO,
                frame_input,
                &mut || weapon_input,
                &mut recorder,
            )
            .unwrap();
        let fired = preview
            .events
            .weapons
            .iter()
            .find_map(|event| match event {
                WeaponEvent::Fired { direction, .. } => Some(*direction),
                _ => None,
            })
            .expect("zero-tick shot preview");
        assert!(fired.distance(view_angles.forward()) < 0.0001);
        assert!(conn.state.pending_shot_preview.is_some());

        let server_tick = conn.state.world.server_tick.wrapping_add(1);
        let acked_cmd_seq = conn.state.world.acked_cmd_seq;
        let authority = conn.state.world.local_player.clone();
        queue_full_snapshot(&mut conn, server_tick, acked_cmd_seq, authority);
        process_active_snapshots(&mut conn.state, MonoTime::ZERO).unwrap();
        let pending = conn
            .state
            .pending_shot_preview
            .expect("ordinary snapshot preserves preview token");

        let repeated = conn
            .step_with_input(
                MonoTime::ZERO,
                Duration::ZERO,
                frame_input,
                &mut || weapon_input,
                &mut recorder,
            )
            .unwrap();
        assert!(repeated.events.weapons.is_empty());
        assert_eq!(
            conn.state.pending_shot_preview.unwrap().command_seq,
            pending.command_seq
        );

        let local_slot = usize::from(conn.state.spec.local_slot.as_u8());
        apply_net_event_with_echo(
            &mut conn.state.effects,
            NetGameEvent::Weapon(WeaponEvent::Fired {
                player: local_slot,
                weapon: WeaponId::Machinegun,
                origin: Vec3::ZERO,
                direction: view_angles.forward(),
            }),
            NetEventContext {
                local_slot,
                server_tick: conn.state.world.server_tick,
                now: MonoTime::ZERO,
                shot_echo_credits: &mut conn.state.shot_echo_credits,
                presented_visibility: &mut conn.state.presented_visibility,
                emit_visibility_changes: false,
            },
        );
        assert!(conn.state.effects.events.weapons.is_empty());

        let fresh = conn
            .step_with_input(
                MonoTime(Duration::from_millis(8)),
                Duration::from_millis(8),
                frame_input,
                &mut || weapon_input,
                &mut recorder,
            )
            .unwrap();
        assert!(fresh.events.weapons.is_empty());
        assert!(conn.state.pending_shot_preview.is_none());
        assert_eq!(
            conn.state
                .prediction
                .inventory()
                .unwrap()
                .ammo(WeaponId::Machinegun),
            9
        );
    }

    #[test]
    fn reconciled_inventory_loss_invalidates_a_pending_preview() {
        let mut conn = snapshot_fixture();
        let mut inventory = qf_sim::combat::Inventory::default();
        inventory.give_weapon(WeaponId::Machinegun, 10);
        inventory.tick(WeaponId::Machinegun.def().switch_up_ms);
        let mut local = conn.state.world.local_player.clone();
        local.pmove = PmoveState::new(Vec3::new(0.0, 0.0, 100.0));
        local.inventory = qf_protocol::InventoryWire::Present(inventory);
        conn.state.world.local_player = local.clone();
        conn.state.prediction = ClientPrediction::new(
            &local,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );
        let input = PlayerInput {
            fire: true,
            ..PlayerInput::default()
        };
        let mut preview_events = Vec::new();
        preview_local_shot(
            &mut conn.state,
            input,
            ViewAngles::ZERO,
            MonoTime::ZERO,
            &mut preview_events,
        );
        assert!(conn.state.pending_shot_preview.is_some());

        let server_tick = conn.state.world.server_tick.wrapping_add(1);
        let acked_cmd_seq = conn.state.world.acked_cmd_seq;
        let mut authority = conn.state.world.local_player.clone();
        authority.inventory = qf_protocol::InventoryWire::Absent;
        queue_full_snapshot(&mut conn, server_tick, acked_cmd_seq, authority);
        process_active_snapshots(&mut conn.state, MonoTime::ZERO).unwrap();

        assert!(conn.state.pending_shot_preview.is_none());
        assert!(conn.state.shot_echo_credits.is_empty());
    }

    #[test]
    fn zero_tick_input_is_not_consumed() {
        let mut conn = snapshot_fixture();
        let mut recorder = MovementRecorder::default();
        let mut calls = 0;
        let output = conn
            .step_with_input(
                MonoTime::ZERO,
                Duration::ZERO,
                SessionInput::from_walk(WalkCommand::default()),
                &mut || {
                    calls += 1;
                    PlayerInput::default()
                },
                &mut recorder,
            )
            .unwrap();
        assert_eq!(calls, 0);
        assert_eq!(output.events.ticks, 0);
    }

    #[test]
    fn nonspatial_roster_includes_pose_redacted_players() {
        let mut active = snapshot_fixture();
        active.state.world.players.insert(
            1,
            qf_protocol::PlayerRosterEntry {
                slot: SlotId::new(1).unwrap(),
                name: Some("hidden-but-listed".into()),
                is_bot: false,
                team: Team::Beta,
                alive: true,
                ready: false,
                is_carrier: false,
                teleport_seq: 0,
                pose: None,
            },
        );
        let roster = project_roster(&active.state);
        let entry = roster.iter().find(|entry| entry.slot == 1).unwrap();
        assert_eq!(entry.name, "hidden-but-listed");
        assert_eq!(entry.team, Team::Beta);
        assert!(entry.alive);
    }

    #[test]
    fn actual_feedback_is_exported_without_spatial_data() {
        let mut output = SessionStepOutput::default();
        apply_net_event(
            &mut output,
            NetGameEvent::VictimDamage {
                victim: SlotId::new(2).unwrap(),
                applied_damage: 25.0,
            },
            2,
            8,
            &mut BTreeMap::new(),
            true,
        );
        assert_eq!(
            output.combat_feedback,
            vec![CombatFeedback::VictimDamage {
                victim: 2,
                applied_damage: 25.0
            }]
        );
        assert!(output.events.attributed_movement.is_empty());
    }

    #[test]
    fn echo_credits_are_type_weapon_slot_and_time_bounded() {
        let mut credits = VecDeque::from([ShotEchoCredit {
            weapon: WeaponId::Instagun,
            kind: ShotEchoKind::Fired,
            server_tick: 10,
            emitted_at: MonoTime(Duration::from_millis(100)),
            speculative: false,
        }]);
        let event = WeaponEvent::Fired {
            player: 2,
            weapon: WeaponId::Instagun,
            origin: Vec3::ZERO,
            direction: Vec3::Z,
        };
        let mut remote = event.clone();
        if let WeaponEvent::Fired { player, .. } = &mut remote {
            *player = 3;
        }
        assert!(!consume_local_shot_echo(
            &mut credits,
            &remote,
            2,
            11,
            MonoTime(Duration::from_millis(100)),
        ));
        assert!(!consume_local_shot_echo(
            &mut credits,
            &event,
            2,
            300,
            MonoTime(Duration::from_millis(100)),
        ));
        assert_eq!(credits.len(), 1);
        assert!(consume_local_shot_echo(
            &mut credits,
            &event,
            2,
            11,
            MonoTime(Duration::from_millis(101)),
        ));
        assert!(credits.is_empty());
        assert!(!consume_local_shot_echo(
            &mut credits,
            &event,
            2,
            11,
            MonoTime(Duration::from_secs(2)),
        ));
    }

    #[test]
    fn catch_up_weapon_select_and_cycle_are_once_only_and_taps_do_not_repeat() {
        let first = PlayerInput {
            fire: true,
            select: Some(WeaponId::RocketLauncher),
            cycle: -1,
        };
        assert_eq!(catchup_weapon(&first, 0, true), first);
        for tick in 1..64 {
            assert_eq!(
                catchup_weapon(&first, tick, true),
                PlayerInput {
                    fire: true,
                    select: None,
                    cycle: 0,
                }
            );
            assert!(!catchup_weapon(&first, tick, false).fire);
        }
    }

    fn pickup_event(pickup: u16, visible: bool) -> NetGameEvent {
        let event = if visible {
            qf_sim::combat::pickups::PickupEvent::Respawned {
                pickup: usize::from(pickup),
                item: qf_sim::combat::ItemId(0),
            }
        } else {
            qf_sim::combat::pickups::PickupEvent::PickedUp {
                pickup: usize::from(pickup),
                item: qf_sim::combat::ItemId(0),
                player: 0,
            }
        };
        NetGameEvent::Pickup {
            event,
            origin: Vec3::ZERO,
        }
    }

    #[test]
    fn pickup_visibility_reconciles_queued_snapshots_by_tick() {
        let mut presented = BTreeMap::from([(5, (true, 10, true))]);
        let mut output = SessionStepOutput::default();
        apply_net_event(
            &mut output,
            pickup_event(5, false),
            0,
            11,
            &mut presented,
            true,
        );
        reconcile_presented_visibility(
            &mut output.events.visibility,
            &mut presented,
            &BTreeMap::from([(5, true)]),
            12,
            true,
        );

        assert_eq!(output.events.visibility, vec![(5, false), (5, true)]);
        assert_eq!(presented.get(&5), Some(&(true, 12, true)));

        apply_net_event(
            &mut output,
            pickup_event(5, true),
            0,
            12,
            &mut presented,
            true,
        );
        assert_eq!(output.events.visibility, vec![(5, false), (5, true)]);
        assert_eq!(output.events.pickup_events.len(), 2);
        assert_eq!(output.events.pickup_sounds.len(), 2);

        let mut initial_visibility = Vec::new();
        append_presented_visibility(&mut initial_visibility, &presented);
        assert_eq!(initial_visibility, vec![(5, true)]);
    }

    #[test]
    fn pickup_visibility_accepts_equal_snapshot_ticks_and_suppresses_redundant_events() {
        let mut presented = BTreeMap::from([(5, (false, 10, true))]);
        let mut visibility = Vec::new();
        reconcile_presented_visibility(
            &mut visibility,
            &mut presented,
            &BTreeMap::from([(5, true)]),
            10,
            true,
        );
        assert_eq!(visibility, vec![(5, true)]);
        assert_eq!(presented.get(&5), Some(&(true, 10, true)));

        let mut output = SessionStepOutput::default();
        apply_net_event(
            &mut output,
            pickup_event(5, true),
            0,
            11,
            &mut presented,
            true,
        );
        assert_eq!(output.events.visibility, Vec::new());
        assert_eq!(presented.get(&5), Some(&(true, 11, false)));
        assert_eq!(output.events.pickup_events.len(), 1);
        assert_eq!(output.events.pickup_sounds.len(), 1);
    }

    #[test]
    fn pickup_event_before_first_snapshot_tracks_initial_visibility() {
        let mut presented = BTreeMap::new();
        let mut output = SessionStepOutput::default();
        apply_net_event(
            &mut output,
            pickup_event(5, false),
            0,
            11,
            &mut presented,
            false,
        );
        assert_eq!(output.events.visibility, Vec::new());
        assert_eq!(presented.get(&5), Some(&(false, 11, false)));

        apply_net_event(
            &mut output,
            pickup_event(5, true),
            0,
            12,
            &mut presented,
            false,
        );
        assert_eq!(output.events.visibility, Vec::new());
        assert_eq!(presented.get(&5), Some(&(true, 12, false)));
        assert_eq!(output.events.pickup_events.len(), 2);
        assert_eq!(output.events.pickup_sounds.len(), 2);
        let mut initial_visibility = Vec::new();
        append_presented_visibility(&mut initial_visibility, &presented);
        assert_eq!(initial_visibility, vec![(5, true)]);
    }

    #[test]
    fn early_pickup_visibility_survives_older_snapshot_then_is_corrected() {
        let mut presented = BTreeMap::from([(5, (true, 10, true))]);
        let mut output = SessionStepOutput::default();
        apply_net_event(
            &mut output,
            pickup_event(5, false),
            0,
            12,
            &mut presented,
            true,
        );
        reconcile_presented_visibility(
            &mut output.events.visibility,
            &mut presented,
            &BTreeMap::from([(5, true)]),
            11,
            true,
        );
        assert_eq!(presented.get(&5), Some(&(false, 12, false)));
        assert_eq!(output.events.visibility, vec![(5, false)]);

        reconcile_presented_visibility(
            &mut output.events.visibility,
            &mut presented,
            &BTreeMap::from([(5, true)]),
            13,
            true,
        );
        assert_eq!(presented.get(&5), Some(&(true, 13, true)));
        assert_eq!(output.events.visibility, vec![(5, false), (5, true)]);
    }

    #[test]
    fn same_tick_pickups_cannot_overwrite_snapshot_before_them() {
        let mut presented = BTreeMap::from([(5, (false, 10, true))]);
        let mut output = SessionStepOutput::default();

        apply_net_event(
            &mut output,
            pickup_event(5, true),
            0,
            10,
            &mut presented,
            true,
        );
        apply_net_event(
            &mut output,
            pickup_event(5, false),
            0,
            10,
            &mut presented,
            true,
        );

        assert_eq!(presented.get(&5), Some(&(false, 10, true)));
        assert_eq!(output.events.visibility, Vec::new());
    }

    #[test]
    fn ordered_same_tick_pickups_continue_then_snapshot_after_them_is_authoritative() {
        let mut presented = BTreeMap::new();
        let mut output = SessionStepOutput::default();

        apply_net_event(
            &mut output,
            pickup_event(5, true),
            0,
            10,
            &mut presented,
            true,
        );
        apply_net_event(
            &mut output,
            pickup_event(5, false),
            0,
            10,
            &mut presented,
            true,
        );

        assert_eq!(presented.get(&5), Some(&(false, 10, false)));
        reconcile_presented_visibility(
            &mut output.events.visibility,
            &mut presented,
            &BTreeMap::from([(5, true)]),
            10,
            true,
        );

        assert_eq!(presented.get(&5), Some(&(true, 10, true)));
        assert_eq!(
            output.events.visibility,
            vec![(5, true), (5, false), (5, true)]
        );
    }

    #[test]
    fn pickup_visibility_uses_strict_wrapping_tick_order() {
        let mut presented = BTreeMap::from([(5, (true, u32::MAX - 1, true))]);
        let mut output = SessionStepOutput::default();
        apply_net_event(
            &mut output,
            pickup_event(5, false),
            0,
            u32::MAX,
            &mut presented,
            true,
        );
        apply_net_event(
            &mut output,
            pickup_event(5, true),
            0,
            0,
            &mut presented,
            true,
        );
        apply_net_event(
            &mut output,
            pickup_event(5, false),
            0,
            u32::MAX,
            &mut presented,
            true,
        );

        assert_eq!(presented.get(&5), Some(&(true, 0, false)));
        assert_eq!(output.events.visibility, vec![(5, false), (5, true)]);
        assert_eq!(output.events.pickup_events.len(), 3);
        assert_eq!(output.events.pickup_sounds.len(), 3);
    }

    #[test]
    fn projected_loadout_preserves_order_of_primary_weapons() {
        let schema = [qf_protocol::GametypeOptionDef {
            id: "primary".into(),
            label: "Primary".into(),
            command: "primary".into(),
            kind: qf_protocol::OptionKind::MultiSelect { count: 2 },
            choices: Vec::new(),
        }];
        for pair in [
            ["rl", "lg"],
            ["lg", "rl"],
            ["rl", "eb"],
            ["eb", "rl"],
            ["lg", "eb"],
            ["eb", "lg"],
        ] {
            let values = BTreeMap::from([("primary".into(), format!("{} {}", pair[0], pair[1]))]);
            assert_eq!(project_loadout(&schema, &values).primary, pair);
        }
    }

    #[test]
    fn broadcast_teleport_trigger_does_not_claim_a_local_camera_rewrite() {
        let mut output = SessionStepOutput::default();
        let mut presented_visibility = BTreeMap::new();
        apply_net_event(
            &mut output,
            NetGameEvent::Trigger(qf_sim::entities::TriggerEvent::Teleport {
                entity: 7,
                actor: Some(0),
                origin: Vec3::new(1.0, 2.0, 3.0),
                destination: qf_sim::entities::Destination {
                    origin: Vec3::new(10.0, 20.0, 30.0),
                    angles: Vec3::ZERO,
                },
                velocity: Vec3::ZERO,
            }),
            0,
            0,
            &mut presented_visibility,
            true,
        );
        assert!(!output.view_rewritten);
        assert_eq!(output.events.triggers.len(), 1);
    }

    #[test]
    fn sans_io_handshake_uses_explicit_time_and_validates_rate_and_slot() {
        let now = MonoTime::ZERO;
        let mut phase = ClientPhase::connect(config(), now).unwrap();
        let mut scratch = [0_u8; MAX_DATAGRAM];
        let hello_len = phase.poll_transmit(now, &mut scratch).unwrap().unwrap();
        assert!(matches!(
            qf_protocol::decode_handshake_datagram(&scratch[..hello_len], None)
                .unwrap()
                .1,
            HandshakeMsg::Hello {
                client_nonce: 91,
                ..
            }
        ));

        let challenge = handshake_datagram(&HandshakeMsg::Challenge {
            client_nonce: 91,
            server_challenge: 17,
        });
        let challenge_time = MonoTime(Duration::from_millis(10));
        phase.handle_datagram(challenge_time, &challenge).unwrap();
        let connect_len = phase
            .poll_transmit(challenge_time, &mut scratch)
            .unwrap()
            .unwrap();
        assert!(matches!(
            qf_protocol::decode_handshake_datagram(&scratch[..connect_len], None)
                .unwrap()
                .1,
            HandshakeMsg::Connect {
                server_challenge: 17,
                ..
            }
        ));

        let welcome = HandshakeMsg::Welcome {
            client_id: ClientId(NonZeroU32::new(4).unwrap()),
            slot: SlotId::new(2).unwrap(),
            session_token: SessionToken(NonZeroU32::new(8).unwrap()),
            sim_hz: 125,
            snapshot_hz: 20,
        };
        let welcome_time = MonoTime(Duration::from_millis(20));
        phase
            .handle_datagram(welcome_time, &handshake_datagram(&welcome))
            .unwrap();
        assert!(matches!(phase, ClientPhase::AwaitingServerData(_)));
        assert!(matches!(
            phase.status(),
            ConnectionUiStatus::Connecting { .. }
        ));

        let mut invalid = ClientPhase::connect(config(), now).unwrap();
        let _ = invalid.poll_transmit(now, &mut scratch).unwrap();
        invalid.handle_datagram(challenge_time, &challenge).unwrap();
        let _ = invalid.poll_transmit(challenge_time, &mut scratch).unwrap();
        let bad_rate = HandshakeMsg::Welcome {
            client_id: ClientId(NonZeroU32::new(4).unwrap()),
            slot: SlotId::new(2).unwrap(),
            session_token: SessionToken(NonZeroU32::new(8).unwrap()),
            sim_hz: 60,
            snapshot_hz: 20,
        };
        invalid
            .handle_datagram(welcome_time, &handshake_datagram(&bad_rate))
            .unwrap();
        assert!(
            matches!(invalid.status(), ConnectionUiStatus::Error(message) if message.contains("unsupported network rates"))
        );
    }

    #[test]
    fn runtime_udp_pump_sends_handshake_without_blocking() {
        let server = UdpSocket::bind("127.0.0.1:0").unwrap();
        server
            .set_read_timeout(Some(Duration::from_secs(1)))
            .unwrap();
        let client = UdpSocket::bind("127.0.0.1:0").unwrap();
        let mut runtime = NetworkSession::new(
            client,
            ClientPhase::connect(
                ConnectConfig {
                    addr: server.local_addr().unwrap(),
                    ..config()
                },
                MonoTime::ZERO,
            )
            .unwrap(),
            ClientResources::new(AssetManager::new(), None),
            None,
        )
        .unwrap();
        runtime.pump(MonoTime::ZERO).unwrap();
        let mut bytes = [0_u8; MAX_DATAGRAM];
        let length = server.recv(&mut bytes).unwrap();
        assert!(matches!(
            qf_protocol::decode_handshake_datagram(&bytes[..length], None)
                .unwrap()
                .1,
            HandshakeMsg::Hello {
                client_nonce: 91,
                ..
            }
        ));
        runtime.shutdown();
        runtime.shutdown();
    }

    #[test]
    fn oversized_input_is_ignored_but_time_regression_is_a_caller_error() {
        let mut phase = ClientPhase::connect(config(), MonoTime::ZERO).unwrap();
        phase
            .handle_datagram(
                MonoTime(Duration::from_millis(5)),
                &vec![0; MAX_DATAGRAM + 1],
            )
            .unwrap();
        assert!(matches!(
            phase.handle_datagram(MonoTime::ZERO, &[]),
            Err(ConnectionError::ClockRegression)
        ));
        assert!(matches!(phase.status(), ConnectionUiStatus::Error(_)));
    }

    fn completed_handshake(no_downloads: bool) -> (ClientPhase, SessionToken, MonoTime) {
        let mut config = config();
        config.no_downloads = no_downloads;
        let mut phase = ClientPhase::connect(config, MonoTime::ZERO).unwrap();
        let mut scratch = [0_u8; MAX_DATAGRAM];
        let _ = phase.poll_transmit(MonoTime::ZERO, &mut scratch).unwrap();
        let challenge_time = MonoTime(Duration::from_millis(1));
        let challenge = handshake_datagram(&HandshakeMsg::Challenge {
            client_nonce: 91,
            server_challenge: 17,
        });
        phase.handle_datagram(challenge_time, &challenge).unwrap();
        let _ = phase.poll_transmit(challenge_time, &mut scratch).unwrap();
        let token = SessionToken(NonZeroU32::new(8).unwrap());
        let welcome = HandshakeMsg::Welcome {
            client_id: ClientId(NonZeroU32::new(4).unwrap()),
            slot: SlotId::new(2).unwrap(),
            session_token: token,
            sim_hz: 125,
            snapshot_hz: 20,
        };
        let established_time = MonoTime(Duration::from_millis(2));
        phase
            .handle_datagram(established_time, &handshake_datagram(&welcome))
            .unwrap();
        (phase, token, established_time)
    }

    fn server_data(manifest: Vec<qf_protocol::PakDescriptor>, url: Option<String>) -> S2CReliable {
        S2CReliable::ServerData {
            spawn_count: SpawnCount(NonZeroU32::new(1).unwrap()),
            gametype: GametypeWire::Freeplay,
            flags: qf_protocol::ServerFlags {
                pure: false,
                cheats: false,
                instagib: false,
            },
            map_name: "fixture".into(),
            map_entry: "maps/fixture.bsp".into(),
            map_sha256: [0; 32],
            content_manifest: manifest,
            content_http_url: url,
            server_info: vec![],
            max_clients: 8,
            local_slot: SlotId::new(2).unwrap(),
            options_schema: vec![],
        }
    }

    #[test]
    fn server_data_accepts_custom_gametype_without_inventing_a_filter() {
        let mut message = server_data(Vec::new(), None);
        let S2CReliable::ServerData { gametype, .. } = &mut message else {
            unreachable!();
        };
        *gametype = GametypeWire::Custom("arena_script".into());

        let spec = server_content_spec(message, SlotId::new(2).unwrap()).unwrap();
        assert_eq!(spec.gametype, GametypeWire::Custom("arena_script".into()));
    }
    #[test]
    fn server_data_loading_failure_never_queues_begin() {
        let (mut phase, token, start) = completed_handshake(true);
        let mut server = SessionEndpoint::<S2CReliable, C2SReliable>::new(token, start);
        server.queue_reliable(&server_data(vec![], None)).unwrap();
        let mut bytes = [0_u8; MAX_DATAGRAM];
        let length = server
            .poll_transmit(start, 0, None, &mut bytes)
            .unwrap()
            .unwrap();
        let received = MonoTime(Duration::from_millis(3));
        phase.handle_datagram(received, &bytes[..length]).unwrap();
        let mut resources = ClientResources::new(AssetManager::new(), None);
        phase.advance(received, &mut resources).unwrap();
        assert!(matches!(phase, ClientPhase::Loading(_)));
        let failure_time = MonoTime(Duration::from_millis(4));
        assert!(matches!(
            phase.advance(failure_time, &mut resources),
            Err(ConnectionError::Content(ContentError::MapLoad(_)))
        ));
        assert!(
            matches!(phase.status(), ConnectionUiStatus::Error(message) if message.contains("map loading failed"))
        );
        assert_eq!(phase.poll_transmit(failure_time, &mut bytes).unwrap(), None);
    }

    #[test]
    fn download_requests_are_bound_and_keepalive_runs_past_ten_seconds() {
        let (mut phase, token, start) = completed_handshake(false);
        let descriptor = qf_protocol::PakDescriptor {
            pak_name: "qf-test.pk3".into(),
            size_bytes: 1,
            sha256: [7; 32],
            required: true,
        };
        let mut server = SessionEndpoint::<S2CReliable, C2SReliable>::new(token, start);
        server
            .queue_reliable(&server_data(
                vec![descriptor],
                Some("http://127.0.0.1:8080".into()),
            ))
            .unwrap();
        let mut bytes = [0_u8; MAX_DATAGRAM];
        let length = server
            .poll_transmit(start, 0, None, &mut bytes)
            .unwrap()
            .unwrap();
        let mut resources = ClientResources::new(AssetManager::new(), None);
        let receive_at = MonoTime(Duration::from_millis(3));
        phase.handle_datagram(receive_at, &bytes[..length]).unwrap();
        phase.advance(receive_at, &mut resources).unwrap();
        assert!(matches!(phase, ClientPhase::DownloadingContent(_)));
        phase.advance(receive_at, &mut resources).unwrap();
        let request = resources.take_download_request().unwrap();
        assert_eq!(request.request_id, 1);
        assert_eq!(request.pak.pak_name, "qf-test.pk3");
        assert!(
            resources
                .report_download_progress(
                    2,
                    DownloadProgress {
                        bytes_done: 0,
                        bytes_total: 1
                    }
                )
                .is_err()
        );

        for second in 1..=15 {
            let now = MonoTime(Duration::from_secs(second));
            if let Some(length) = server.poll_transmit(now, 0, None, &mut bytes).unwrap() {
                phase.handle_datagram(now, &bytes[..length]).unwrap();
            }
            if let Some(length) = phase.poll_transmit(now, &mut bytes).unwrap() {
                server.handle_datagram(now, &bytes[..length]).unwrap();
            }
            phase.advance(now, &mut resources).unwrap();
        }
        assert!(matches!(
            phase.status(),
            ConnectionUiStatus::Downloading { .. }
        ));
        resources
            .complete_download(request.request_id, Err(DownloadError::HttpStatus(404)))
            .unwrap();
        let finish = MonoTime(Duration::from_secs(16));
        assert!(matches!(
            phase.advance(finish, &mut resources),
            Err(ConnectionError::Download(DownloadError::HttpStatus(404)))
        ));
    }

    #[test]
    fn established_disconnect_is_token_bound_and_terminal() {
        let (mut phase, token, _) = completed_handshake(true);
        let message = HandshakeMsg::Disconnected {
            client_id: ClientId(NonZeroU32::new(4).unwrap()),
            reason: qf_protocol::DisconnectReason::ServerShutdown,
            message: "maintenance".into(),
        };
        let header = PacketHeader {
            kind: PacketKind::Handshake,
            payload_len: 0,
            sequence: 0,
            ack: 0,
            ack_bits: 0,
            session_token: token.get(),
            tick: 0,
        };
        let mut bytes = [0_u8; MAX_DATAGRAM];
        let length = qf_protocol::encode_handshake_datagram(header, &message, &mut bytes).unwrap();
        let now = MonoTime(Duration::from_millis(3));
        phase.handle_datagram(now, &bytes[..length]).unwrap();
        let mut resources = ClientResources::new(AssetManager::new(), None);
        assert!(
            matches!(phase.advance(now, &mut resources), Err(ConnectionError::Disconnected(message)) if message.contains("maintenance"))
        );
        assert!(
            matches!(phase.status(), ConnectionUiStatus::Error(message) if message.contains("maintenance"))
        );
    }
}
