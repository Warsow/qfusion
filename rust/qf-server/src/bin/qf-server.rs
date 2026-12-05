use std::{
    collections::HashSet,
    fs,
    hint::spin_loop,
    io::{self, Write},
    net::{SocketAddr, UdpSocket},
    num::NonZeroU32,
    path::{Path, PathBuf},
    sync::Arc,
    time::Duration,
};

use clap::{ArgAction, Parser, ValueEnum};
use qf_content::{
    assets::AssetManager,
    bsp::{Bsp, read_pk3_bsp},
    sha256::{Sha256, format_hex, sha256_bytes},
    vfs::{MountedPak, Vfs},
};
use qf_protocol::{GametypeWire, MonoTime, S2CReliable, ServerFlags, SlotId, SpawnCount};
use qf_server::{
    ServerConfig, ServerMatch,
    bot::{PRACTICE_BOT_SCRIPT, RhaiBotHost},
    gametype::{BOMB_SCRIPT, FREEPLAY_SCRIPT, RhaiGametypeHost},
    http_content::{ContentIndex, HttpContentServer},
    net::{
        ActiveSessions, NetConfig, PacingAction, ServerCore, UDP_DISCONNECT_DRAIN_GRACE,
        UDP_OUTBOUND_DRAIN_BUDGET, UDP_OUTBOUND_RETRY_DELAY, UDP_RECEIVE_DRAIN_BUDGET, UdpServer,
        server_pacing_action,
    },
};
use tracing_subscriber::{EnvFilter, prelude::*};

#[derive(Clone, Copy, Debug, ValueEnum)]
enum GameTypeArg {
    Bomb,
    Freeplay,
}

#[derive(Debug, Parser)]
#[command(name = "qf-server", version, about = "Run a QFusion dedicated server")]
struct Args {
    /// A raw BSP file or a PK3 containing one.
    map: PathBuf,
    #[arg(long, default_value = "0.0.0.0:27960")]
    bind: SocketAddr,
    #[arg(long)]
    entry: Option<String>,
    #[arg(long = "game-dir")]
    game_dirs: Vec<PathBuf>,
    #[arg(long, value_enum, default_value = "bomb")]
    gametype: GameTypeArg,
    #[arg(long)]
    gametype_script: Option<PathBuf>,
    #[arg(long, value_parser = clap::value_parser!(u8).range(0..=63))]
    bots: Option<u8>,
    #[arg(long, action = ArgAction::SetTrue)]
    enemy: bool,
    #[arg(long)]
    bot_script: Option<PathBuf>,
    #[arg(long, value_parser = clap::value_parser!(u8).range(1..=64))]
    max_clients: Option<u8>,
    #[arg(long, default_value_t = 125, value_parser = clap::value_parser!(u16).range(1..=125))]
    snapshot_hz: u16,
    #[arg(long)]
    password: Option<String>,
    /// Enable pure mode; MAP must be a PK3 archive.
    #[arg(long, action = ArgAction::SetTrue, conflicts_with = "no_pure")]
    pure: bool,
    /// Disable pure mode while still requiring a selected map PK3 on clients.
    #[arg(long, action = ArgAction::SetTrue, conflicts_with = "pure")]
    no_pure: bool,
    #[arg(long)]
    cheats: bool,
    #[arg(long)]
    instagib: bool,
    #[arg(long)]
    http_bind: Option<SocketAddr>,
    #[arg(long)]
    no_http_content: bool,
    #[arg(long)]
    content_base_url: Option<String>,
    #[arg(long)]
    exit_on_disconnect: bool,
    #[arg(long, default_value_t = 30_000)]
    idle_timeout_ms: u64,
    #[arg(long)]
    start_match: bool,
    #[arg(long, value_name = "FILE")]
    trace: Option<PathBuf>,
    #[arg(long, value_parser = clap::value_parser!(u64).range(1..))]
    trace_ticks: Option<u64>,
}

fn main() {
    if let Err(error) = run() {
        eprintln!("qf-server: {error}");
        std::process::exit(1);
    }
}

fn run() -> Result<(), String> {
    let args = Args::parse();
    validate_args(&args)?;
    let bot_count = args.bots.unwrap_or(if args.enemy { 1 } else { 0 });
    let max_clients = effective_max_clients(args.max_clients, bot_count)?;
    let _trace_guard = init_tracing(args.trace.as_deref())?;

    let mut assets = AssetManager::new();
    mount_content_dirs(&mut assets, &default_game_dirs(), &args.game_dirs)?;

    let map_path = args
        .map
        .canonicalize()
        .map_err(|error| format!("cannot open map {}: {error}", args.map.display()))?;
    let map_is_pk3 = map_path
        .extension()
        .is_some_and(|extension| extension.eq_ignore_ascii_case("pk3"));
    let (bsp_bytes, map_entry, selected_map_pak) = if map_is_pk3 {
        let (entry, selected_bytes) = read_pk3_bsp(&map_path, args.entry.as_deref())
            .map_err(|error| format!("cannot read BSP from {}: {error}", map_path.display()))?;
        assets
            .mount_pk3(&map_path)
            .map_err(|error| format!("cannot mount map PK3 {}: {error}", map_path.display()))?;
        let selected_map_pak = assets
            .mounted_paks()
            .last()
            .cloned()
            .ok_or_else(|| "selected map PK3 was not mounted".to_owned())?;
        let (map_entry, bytes) = read_verified_map_entry(assets.vfs(), &entry, &selected_bytes)?;
        (bytes, map_entry, Some(selected_map_pak))
    } else {
        if args.entry.is_some() {
            return Err("--entry is only valid when MAP is a PK3 archive".into());
        }
        let bytes = fs::read(&map_path)
            .map_err(|error| format!("cannot read BSP {}: {error}", map_path.display()))?;
        let stem = map_path
            .file_stem()
            .and_then(|name| name.to_str())
            .filter(|name| !name.is_empty())
            .ok_or_else(|| "MAP must have a nonempty stem".to_owned())?;
        let entry = validate_map_entry(&qf_content::assets::paths::map_bsp(stem))?;
        (bytes, entry, None)
    };
    if bsp_bytes.is_empty() {
        return Err("MAP contains an empty BSP".into());
    }
    let map_sha256 = {
        let mut hash = Sha256::new();
        hash.update(&bsp_bytes);
        hash.finalize()
    };
    let bsp = Arc::new(Bsp::parse(&bsp_bytes).map_err(|error| format!("invalid BSP: {error}"))?);
    let map_name = Path::new(&map_entry)
        .file_stem()
        .and_then(|name| name.to_str())
        .filter(|name| !name.is_empty())
        .or_else(|| map_path.file_stem().and_then(|name| name.to_str()))
        .ok_or_else(|| "MAP must resolve to a nonempty map name".to_owned())?
        .to_owned();
    validate_ready_map_name(&map_name)?;

    let gametype_source = match &args.gametype_script {
        Some(path) => fs::read_to_string(path)
            .map_err(|error| format!("cannot read gametype script {}: {error}", path.display()))?,
        None => match args.gametype {
            GameTypeArg::Bomb => BOMB_SCRIPT.to_owned(),
            GameTypeArg::Freeplay => FREEPLAY_SCRIPT.to_owned(),
        },
    };
    let gametype = Box::new(
        RhaiGametypeHost::compile(&gametype_source)
            .map_err(|error| format!("cannot compile gametype script: {error}"))?,
    );
    let bot_source = if bot_count > 0 {
        match &args.bot_script {
            Some(path) => fs::read_to_string(path)
                .map_err(|error| format!("cannot read bot script {}: {error}", path.display()))?,
            None => PRACTICE_BOT_SCRIPT.to_owned(),
        }
    } else {
        String::new()
    };

    let pure = map_is_pk3 && (args.pure || !args.no_pure);
    let paks = distributable_paks(assets.mounted_paks(), selected_map_pak.as_ref());
    let allowed_paks: Vec<[u8; 32]> = paks.iter().map(|pak| pak.sha256).collect();
    let required_paks: HashSet<[u8; 32]> = selected_map_pak.iter().map(|pak| pak.sha256).collect();
    if pure {
        assets.set_pure_paks(Some(&allowed_paks));
    }
    let allowed: HashSet<[u8; 32]> = allowed_paks.iter().copied().collect();
    let content_index = Arc::new(
        ContentIndex::from_paks_with_required(&paks, &allowed, &required_paks)
            .map_err(|error| format!("cannot build content manifest: {error}"))?,
    );
    let content_manifest = if pure || selected_map_pak.is_some() {
        content_index.manifest()
    } else {
        Vec::new()
    };

    let mut seed_bytes = [0_u8; 8];
    getrandom::fill(&mut seed_bytes)
        .map_err(|error| format!("random seed unavailable: {error}"))?;
    let seed = u64::from_ne_bytes(seed_bytes);
    let mut game = ServerMatch::from_bsp(
        ServerConfig {
            seed,
            max_clients,
            flags: ServerFlags {
                pure,
                cheats: args.cheats,
                instagib: args.instagib,
            },
        },
        bsp,
        gametype,
    )
    .map_err(|error| format!("cannot initialize game: {error}"))?;

    for index in 0..bot_count {
        let slot = SlotId::new(index).map_err(|error| error.to_string())?;
        let bot = Box::new(
            RhaiBotHost::compile(&bot_source)
                .map_err(|error| format!("cannot compile bot script: {error}"))?,
        );
        game.add_bot(slot, format!("bot-{}", index + 1), bot)
            .map_err(|error| format!("cannot initialize bot {}: {error}", index + 1))?;
    }
    if args.start_match {
        game.start_match()
            .map_err(|error| format!("cannot start match: {error}"))?;
    }
    game.tick(&[])
        .map_err(|error| format!("initial game tick failed: {error}"))?;
    let options_schema = game
        .options_schema()
        .map_err(|error| format!("cannot read gametype options: {error}"))?;

    let mut spawn_bytes = [0_u8; 4];
    getrandom::fill(&mut spawn_bytes)
        .map_err(|error| format!("random spawn count unavailable: {error}"))?;
    let spawn_count = SpawnCount(NonZeroU32::new(u32::from_ne_bytes(spawn_bytes).max(1)).unwrap());
    let (cookie_secret, token_seed) = random_network_secrets()?;
    let sessions: ActiveSessions = Arc::default();
    let mut http_server = None;
    let mut builtin_http_listener = None;
    let mut ready_http = None;
    let content_http_url = if let Some(url) = args.content_base_url.as_deref() {
        let url = validate_base_url(url)?;
        ready_http = Some(url.clone());
        Some(url)
    } else if !args.no_http_content && !paks.is_empty() {
        let server = HttpContentServer::bind(
            args.http_bind
                .unwrap_or_else(|| SocketAddr::new(args.bind.ip(), 0)),
            Arc::clone(&content_index),
            Arc::clone(&sessions),
        )
        .map_err(|error| format!("HTTP content bind failed: {error}"))?;
        let local = server
            .local_addr()
            .map_err(|error| format!("cannot read HTTP content address: {error}"))?;
        builtin_http_listener = Some(local);
        if !local.ip().is_unspecified() {
            ready_http = Some(format!("http://{local}"));
        }
        http_server = Some(server);
        None
    } else {
        None
    };

    let gametype_wire = if let Some(script) = &args.gametype_script {
        let name = script
            .file_stem()
            .and_then(|stem| stem.to_str())
            .filter(|name| !name.is_empty())
            .unwrap_or("custom")
            .to_owned();
        GametypeWire::Custom(name)
    } else {
        match args.gametype {
            GameTypeArg::Bomb => GametypeWire::Bomb,
            GameTypeArg::Freeplay => GametypeWire::Freeplay,
        }
    };
    let map_sha256_hex = format_hex(&map_sha256);
    let server_data = S2CReliable::ServerData {
        spawn_count,
        gametype: gametype_wire,
        flags: ServerFlags {
            pure,
            cheats: args.cheats,
            instagib: args.instagib,
        },
        map_name: map_name.clone(),
        map_entry,
        map_sha256,
        content_manifest,
        content_http_url,
        server_info: vec![
            (
                "protocol".into(),
                qf_protocol::types::PROTOCOL_VERSION.to_string(),
            ),
            ("map_sha256".into(), map_sha256_hex),
        ],
        max_clients,
        local_slot: SlotId::new(0).expect("zero is a valid slot"),
        options_schema,
    };
    let mut core = ServerCore::new(
        NetConfig {
            bind: args.bind,
            spawn_count,
            snapshot_hz: args.snapshot_hz,
            password: args.password,
            server_data,
            cookie_secret,
            token_seed,
        },
        game,
        sessions,
    )
    .map_err(|error| format!("cannot initialize network server: {error}"))?;
    if let Some(listener) = builtin_http_listener {
        core.set_builtin_content_listener(listener);
    }
    let result = if let Some(trace_ticks) = args.trace_ticks {
        let socket =
            UdpSocket::bind(args.bind).map_err(|error| format!("UDP bind failed: {error}"))?;
        let udp_addr = socket
            .local_addr()
            .map_err(|error| format!("cannot read UDP address: {error}"))?;
        print_ready(udp_addr, spawn_count, &map_name, ready_http.as_deref())?;
        run_trace_limited(
            socket,
            core,
            args.exit_on_disconnect,
            Duration::from_millis(args.idle_timeout_ms),
            trace_ticks,
        )
    } else {
        let mut server = UdpServer::bind(args.bind, core)
            .map_err(|error| format!("UDP bind failed: {error}"))?;
        let udp_addr = server
            .local_addr()
            .map_err(|error| format!("cannot read UDP address: {error}"))?;
        print_ready(udp_addr, spawn_count, &map_name, ready_http.as_deref())?;
        server
            .run(
                args.exit_on_disconnect,
                Duration::from_millis(args.idle_timeout_ms),
            )
            .map_err(|error| error.to_string())
    };
    if let Some(http) = http_server {
        let _ = http.shutdown();
    }
    result.map_err(|error| format!("server stopped with an error: {error}"))
}

fn validate_ready_map_name(map_name: &str) -> Result<(), String> {
    if map_name.is_empty() {
        return Err("READY map name must be nonempty".into());
    }
    if map_name
        .chars()
        .any(|character| character.is_whitespace() || character.is_control())
    {
        return Err("READY map name cannot contain whitespace or control characters".into());
    }
    Ok(())
}

fn print_ready(
    udp_addr: SocketAddr,
    spawn_count: SpawnCount,
    map_name: &str,
    http_url: Option<&str>,
) -> Result<(), String> {
    validate_ready_map_name(map_name)?;
    let http_part = http_url
        .map(|url| format!(" http={url}"))
        .unwrap_or_default();
    println!(
        "READY {udp_addr} spawn_count={} map={map_name}{http_part}",
        spawn_count.get()
    );
    io::stdout()
        .flush()
        .map_err(|error| format!("cannot flush READY line: {error}"))
}

fn run_trace_limited(
    socket: UdpSocket,
    mut core: ServerCore,
    exit_on_disconnect: bool,
    idle_timeout: Duration,
    trace_ticks: u64,
) -> Result<(), String> {
    socket
        .set_nonblocking(true)
        .map_err(|error| format!("UDP nonblocking setup failed: {error}"))?;

    let started = std::time::Instant::now();
    core.tick(MonoTime::ZERO)
        .map_err(|error| error.to_string())?;
    let initial_tick = core.game().published_tick();
    let mut buffer = [0_u8; qf_protocol::types::MAX_DATAGRAM];
    let mut disconnect_drain_deadline = None;
    let mut exit_drain_deadline = None;
    let mut retry_deadline = None;
    let mut pending_outbound = None;
    loop {
        let now = MonoTime(started.elapsed());
        for _ in 0..UDP_RECEIVE_DRAIN_BUDGET {
            match socket.recv_from(&mut buffer) {
                Ok((length, addr)) => core
                    .handle_datagram(now, addr, &buffer[..length])
                    .map_err(|error| error.to_string())?,
                Err(error) if error.kind() == io::ErrorKind::WouldBlock => break,
                Err(error)
                    if matches!(
                        error.kind(),
                        io::ErrorKind::Interrupted | io::ErrorKind::ConnectionReset
                    ) =>
                {
                    continue;
                }
                Err(error) => return Err(format!("UDP receive failed: {error}")),
            }
        }

        let now = MonoTime(started.elapsed());
        core.tick(now).map_err(|error| error.to_string())?;

        let retry_due = retry_deadline.is_none_or(|deadline: MonoTime| now.0 >= deadline.0);
        let mut outbound_budget_exhausted = false;
        if retry_due {
            retry_deadline = None;
            let mut sent = 0;
            for _ in 0..UDP_OUTBOUND_DRAIN_BUDGET {
                let transmit_now = MonoTime(started.elapsed());
                if pending_outbound.is_none() {
                    pending_outbound = core
                        .poll_transmit(transmit_now)
                        .map_err(|error| error.to_string())?;
                }
                let Some(outbound) = pending_outbound.as_ref() else {
                    break;
                };

                match socket.send_to(outbound.datagram.as_slice(), outbound.addr) {
                    Ok(_) => {
                        pending_outbound = None;
                        sent += 1;
                    }
                    Err(error) if error.kind() == io::ErrorKind::ConnectionReset => {
                        pending_outbound = None;
                        sent += 1;
                    }
                    Err(error)
                        if matches!(
                            error.kind(),
                            io::ErrorKind::WouldBlock | io::ErrorKind::Interrupted
                        ) =>
                    {
                        let retry_now = MonoTime(started.elapsed());
                        retry_deadline = Some(MonoTime(
                            retry_now.0.saturating_add(UDP_OUTBOUND_RETRY_DELAY),
                        ));
                        break;
                    }
                    Err(error) => return Err(format!("UDP send failed: {error}")),
                }
            }
            outbound_budget_exhausted = sent == UDP_OUTBOUND_DRAIN_BUDGET;
        }

        let now = MonoTime(started.elapsed());
        if exit_on_disconnect && core.ever_had_human() {
            if core.human_count() == 0 {
                let deadline = *disconnect_drain_deadline.get_or_insert_with(|| {
                    MonoTime(now.0.saturating_add(UDP_DISCONNECT_DRAIN_GRACE))
                });
                if now.0 >= deadline.0 {
                    return Ok(());
                }
            } else {
                disconnect_drain_deadline = None;
            }
        }

        let idle_exit = exit_on_disconnect && !core.ever_had_human() && now.0 >= idle_timeout;
        let trace_exit =
            u64::from(core.game().published_tick().wrapping_sub(initial_tick)) >= trace_ticks;
        if idle_exit || trace_exit {
            let outbound_work_remains =
                pending_outbound.is_some() || retry_deadline.is_some() || outbound_budget_exhausted;
            if !outbound_work_remains {
                if trace_exit {
                    tracing::info!(trace_ticks, "trace tick limit reached");
                }
                return Ok(());
            }

            let deadline = *exit_drain_deadline
                .get_or_insert_with(|| MonoTime(now.0.saturating_add(UDP_DISCONNECT_DRAIN_GRACE)));
            if now.0 >= deadline.0 {
                if trace_exit {
                    tracing::info!(trace_ticks, "trace tick limit reached");
                }
                return Ok(());
            }
        }

        let pacing_now = MonoTime(started.elapsed());
        let idle_deadline =
            (exit_on_disconnect && !core.ever_had_human()).then_some(MonoTime(idle_timeout));
        let pending_work_deadline = outbound_budget_exhausted.then_some(pacing_now);
        match server_pacing_action(
            pacing_now,
            [
                core.poll_timeout(),
                disconnect_drain_deadline,
                exit_drain_deadline,
                retry_deadline,
                idle_deadline,
                pending_work_deadline,
            ]
            .into_iter()
            .flatten(),
        ) {
            PacingAction::Sleep(duration) => std::thread::sleep(duration),
            PacingAction::Yield => std::thread::yield_now(),
            PacingAction::Spin => spin_loop(),
        }
    }
}

fn normalize_map_entry(entry: &str) -> String {
    entry
        .replace('\\', "/")
        .trim_start_matches('/')
        .to_lowercase()
}

fn validate_map_entry(entry: &str) -> Result<String, String> {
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
        return Err(format!("unsafe map entry {entry:?}"));
    }
    Ok(normalized)
}

fn read_verified_map_entry(
    vfs: &Vfs,
    exact_entry: &str,
    selected_bytes: &[u8],
) -> Result<(String, Vec<u8>), String> {
    let map_entry = validate_map_entry(exact_entry)?;
    let vfs_bytes = vfs.read(&map_entry).map_err(|error| {
        format!(
            "cannot resolve selected map BSP entry {exact_entry:?} through normalized VFS key {map_entry:?}: {error}"
        )
    })?;
    let selected_sha256 = sha256_bytes(selected_bytes);
    let vfs_sha256 = sha256_bytes(&vfs_bytes);
    if vfs_bytes.as_slice() != selected_bytes || vfs_sha256 != selected_sha256 {
        return Err(format!(
            "normalized VFS resolution for selected map BSP entry {exact_entry:?} as {map_entry:?} differs from the exact selected entry (selected SHA-256 {}, VFS SHA-256 {})",
            format_hex(&selected_sha256),
            format_hex(&vfs_sha256),
        ));
    }
    Ok((map_entry, vfs_bytes))
}

fn effective_max_clients(requested: Option<u8>, bot_count: u8) -> Result<u8, String> {
    if let Some(max_clients) = requested {
        if bot_count >= max_clients {
            return Err(format!(
                "bot count ({bot_count}) must be less than --max-clients ({max_clients}) to leave a human slot"
            ));
        }
        return Ok(max_clients);
    }
    Ok(16_u8.max(bot_count + 1).min(64))
}

fn default_game_dirs() -> Vec<PathBuf> {
    let appdata = std::env::var_os("APPDATA");
    let home = std::env::var_os("HOME");
    let downloads = managed_download_dir();
    default_game_dirs_for(
        cfg!(windows),
        appdata.as_deref(),
        home.as_deref(),
        downloads,
    )
}

fn managed_download_dir() -> Option<PathBuf> {
    let config_dir = if cfg!(windows) {
        std::env::var_os("APPDATA").map(|base| PathBuf::from(base).join("qfusion"))
    } else {
        std::env::var_os("XDG_CONFIG_HOME")
            .map(PathBuf::from)
            .or_else(|| std::env::var_os("HOME").map(|home| PathBuf::from(home).join(".config")))
            .map(|base| base.join("qfusion"))
    };
    config_dir.map(|dir| dir.join("downloads").join("basewsw"))
}

fn default_game_dirs_for(
    is_windows: bool,
    appdata: Option<&std::ffi::OsStr>,
    home: Option<&std::ffi::OsStr>,
    managed_cache: Option<PathBuf>,
) -> Vec<PathBuf> {
    let mut dirs = if is_windows {
        vec![PathBuf::from(r"C:\Program Files (x86)\Warsow 2.1\basewsw")]
    } else {
        vec![
            PathBuf::from("/usr/share/games/warsow/basewsw"),
            PathBuf::from("/usr/local/share/games/warsow/basewsw"),
        ]
    };

    if let Some(appdata) = appdata {
        let user_warsow = PathBuf::from(appdata).join("Warsow 2.1");
        dirs.push(user_warsow.join("basewsw"));
        dirs.push(user_warsow.join("downloads").join("basewsw"));
    }

    if !is_windows && let Some(home) = home {
        let user_warsow = PathBuf::from(home)
            .join(".local")
            .join("share")
            .join("warsow-2.1");
        dirs.push(user_warsow.join("basewsw"));
        dirs.push(user_warsow.join("downloads").join("basewsw"));
    }

    if let Some(managed_cache) = managed_cache {
        dirs.push(managed_cache);
    }
    dirs
}

fn mount_content_dirs(
    assets: &mut AssetManager,
    defaults: &[PathBuf],
    explicit: &[PathBuf],
) -> Result<(), String> {
    for directory in defaults.iter().filter(|directory| directory.is_dir()) {
        match assets.mount_pk3_dir(directory) {
            Ok(packs) => {
                tracing::info!(packs, directory = %directory.display(), "default content packs mounted")
            }
            Err(error) => {
                tracing::warn!(directory = %directory.display(), %error, "cannot mount default content directory")
            }
        }
        assets.mount_dir(directory);
    }
    for directory in explicit.iter().filter(|directory| directory.is_dir()) {
        assets
            .mount_pk3_dir(directory)
            .map_err(|error| format!("cannot mount PK3s in {}: {error}", directory.display()))?;
        assets.mount_dir(directory);
    }
    Ok(())
}
fn validate_args(args: &Args) -> Result<(), String> {
    validate_pure_map(
        args.pure,
        args.map
            .extension()
            .is_some_and(|extension| extension.eq_ignore_ascii_case("pk3")),
    )?;
    if args.idle_timeout_ms == 0 {
        return Err("--idle-timeout-ms must be greater than zero".into());
    }
    if let Some(url) = args.content_base_url.as_deref() {
        validate_base_url(url)?;
    }
    if args.trace_ticks.is_some() && args.trace.is_none() {
        return Err("--trace-ticks requires --trace FILE".into());
    }
    #[cfg(not(feature = "profile"))]
    if args.trace.is_some() {
        return Err("--trace requires building qf-server with --features profile".into());
    }
    Ok(())
}

fn validate_pure_map(pure: bool, map_is_pk3: bool) -> Result<(), String> {
    if pure && !map_is_pk3 {
        return Err("--pure requires MAP to be a .pk3 archive; loose BSP maps cannot be served in pure mode".into());
    }
    Ok(())
}

fn distributable_paks(
    mounted: &[MountedPak],
    selected_map: Option<&MountedPak>,
) -> Vec<MountedPak> {
    let mut names = HashSet::new();
    let mut digests = HashSet::new();
    if let Some(map) = selected_map {
        names.insert(map.pak_name.to_ascii_lowercase());
        digests.insert(map.sha256);
    }
    let mut selected = Vec::new();
    for pak in mounted.iter().rev() {
        let name = pak.pak_name.to_ascii_lowercase();
        if selected_map.is_some_and(|map| map.sha256 == pak.sha256) {
            continue;
        }
        if names.contains(&name) || digests.contains(&pak.sha256) {
            continue;
        }
        names.insert(name);
        digests.insert(pak.sha256);
        selected.push(pak.clone());
    }
    selected.reverse();
    if let Some(map) = selected_map {
        selected.push(map.clone());
    }
    selected
}

fn random_network_secrets() -> Result<([u8; 16], [u8; 32]), String> {
    let mut cookie_secret = [0_u8; 16];
    let mut token_seed = [0_u8; 32];
    getrandom::fill(&mut cookie_secret)
        .map_err(|error| format!("random source unavailable: {error}"))?;
    getrandom::fill(&mut token_seed)
        .map_err(|error| format!("random source unavailable: {error}"))?;
    Ok((cookie_secret, token_seed))
}

fn validate_base_url(url: &str) -> Result<String, String> {
    let rest = if let Some(rest) = url.strip_prefix("http://") {
        rest
    } else if url.starts_with("https://") {
        return Err(
            "--content-base-url supports only http://; HTTPS mirrors are not supported".into(),
        );
    } else {
        return Err("--content-base-url must use http://".into());
    };
    if url
        .chars()
        .any(|character| character.is_control() || character.is_whitespace())
    {
        return Err("--content-base-url cannot contain whitespace or control characters".into());
    }
    let authority = rest.split(['/', '?', '#']).next().unwrap_or_default();
    if authority.is_empty() || authority.contains('@') {
        return Err("--content-base-url must contain a host and cannot contain user-info".into());
    }
    let host = if let Some(bracketed) = authority.strip_prefix('[') {
        bracketed.split(']').next().unwrap_or_default()
    } else {
        authority.split(':').next().unwrap_or_default()
    };
    if host.is_empty() || host == "0.0.0.0" || host == "::" {
        return Err("--content-base-url must not advertise an unspecified address".into());
    }
    Ok(url.to_owned())
}

#[cfg(feature = "profile")]
type TraceGuard = tracing_chrome::FlushGuard;
#[cfg(not(feature = "profile"))]
type TraceGuard = ();

fn init_tracing(trace_path: Option<&Path>) -> Result<Option<TraceGuard>, String> {
    let filter = match std::env::var("RUST_LOG") {
        Ok(value) => EnvFilter::try_new(value)
            .map_err(|error| format!("invalid RUST_LOG filter: {error}"))?,
        Err(std::env::VarError::NotPresent) => EnvFilter::new("info"),
        Err(error) => return Err(format!("cannot read RUST_LOG: {error}")),
    };
    #[cfg(feature = "profile")]
    if let Some(path) = trace_path {
        if let Some(parent) = path
            .parent()
            .filter(|parent| !parent.as_os_str().is_empty())
        {
            fs::create_dir_all(parent).map_err(|error| {
                format!(
                    "cannot create trace directory {}: {error}",
                    parent.display()
                )
            })?;
        }
        let file = fs::File::create(path)
            .map_err(|error| format!("cannot create trace file {}: {error}", path.display()))?;
        let (chrome, guard) =
            tracing_chrome::ChromeLayerBuilder::<tracing_subscriber::Registry>::new()
                .writer(file)
                .include_args(true)
                .include_locations(true)
                .build();
        tracing_subscriber::registry()
            .with(chrome)
            .with(filter)
            .with(tracing_subscriber::fmt::layer())
            .try_init()
            .map_err(|error| format!("cannot initialize tracing subscriber: {error}"))?;
        return Ok(Some(guard));
    }
    #[cfg(not(feature = "profile"))]
    let _ = trace_path;
    tracing_subscriber::registry()
        .with(filter)
        .with(tracing_subscriber::fmt::layer())
        .try_init()
        .map_err(|error| format!("cannot initialize tracing subscriber: {error}"))?;
    Ok(None)
}

#[cfg(test)]
mod binary_tests {
    use super::*;

    struct TestPk3(PathBuf);

    impl TestPk3 {
        fn new(entries: &[(&str, &[u8])]) -> Self {
            use std::sync::atomic::{AtomicU64, Ordering};

            static NEXT_ID: AtomicU64 = AtomicU64::new(0);
            let path = std::env::temp_dir().join(format!(
                ".qf-server-map-test-{}-{}.pk3",
                std::process::id(),
                NEXT_ID.fetch_add(1, Ordering::Relaxed)
            ));
            write_test_pk3(&path, entries);
            Self(path)
        }
    }

    struct TestDirectory(PathBuf);

    impl TestDirectory {
        fn new() -> Self {
            use std::sync::atomic::{AtomicU64, Ordering};

            static NEXT_ID: AtomicU64 = AtomicU64::new(0);
            let path = std::env::temp_dir().join(format!(
                ".qf-server-content-test-{}-{}",
                std::process::id(),
                NEXT_ID.fetch_add(1, Ordering::Relaxed)
            ));
            fs::create_dir_all(&path).unwrap();
            Self(path)
        }
    }

    impl Drop for TestDirectory {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }
    impl Drop for TestPk3 {
        fn drop(&mut self) {
            let _ = fs::remove_file(&self.0);
        }
    }

    fn write_test_pk3(path: &Path, entries: &[(&str, &[u8])]) {
        fn push_u16(bytes: &mut Vec<u8>, value: u16) {
            bytes.extend_from_slice(&value.to_le_bytes());
        }
        fn push_u32(bytes: &mut Vec<u8>, value: u32) {
            bytes.extend_from_slice(&value.to_le_bytes());
        }
        fn crc32(bytes: &[u8]) -> u32 {
            let mut crc = !0_u32;
            for &byte in bytes {
                crc ^= u32::from(byte);
                for _ in 0..8 {
                    crc = (crc >> 1) ^ (0xedb8_8320 & (0_u32.wrapping_sub(crc & 1)));
                }
            }
            !crc
        }

        let mut archive = Vec::new();
        let mut central_directory = Vec::new();
        for (name, data) in entries {
            let name = name.as_bytes();
            let name_len = u16::try_from(name.len()).unwrap();
            let size = u32::try_from(data.len()).unwrap();
            let checksum = crc32(data);
            let local_offset = u32::try_from(archive.len()).unwrap();

            push_u32(&mut archive, 0x0403_4b50);
            push_u16(&mut archive, 20);
            push_u16(&mut archive, 0);
            push_u16(&mut archive, 0);
            push_u16(&mut archive, 0);
            push_u16(&mut archive, 0);
            push_u32(&mut archive, checksum);
            push_u32(&mut archive, size);
            push_u32(&mut archive, size);
            push_u16(&mut archive, name_len);
            push_u16(&mut archive, 0);
            archive.extend_from_slice(name);
            archive.extend_from_slice(data);

            push_u32(&mut central_directory, 0x0201_4b50);
            push_u16(&mut central_directory, 20);
            push_u16(&mut central_directory, 20);
            push_u16(&mut central_directory, 0);
            push_u16(&mut central_directory, 0);
            push_u16(&mut central_directory, 0);
            push_u16(&mut central_directory, 0);
            push_u32(&mut central_directory, checksum);
            push_u32(&mut central_directory, size);
            push_u32(&mut central_directory, size);
            push_u16(&mut central_directory, name_len);
            push_u16(&mut central_directory, 0);
            push_u16(&mut central_directory, 0);
            push_u16(&mut central_directory, 0);
            push_u16(&mut central_directory, 0);
            push_u32(&mut central_directory, 0);
            push_u32(&mut central_directory, local_offset);
            central_directory.extend_from_slice(name);
        }

        let central_offset = u32::try_from(archive.len()).unwrap();
        let central_size = u32::try_from(central_directory.len()).unwrap();
        let entry_count = u16::try_from(entries.len()).unwrap();
        archive.extend_from_slice(&central_directory);
        push_u32(&mut archive, 0x0605_4b50);
        push_u16(&mut archive, 0);
        push_u16(&mut archive, 0);
        push_u16(&mut archive, entry_count);
        push_u16(&mut archive, entry_count);
        push_u32(&mut archive, central_size);
        push_u32(&mut archive, central_offset);
        push_u16(&mut archive, 0);
        fs::write(path, archive).unwrap();
    }

    #[test]
    fn default_roots_match_the_client_search_order() {
        let appdata = PathBuf::from(r"C:\Users\Tester\AppData\Roaming");
        let home = PathBuf::from(r"C:\Users\Tester");
        let managed = PathBuf::from(r"C:\Users\Tester\AppData\Roaming\qfusion\downloads\basewsw");

        assert_eq!(
            default_game_dirs_for(
                true,
                Some(appdata.as_os_str()),
                Some(home.as_os_str()),
                Some(managed.clone()),
            ),
            vec![
                PathBuf::from(r"C:\Program Files (x86)\Warsow 2.1\basewsw"),
                appdata.join("Warsow 2.1").join("basewsw"),
                appdata.join("Warsow 2.1").join("downloads").join("basewsw"),
                managed,
            ]
        );
    }

    #[test]
    fn effective_capacity_leaves_a_human_slot_and_honors_explicit_limits() {
        for (bots, expected) in [(0, 16), (15, 16), (16, 17), (63, 64)] {
            assert_eq!(effective_max_clients(None, bots), Ok(expected));
        }
        assert_eq!(effective_max_clients(Some(2), 1), Ok(2));
        let error = effective_max_clients(Some(2), 2).unwrap_err();
        assert!(error.contains("must be less than --max-clients"));
    }

    #[test]
    fn content_roots_skip_missing_paths_keep_precedence_and_leave_map_last() {
        let fixture = TestDirectory::new();
        let defaults = fixture.0.join("defaults");
        let explicit = fixture.0.join("explicit");
        fs::create_dir_all(&defaults).unwrap();
        fs::create_dir_all(&explicit).unwrap();
        write_test_pk3(
            &defaults.join("shared.pk3"),
            &[("priority.txt", b"default"), ("loose.txt", b"default")],
        );
        write_test_pk3(
            &explicit.join("shared.pk3"),
            &[("priority.txt", b"explicit")],
        );
        fs::write(explicit.join("loose.txt"), b"explicit loose").unwrap();
        let map = fixture.0.join("map.pk3");
        write_test_pk3(&map, &[("priority.txt", b"selected map")]);
        let missing = fixture.0.join("missing");

        let mut assets = AssetManager::new();
        mount_content_dirs(
            &mut assets,
            &[missing.clone(), defaults],
            &[missing, explicit],
        )
        .unwrap();
        assert_eq!(assets.read("priority.txt").unwrap(), b"explicit");
        assert_eq!(assets.read("loose.txt").unwrap(), b"explicit loose");

        assets.mount_pk3(&map).unwrap();
        assert_eq!(assets.read("priority.txt").unwrap(), b"selected map");
        assert_eq!(assets.read("loose.txt").unwrap(), b"explicit loose");
        assert_eq!(
            assets.mounted_paks().last().unwrap().path,
            map.canonicalize().unwrap()
        );
    }
    #[test]
    fn unsafe_pk3_entries_are_rejected_for_explicit_and_auto_selection_in_both_purity_modes() {
        let cases = [
            (Some("models/arena.bsp"), "models/arena.bsp"),
            (None, "maps//arena.bsp"),
            (None, "maps/../arena.bsp"),
        ];
        for pure in [false, true] {
            validate_pure_map(pure, true).unwrap();
            for &(requested_entry, archive_entry) in &cases {
                let fixture = TestPk3::new(&[(archive_entry, b"invalid map BSP bytes")]);
                let (exact_entry, exact_bytes) = read_pk3_bsp(&fixture.0, requested_entry).unwrap();

                assert_eq!(exact_entry, archive_entry);

                let mut vfs = Vfs::new();
                vfs.mount_pk3(&fixture.0).unwrap();
                let allowed = [vfs.mounted_paks()[0].sha256];
                vfs.set_pure_paks(if pure { Some(&allowed) } else { None });
                let error = read_verified_map_entry(&vfs, &exact_entry, &exact_bytes).unwrap_err();
                assert!(error.contains("unsafe map entry"), "{error}");
            }
        }
    }

    #[test]
    fn loose_map_stems_must_be_safe_after_entry_synthesis() {
        for stem in ["", ".", "..", "arena level", "bad\u{0001}map"] {
            let entry = qf_content::assets::paths::map_bsp(stem);
            let error = validate_map_entry(&entry).unwrap_err();
            assert!(error.contains("unsafe map entry"), "{error}");
        }
    }

    #[test]
    fn uppercase_maps_entry_is_normalized_and_verified_in_both_vfs_modes() {
        let selected_bytes = b"uppercase map BSP bytes";
        let fixture = TestPk3::new(&[("MAPS/arena.BSP", selected_bytes)]);
        let (exact_entry, exact_bytes) = read_pk3_bsp(&fixture.0, None).unwrap();
        assert_eq!(exact_entry, "MAPS/arena.BSP");
        assert_eq!(normalize_map_entry(r"\MAPS\arena.BSP"), "maps/arena.bsp");

        let mut vfs = Vfs::new();
        vfs.mount_pk3(&fixture.0).unwrap();
        let allowed = [vfs.mounted_paks()[0].sha256];
        for pure in [false, true] {
            vfs.set_pure_paks(if pure { Some(&allowed) } else { None });
            let (map_entry, vfs_bytes) =
                read_verified_map_entry(&vfs, &exact_entry, &exact_bytes).unwrap();
            assert_eq!(map_entry, "maps/arena.bsp");
            assert_eq!(vfs_bytes, exact_bytes);
            assert_eq!(sha256_bytes(&vfs_bytes), sha256_bytes(&exact_bytes));
        }
    }

    #[test]
    fn colliding_normalized_case_variants_fail_in_pure_and_non_pure_modes() {
        let selected_bytes = b"selected map BSP bytes";
        let fixture = TestPk3::new(&[
            ("MAPS/arena.BSP", selected_bytes),
            ("maps/arena.bsp", b"colliding map BSP bytes"),
        ]);
        let (exact_entry, exact_bytes) = read_pk3_bsp(&fixture.0, Some("MAPS/arena.BSP")).unwrap();
        let mut vfs = Vfs::new();
        vfs.mount_pk3(&fixture.0).unwrap();
        let allowed = [vfs.mounted_paks()[0].sha256];

        for pure in [false, true] {
            vfs.set_pure_paks(if pure { Some(&allowed) } else { None });
            let error = read_verified_map_entry(&vfs, &exact_entry, &exact_bytes).unwrap_err();
            assert!(error.contains("normalized VFS resolution"));
            assert!(error.contains("MAPS/arena.BSP"));
            assert!(error.contains("SHA-256"));
        }
    }

    fn mounted_pak(pak_name: &str, path: &str, sha256: [u8; 32]) -> MountedPak {
        MountedPak {
            pak_name: pak_name.to_owned(),
            path: PathBuf::from(path),
            size_bytes: 1,
            sha256,
        }
    }

    #[test]
    fn explicit_pure_requires_a_pk3_map() {
        let error = validate_pure_map(true, false).unwrap_err();
        assert!(error.contains("--pure"));
        assert!(error.contains("loose BSP"));
        assert!(validate_pure_map(false, false).is_ok());
        assert!(validate_pure_map(true, true).is_ok());
    }

    #[test]
    fn distributable_paks_keep_the_selected_map_last_and_unambiguous() {
        let earlier = mounted_pak("map.pk3", "earlier/map.pk3", [1; 32]);
        let other = mounted_pak("base.pk3", "base/base.pk3", [2; 32]);
        let selected_map = mounted_pak("MAP.PK3", "selected/MAP.PK3", [3; 32]);
        let mounted = [earlier, other, selected_map.clone()];

        let paks = distributable_paks(&mounted, Some(&selected_map));

        assert_eq!(paks.last(), Some(&selected_map));
        assert_eq!(paks.len(), 2);
        assert_eq!(paks[0].pak_name, "base.pk3");
        assert_eq!(paks[1].sha256, [3; 32]);
        assert_eq!(
            paks.iter()
                .filter(|pak| pak.pak_name.eq_ignore_ascii_case("map.pk3"))
                .count(),
            1
        );
    }

    #[test]
    fn ready_map_name_rejects_invalid_tokens() {
        assert!(validate_ready_map_name("wbomb1").is_ok());
        assert!(validate_ready_map_name("").is_err());
        assert!(validate_ready_map_name("two words").is_err());
        assert!(validate_ready_map_name(" leading").is_err());
        assert!(validate_ready_map_name("trailing ").is_err());
        assert!(validate_ready_map_name("bad\rmap").is_err());
    }

    #[test]
    fn content_base_url_rejects_https() {
        assert!(validate_base_url("https://example.invalid/paks").is_err());
        assert!(validate_base_url("http://example.invalid/paks").is_ok());
    }

    #[test]
    fn content_base_url_is_preserved_verbatim() {
        let url = "http://content.example.invalid/qf/paks/?channel=stable";
        assert_eq!(validate_base_url(url).unwrap(), url);
    }
}
