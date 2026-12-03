use std::{
    collections::HashSet,
    fs,
    io::{self, Write},
    net::{IpAddr, SocketAddr, UdpSocket},
    num::NonZeroU32,
    path::{Path, PathBuf},
    sync::Arc,
    thread,
    time::Duration,
};

use clap::{ArgAction, Parser, ValueEnum};
use qf_content::{
    assets::AssetManager,
    bsp::{Bsp, read_pk3_bsp},
    sha256::{Sha256, format_hex},
    vfs::MountedPak,
};
use qf_protocol::{GametypeWire, MonoTime, S2CReliable, ServerFlags, SlotId, SpawnCount};
use qf_server::{
    ServerConfig, ServerMatch,
    bot::{PRACTICE_BOT_SCRIPT, RhaiBotHost},
    gametype::{BOMB_SCRIPT, FREEPLAY_SCRIPT, RhaiGametypeHost},
    http_content::{ContentIndex, HttpContentServer},
    net::{ActiveSessions, NetConfig, ServerCore, UdpServer},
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
    #[arg(long, default_value_t = 16, value_parser = clap::value_parser!(u8).range(1..=64))]
    max_clients: u8,
    #[arg(long, default_value_t = 125, value_parser = clap::value_parser!(u16).range(1..=125))]
    snapshot_hz: u16,
    #[arg(long)]
    password: Option<String>,
    #[arg(long, action = ArgAction::SetTrue, conflicts_with = "no_pure")]
    pure: bool,
    #[arg(long, action = ArgAction::SetTrue, conflicts_with = "pure")]
    no_pure: bool,
    #[arg(long)]
    cheats: bool,
    #[arg(long)]
    instagib: bool,
    #[arg(long, default_value = "127.0.0.1:0")]
    http_bind: SocketAddr,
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
    let _trace_guard = init_tracing(args.trace.as_deref())?;

    let mut assets = AssetManager::new();
    for directory in &args.game_dirs {
        assets
            .mount_pk3_dir(directory)
            .map_err(|error| format!("cannot mount PK3s in {}: {error}", directory.display()))?;
        assets.mount_dir(directory);
    }

    let map_path = args
        .map
        .canonicalize()
        .map_err(|error| format!("cannot open map {}: {error}", args.map.display()))?;
    let (bsp_bytes, map_entry) = if map_path
        .extension()
        .is_some_and(|extension| extension.eq_ignore_ascii_case("pk3"))
    {
        let (entry, bytes) = read_pk3_bsp(&map_path, args.entry.as_deref())
            .map_err(|error| format!("cannot read BSP from {}: {error}", map_path.display()))?;
        if !assets.mounted_paks().iter().any(|pak| pak.path == map_path) {
            assets
                .mount_pk3(&map_path)
                .map_err(|error| format!("cannot mount map PK3 {}: {error}", map_path.display()))?;
        }
        (bytes, entry)
    } else {
        if args.entry.is_some() {
            return Err("--entry is only valid when MAP is a PK3 archive".into());
        }
        let bytes = fs::read(&map_path)
            .map_err(|error| format!("cannot read BSP {}: {error}", map_path.display()))?;
        let entry = map_path
            .file_name()
            .and_then(|name| name.to_str())
            .filter(|name| !name.is_empty())
            .ok_or_else(|| "MAP must have a nonempty filename".to_owned())?
            .to_owned();
        (bytes, entry)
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
    let bot_count = args.bots.unwrap_or(if args.enemy { 1 } else { 0 });
    if bot_count > args.max_clients {
        return Err(format!(
            "bot count ({bot_count}) cannot exceed --max-clients ({})",
            args.max_clients
        ));
    }
    let bot_source = if bot_count > 0 {
        match &args.bot_script {
            Some(path) => fs::read_to_string(path)
                .map_err(|error| format!("cannot read bot script {}: {error}", path.display()))?,
            None => PRACTICE_BOT_SCRIPT.to_owned(),
        }
    } else {
        String::new()
    };

    let pure = args.pure || !args.no_pure;
    let paks = distributable_paks(assets.mounted_paks());
    let allowed_paks: Vec<[u8; 32]> = paks.iter().map(|pak| pak.sha256).collect();
    if pure {
        assets.set_pure_paks(Some(&allowed_paks));
    }
    let allowed: HashSet<[u8; 32]> = allowed_paks.iter().copied().collect();
    let content_index = Arc::new(
        ContentIndex::from_paks(&paks, &allowed)
            .map_err(|error| format!("cannot build content manifest: {error}"))?,
    );
    let content_manifest = content_index.manifest();

    let mut seed_bytes = [0_u8; 8];
    getrandom::fill(&mut seed_bytes)
        .map_err(|error| format!("random seed unavailable: {error}"))?;
    let seed = u64::from_ne_bytes(seed_bytes);
    let mut game = ServerMatch::from_bsp(
        ServerConfig {
            seed,
            max_clients: args.max_clients,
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
    let content_http_url = if let Some(url) = args.content_base_url.as_deref() {
        Some(validate_base_url(url)?)
    } else if !args.no_http_content && !paks.is_empty() {
        let server = HttpContentServer::bind(
            args.http_bind,
            Arc::clone(&content_index),
            Arc::clone(&sessions),
        )
        .map_err(|error| format!("HTTP content bind failed: {error}"))?;
        let local = server
            .local_addr()
            .map_err(|error| format!("cannot read HTTP content address: {error}"))?;
        let url =
            advertised_http_addr(local, args.bind).map(|advertised| format!("http://{advertised}"));
        http_server = Some(server);
        url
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
    let ready_http = content_http_url.clone();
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
        max_clients: args.max_clients,
        local_slot: SlotId::new(0).expect("zero is a valid slot"),
        options_schema,
    };
    let core = ServerCore::new(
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
    const RECEIVE_BUDGET: usize = 256;
    const DISCONNECT_DRAIN_GRACE: Duration = Duration::from_millis(500);
    const OUTBOUND_RETRY_DELAY: Duration = Duration::from_millis(1);

    let started = std::time::Instant::now();
    core.tick(MonoTime::ZERO)
        .map_err(|error| error.to_string())?;
    let initial_tick = core.game().published_tick();
    let mut buffer = [0_u8; qf_protocol::types::MAX_DATAGRAM];
    let mut disconnect_drain_deadline = None;
    let mut exit_drain_deadline = None;
    let mut pending_outbound = None;
    loop {
        let now = MonoTime(started.elapsed());
        for _ in 0..RECEIVE_BUDGET {
            match socket.recv_from(&mut buffer) {
                Ok((length, addr)) => core
                    .handle_datagram(now, addr, &buffer[..length])
                    .map_err(|error| error.to_string())?,
                Err(error) if error.kind() == io::ErrorKind::WouldBlock => break,
                Err(error) if error.kind() == io::ErrorKind::Interrupted => continue,
                Err(error) if error.kind() == io::ErrorKind::ConnectionReset => continue,
                Err(error) => return Err(format!("UDP receive failed: {error}")),
            }
        }
        let now = MonoTime(started.elapsed());
        core.tick(now).map_err(|error| error.to_string())?;
        let mut retry_outbound = false;
        loop {
            if pending_outbound.is_none() {
                pending_outbound = core.poll_transmit(now).map_err(|error| error.to_string())?;
            }

            let send_result = pending_outbound
                .as_ref()
                .map(|outbound| socket.send_to(outbound.datagram.as_slice(), outbound.addr));

            match send_result {
                None => break,
                Some(Ok(_)) => pending_outbound = None,
                Some(Err(error)) if error.kind() == io::ErrorKind::ConnectionReset => {
                    pending_outbound = None;
                }
                Some(Err(error))
                    if matches!(
                        error.kind(),
                        io::ErrorKind::WouldBlock | io::ErrorKind::Interrupted
                    ) =>
                {
                    retry_outbound = true;
                    break;
                }
                Some(Err(error)) => {
                    return Err(format!("UDP send failed: {error}"));
                }
            }
        }

        if exit_on_disconnect && core.ever_had_human() {
            if core.human_count() == 0 {
                let deadline = *disconnect_drain_deadline
                    .get_or_insert_with(|| std::time::Instant::now() + DISCONNECT_DRAIN_GRACE);
                if std::time::Instant::now() >= deadline {
                    return Ok(());
                }
            } else {
                disconnect_drain_deadline = None;
            }
        }

        let idle_exit =
            exit_on_disconnect && !core.ever_had_human() && started.elapsed() >= idle_timeout;
        let trace_exit =
            u64::from(core.game().published_tick().wrapping_sub(initial_tick)) >= trace_ticks;
        if idle_exit || trace_exit {
            if pending_outbound.is_none() && !retry_outbound {
                if trace_exit {
                    tracing::info!(trace_ticks, "trace tick limit reached");
                }
                return Ok(());
            }

            let deadline = *exit_drain_deadline
                .get_or_insert_with(|| std::time::Instant::now() + DISCONNECT_DRAIN_GRACE);
            if std::time::Instant::now() >= deadline {
                if trace_exit {
                    tracing::info!(trace_ticks, "trace tick limit reached");
                }
                return Ok(());
            }
        }

        let max_sleep = Duration::from_millis(5);
        let sleep = if retry_outbound {
            OUTBOUND_RETRY_DELAY
        } else {
            core.poll_timeout()
                .map(|deadline| deadline.saturating_sub(now))
                .unwrap_or(max_sleep)
                .min(max_sleep)
        };
        thread::sleep(sleep.max(Duration::from_millis(1)));
    }
}
fn validate_args(args: &Args) -> Result<(), String> {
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

fn distributable_paks(mounted: &[MountedPak]) -> Vec<MountedPak> {
    let mut names = HashSet::new();
    let mut digests = HashSet::new();
    let mut selected = Vec::new();
    for pak in mounted.iter().rev() {
        if names.insert(pak.pak_name.clone()) && digests.insert(pak.sha256) {
            selected.push(pak.clone());
        }
    }
    selected.sort_by(|left, right| left.pak_name.cmp(&right.pak_name));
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
    let (scheme, rest) = if let Some(rest) = url.strip_prefix("https://") {
        ("https://", rest)
    } else if let Some(rest) = url.strip_prefix("http://") {
        ("http://", rest)
    } else {
        return Err("--content-base-url must use http:// or https://".into());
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
    Ok(format!("{scheme}{}", rest.trim_end_matches('/')))
}

fn advertised_http_addr(http: SocketAddr, udp: SocketAddr) -> Option<SocketAddr> {
    advertised_http_addr_with_route(http, udp, route_local_ip)
}

fn advertised_http_addr_with_route(
    http: SocketAddr,
    udp: SocketAddr,
    discover_route: impl FnOnce(bool) -> Option<IpAddr>,
) -> Option<SocketAddr> {
    if http.ip().is_loopback() {
        return (udp.ip().is_loopback() && udp.is_ipv6() == http.is_ipv6()).then_some(http);
    }
    if !http.ip().is_unspecified() {
        return Some(http);
    }

    let address_ip = if udp.ip().is_loopback() {
        if udp.is_ipv6() == http.is_ipv6() {
            udp.ip()
        } else {
            return None;
        }
    } else if !udp.ip().is_unspecified() && udp.is_ipv6() == http.is_ipv6() {
        udp.ip()
    } else {
        let route_ip = discover_route(http.is_ipv6())?;
        if route_ip.is_unspecified() || route_ip.is_loopback() {
            return None;
        }
        route_ip
    };
    Some(SocketAddr::new(address_ip, http.port()))
}

fn route_local_ip(ipv6: bool) -> Option<IpAddr> {
    let (bind, target) = if ipv6 {
        ("[::]:0", "[2001:4860:4860::8888]:53")
    } else {
        ("0.0.0.0:0", "198.51.100.1:53")
    };
    let socket = UdpSocket::bind(bind).ok()?;
    socket.connect(target).ok()?;
    let ip = socket.local_addr().ok()?.ip();
    (!ip.is_unspecified() && !ip.is_loopback()).then_some(ip)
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

    fn addr(value: &str) -> SocketAddr {
        value.parse().unwrap()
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
    fn loopback_udp_advertises_loopback_http() {
        assert_eq!(
            advertised_http_addr(addr("127.0.0.1:40123"), addr("127.0.0.1:27960")),
            Some(addr("127.0.0.1:40123"))
        );
        assert_eq!(
            advertised_http_addr(addr("0.0.0.0:40123"), addr("127.0.0.1:27960")),
            Some(addr("127.0.0.1:40123"))
        );
    }

    #[test]
    fn external_udp_does_not_advertise_loopback_http() {
        assert_eq!(
            advertised_http_addr(addr("127.0.0.1:40123"), addr("0.0.0.0:27960")),
            None
        );
        assert_eq!(
            advertised_http_addr(addr("127.0.0.1:40123"), addr("192.0.2.10:27960")),
            None
        );
    }

    #[test]
    fn explicitly_bound_external_http_is_advertised() {
        let http = addr("192.0.2.20:40123");
        assert_eq!(
            advertised_http_addr(http, addr("0.0.0.0:27960")),
            Some(http)
        );
        assert_eq!(
            advertised_http_addr(http, addr("127.0.0.1:27960")),
            Some(http)
        );
    }

    #[test]
    fn external_udp_with_unspecified_http_advertises_udp_address() {
        let udp = addr("192.0.2.10:27960");
        assert_eq!(
            advertised_http_addr(addr("0.0.0.0:40123"), udp),
            Some(addr("192.0.2.10:40123"))
        );
    }

    #[test]
    fn route_discovery_external_http_is_advertised() {
        assert_eq!(
            advertised_http_addr_with_route(
                addr("0.0.0.0:40123"),
                addr("0.0.0.0:27960"),
                |_| Some("192.0.2.20".parse().unwrap()),
            ),
            Some(addr("192.0.2.20:40123"))
        );
    }

    #[test]
    fn route_failure_does_not_advertise_loopback() {
        assert_eq!(
            advertised_http_addr_with_route(addr("0.0.0.0:40123"), addr("0.0.0.0:27960"), |_| None,),
            None
        );
        assert_eq!(
            advertised_http_addr_with_route(
                addr("0.0.0.0:40123"),
                addr("0.0.0.0:27960"),
                |_| Some("127.0.0.1".parse().unwrap()),
            ),
            None
        );
    }
}
