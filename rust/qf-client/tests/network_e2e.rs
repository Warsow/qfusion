mod common;

use std::ffi::OsString;
use std::fs;
use std::path::PathBuf;
use std::thread;
use std::time::{Duration, Instant};

use common::{
    ChildGuard, MapFixture, SERVER_READY_TIMEOUT, ScratchDir, TamperedHttpProxy,
    empty_remote_session, local_session, pump_until, pump_until_active, real_content_e2e_guard,
    remote_session, remote_session_from_loaded, remote_session_with_assets, resolve_binary,
    skip_requested, start_server, test_mono_now, udp_port_released,
};
use qf_client::content::{LoadedMap, mount_content};
use qf_client::session::{ConnectionUiStatus, GametypeKind};
use qf_content::sha256::sha256_bytes;

use qf_sim::combat::Team;

#[test]
fn real_server_local_remote_reconnect_and_swarm_lifecycle() {
    if skip_requested("QF_E2E_SKIP", "live NetworkSession/server/swarm lifecycle") {
        return;
    }
    let _serial = real_content_e2e_guard();
    let fixture = MapFixture::discover().unwrap_or_else(|reason| {
        panic!("BLOCKED: live network E2E requires a real map fixture. {reason}")
    });
    let server_bin =
        resolve_binary("QF_SERVER_BIN", "qf-server").unwrap_or_else(|reason| panic!("{reason}"));
    let swarm_bin =
        resolve_binary("QF_SWARM_BIN", "qf-swarm").unwrap_or_else(|reason| panic!("{reason}"));

    let (mut local, local_addr) =
        local_session(&fixture, &server_bin, GametypeKind::Freeplay, 0, Vec::new())
            .unwrap_or_else(|error| panic!("cannot create local NetworkSession: {error}"));
    pump_until_active(&mut local.session, Duration::from_secs(30))
        .unwrap_or_else(|error| panic!("local NetworkSession did not activate: {error}"));
    let local_snapshot = local
        .session
        .active()
        .expect("active status must expose the active connection")
        .snapshot();
    assert!(
        local_snapshot.players.iter().any(|player| player.is_local),
        "local session did not materialize its authoritative local player"
    );
    assert_eq!(
        local
            .session
            .active()
            .expect("active local connection")
            .loaded_map()
            .identity
            .entry,
        fixture.map_entry
    );
    local.session.shutdown();
    udp_port_released(local_addr, Duration::from_secs(3))
        .unwrap_or_else(|error| panic!("local qf-server child cleanup failed: {error}"));

    let (mut server, peer, _) = start_server(
        &server_bin,
        &fixture,
        &[
            "--bind",
            "127.0.0.1:0",
            "--gametype",
            "freeplay",
            "--no-pure",
            "--no-http-content",
            "--idle-timeout-ms",
            "600000",
        ],
    )
    .unwrap_or_else(|error| panic!("cannot start remote qf-server: {error}"));
    let mut remote = remote_session(peer, &fixture, Some(Team::Alpha))
        .unwrap_or_else(|error| panic!("cannot create remote NetworkSession: {error}"));
    pump_until_active(&mut remote.session, Duration::from_secs(30))
        .unwrap_or_else(|error| panic!("remote NetworkSession did not activate: {error}"));

    let swarm_args = [
        OsString::from("--connect"),
        OsString::from(peer.to_string()),
        OsString::from("--clients"),
        OsString::from("1"),
        OsString::from("--duration-ms"),
        OsString::from("1500"),
    ];
    let mut swarm = ChildGuard::spawn(&swarm_bin, &swarm_args)
        .unwrap_or_else(|error| panic!("cannot start real qf-swarm client: {error}"));
    pump_until(&mut remote.session, Duration::from_secs(8), |session| {
        session.active().is_some_and(|active| {
            let snapshot = active.snapshot();
            snapshot.team_counts.0 + snapshot.team_counts.1 >= 2
        })
    })
    .unwrap_or_else(|error| panic!("remote projection did not include both clients: {error}"));
    let swarm_status = swarm
        .wait_for_exit(Duration::from_secs(12))
        .unwrap_or_else(|error| panic!("qf-swarm missed its bounded deadline: {error}"));
    assert_eq!(
        swarm_status.code(),
        Some(0),
        "qf-swarm failed; {}",
        swarm.diagnostics()
    );
    assert!(
        swarm.stdout().contains("clients=1"),
        "qf-swarm omitted its one-client result summary: {}",
        swarm.stdout()
    );

    remote.session.shutdown();
    let mut reconnected = remote_session(peer, &fixture, Some(Team::Beta))
        .unwrap_or_else(|error| panic!("cannot construct reconnecting NetworkSession: {error}"));
    pump_until_active(&mut reconnected.session, Duration::from_secs(30))
        .unwrap_or_else(|error| panic!("NetworkSession reconnect did not activate: {error}"));
    reconnected.session.shutdown();
    server
        .kill_and_wait(Duration::from_secs(3))
        .unwrap_or_else(|error| panic!("remote qf-server cleanup failed: {error}"));
}

#[test]
fn http_pk3_roundtrip_and_disabled_or_tampered_download_semantics() {
    if skip_requested("QF_E2E_SKIP", "HTTP manifest/download verification")
        || skip_requested("QF_E2E_SKIP_CONTENT", "HTTP .pk3 content fixture checks")
    {
        return;
    }
    let _serial = real_content_e2e_guard();
    let discovered = MapFixture::discover().unwrap_or_else(|reason| {
        panic!("BLOCKED: HTTP content E2E requires a real PK3 fixture. {reason}")
    });
    if !discovered.is_pk3() {
        panic!(
            "BLOCKED: HTTP .pk3 roundtrip requires QF_TEST_MAP or WARSOW_BASEWSW/map_wbomb1.pk3; discovered BSP {}. Set QF_E2E_SKIP_CONTENT=1 only when intentionally omitting this fixture gate.",
            discovered.path.display()
        );
    }
    let server_bin =
        resolve_binary("QF_SERVER_BIN", "qf-server").unwrap_or_else(|reason| panic!("{reason}"));
    let scratch = ScratchDir::create("http-roundtrip").unwrap_or_else(|error| {
        panic!("BLOCKED: cannot prepare isolated HTTP test cache: {error}")
    });
    let fixture_path = scratch.path().join("http-map-wbomb1.pk3");
    fs::copy(&discovered.path, &fixture_path).unwrap_or_else(|error| {
        panic!(
            "cannot stage modified HTTP map fixture {}: {error}",
            fixture_path.display()
        )
    });
    std::io::Write::write_all(
        &mut std::fs::OpenOptions::new()
            .append(true)
            .open(&fixture_path)
            .expect("open staged HTTP map for identity mutation"),
        b"\nqfusion-http-content-e2e\n",
    )
    .expect("change staged HTTP map archive hash");
    let fixture = MapFixture {
        path: fixture_path,
        entry: discovered.entry,
        map_entry: discovered.map_entry,
        map_name: discovered.map_name,
    };
    let expected_map = qf_client::content::LoadedMap::load(&fixture.path, fixture.entry.as_deref())
        .unwrap_or_else(|error| panic!("cannot load fixture BSP identity: {error}"));
    let download_dir = scratch.path().join("client-cache");
    fs::create_dir_all(&download_dir).expect("create isolated client content cache");

    let (mut server, peer, ready) = start_server(
        &server_bin,
        &fixture,
        &[
            "--bind",
            "127.0.0.1:0",
            "--gametype",
            "freeplay",
            "--idle-timeout-ms",
            "600000",
        ],
    )
    .unwrap_or_else(|error| panic!("cannot start HTTP-enabled qf-server: {error}"));
    assert!(
        ready.contains(" http=http://"),
        "PK3 server READY did not advertise its built-in HTTP endpoint: {ready}"
    );

    let mut downloading = remote_session_with_assets(
        peer,
        mount_content(&[], None),
        false,
        Some(download_dir.clone()),
    )
    .unwrap_or_else(|error| panic!("cannot construct empty-content client: {error}"));
    pump_until_active(&mut downloading.session, Duration::from_secs(45))
        .unwrap_or_else(|error| panic!("missing-pack client did not verify and activate: {error}"));

    let source_bytes = fs::read(&fixture.path).unwrap_or_else(|error| {
        panic!(
            "cannot read fixture PK3 {}: {error}",
            discovered.path.display()
        )
    });
    let expected_hash = sha256_bytes(&source_bytes);
    let expected_size = source_bytes.len() as u64;
    let pak_name = fixture
        .path
        .file_name()
        .and_then(|name| name.to_str())
        .expect("PK3 fixture filename is UTF-8");
    let cached_pack = download_dir.join(pak_name);
    assert!(
        cached_pack.is_file(),
        "downloaded pack was not published at {}",
        cached_pack.display()
    );
    let cached_bytes = fs::read(&cached_pack).expect("read verified downloaded pack");
    assert_eq!(
        cached_bytes.len() as u64,
        expected_size,
        "downloaded PK3 size mismatch"
    );
    assert_eq!(
        sha256_bytes(&cached_bytes),
        expected_hash,
        "downloaded PK3 SHA-256 mismatch"
    );
    let active = downloading
        .session
        .active()
        .expect("downloaded client active connection");
    assert_eq!(active.loaded_map().identity.entry, fixture.map_entry);
    assert_eq!(
        active.loaded_map().identity.sha256,
        expected_map.identity.sha256
    );
    assert!(
        active
            .assets()
            .mounted_paks()
            .iter()
            .any(|pak| pak.sha256 == expected_hash && pak.size_bytes == expected_size),
        "verified downloaded pack was not mounted into the active VFS"
    );
    assert_no_partial_files(&download_dir);

    let mut downloads_disabled = empty_remote_session(peer, true, None)
        .unwrap_or_else(|error| panic!("cannot construct download-disabled client: {error}"));
    let disabled_error = wait_for_error(&mut downloads_disabled.session, Duration::from_secs(10));
    assert!(
        disabled_error.to_ascii_lowercase().contains("content")
            || disabled_error.to_ascii_lowercase().contains("pack"),
        "disabled downloads must fail on missing required pack, got: {disabled_error}"
    );
    downloads_disabled.session.shutdown();
    downloading.session.shutdown();
    server
        .kill_and_wait(Duration::from_secs(3))
        .unwrap_or_else(|error| panic!("HTTP qf-server cleanup failed: {error}"));

    let tamper_scratch = ScratchDir::create("http-tamper")
        .unwrap_or_else(|error| panic!("BLOCKED: cannot prepare tamper cache: {error}"));
    let tamper_download_dir = tamper_scratch.path().join("client-cache");
    fs::create_dir_all(&tamper_download_dir).expect("create isolated tamper download cache");
    let mut proxy = TamperedHttpProxy::start(source_bytes)
        .unwrap_or_else(|error| panic!("cannot start bounded tamper endpoint: {error}"));
    let content_url = proxy.base_url();
    let mut args = fixture.server_map_args();
    args.extend([
        OsString::from("--bind"),
        OsString::from("127.0.0.1:0"),
        OsString::from("--gametype"),
        OsString::from("freeplay"),
        OsString::from("--no-pure"),
        OsString::from("--content-base-url"),
        OsString::from(content_url),
        OsString::from("--idle-timeout-ms"),
        OsString::from("600000"),
    ]);
    let mut tamper_server = ChildGuard::spawn(&server_bin, &args)
        .unwrap_or_else(|error| panic!("cannot start tamper-manifest qf-server: {error}"));
    let ready_line = tamper_server
        .wait_for_line("READY ", SERVER_READY_TIMEOUT)
        .unwrap_or_else(|error| panic!("tamper server was not ready: {error}"));
    let tamper_peer = qf_client::session::local_server::parse_ready_line(&ready_line)
        .expect("qf-server emits a parseable READY line")
        .bind_addr;
    let mut tampered = empty_remote_session(tamper_peer, false, Some(tamper_download_dir.clone()))
        .unwrap_or_else(|error| panic!("cannot construct tamper-verification client: {error}"));
    let tamper_error = wait_for_error(&mut tampered.session, Duration::from_secs(30));
    assert!(
        tamper_error.to_ascii_lowercase().contains("hash mismatch"),
        "tampered HTTP body must fail SHA-256 verification, got: {tamper_error}"
    );
    let request = proxy
        .take_request(Duration::from_secs(2))
        .unwrap_or_else(|error| panic!("tamper server did not receive a content request: {error}"));
    assert!(
        request.contains("GET /files/"),
        "unexpected content request: {request}"
    );
    assert!(
        request.to_ascii_lowercase().contains("x-qf-session: "),
        "content fetch omitted its authenticated session header: {request}"
    );
    assert_no_partial_files(&tamper_download_dir);
    tampered.session.shutdown();
    proxy
        .finish(Duration::from_secs(2))
        .unwrap_or_else(|error| panic!("tamper response worker did not finish: {error}"));
    tamper_server
        .kill_and_wait(Duration::from_secs(3))
        .unwrap_or_else(|error| panic!("tamper qf-server cleanup failed: {error}"));
}

#[test]
fn external_custom_gametype_bot_and_schema_command_roundtrip() {
    if skip_requested("QF_E2E_SKIP", "custom gametype/bot/schema process test") {
        return;
    }
    let _serial = real_content_e2e_guard();
    let fixture = MapFixture::discover().unwrap_or_else(|reason| {
        panic!("BLOCKED: custom server E2E requires a real map fixture. {reason}")
    });
    let server_bin =
        resolve_binary("QF_SERVER_BIN", "qf-server").unwrap_or_else(|reason| panic!("{reason}"));
    let scratch = ScratchDir::create("custom-server")
        .unwrap_or_else(|error| panic!("BLOCKED: cannot prepare custom script fixtures: {error}"));
    let gametype_script = scratch.path().join("custom_schema.rhai");
    let bot_script = scratch.path().join("e2e_bot.rhai");
    fs::write(
        &gametype_script,
        r#"
fn spawn_filter() { #{ mode_tag: "e2e_custom", team_based: false, spawn_pickups: true, max_players_in_team: 0 } }
fn init(g) { this.training = "off"; g.set_movement_locked(false); }
fn tick(g) { }
fn on_player_joined(g, id) { g.spawn_at(id, [0.0, 0.0, 24.0], 0.0); }
fn options_schema(g) {
    [#{ id: "training", label: "Training", command: "training", kind: "toggle", count: 1, choices: [] }]
}
fn option_values(g, id) { #{ training: this.training } }
fn on_command(g, id, name, args) {
    if name == "training" { this.training = args; return true; }
    false
}
"#,
    )
    .expect("write custom gametype fixture");
    fs::write(
        &bot_script,
        "fn init_bot(b) { }\nfn tick_bot(b) { b.set_move(0.0, 0.0, 0.0, false, false); }\n",
    )
    .expect("write external bot fixture");

    let mut args = fixture.server_map_args();
    args.extend([
        OsString::from("--bind"),
        OsString::from("127.0.0.1:0"),
        OsString::from("--no-pure"),
        OsString::from("--no-http-content"),
        OsString::from("--max-clients"),
        OsString::from("4"),
        OsString::from("--bots"),
        OsString::from("1"),
        OsString::from("--gametype-script"),
        gametype_script.as_os_str().to_owned(),
        OsString::from("--bot-script"),
        bot_script.as_os_str().to_owned(),
        OsString::from("--idle-timeout-ms"),
        OsString::from("600000"),
    ]);
    let mut server = ChildGuard::spawn(&server_bin, &args)
        .unwrap_or_else(|error| panic!("cannot start custom qf-server: {error}"));
    let ready = server
        .wait_for_line("READY ", SERVER_READY_TIMEOUT)
        .unwrap_or_else(|error| panic!("custom gametype/bot server was not ready: {error}"));
    let peer = qf_client::session::local_server::parse_ready_line(&ready)
        .expect("custom qf-server emits parseable READY")
        .bind_addr;
    let mut client = remote_session(peer, &fixture, Some(Team::Alpha))
        .unwrap_or_else(|error| panic!("cannot connect to custom gametype server: {error}"));
    pump_until_active(&mut client.session, Duration::from_secs(30))
        .unwrap_or_else(|error| panic!("custom gametype session did not activate: {error}"));
    pump_until(&mut client.session, Duration::from_secs(8), |session| {
        session.active().is_some_and(|active| {
            active.options_schema().len() == 1
                && active
                    .options_values()
                    .get("training")
                    .is_some_and(|value| value == "off")
        })
    })
    .unwrap_or_else(|error| panic!("initial schema values did not arrive: {error}"));
    let active = client.session.active().expect("custom active session");
    assert_eq!(
        active.snapshot().gametype,
        GametypeKind::Custom("custom_schema".into()),
        "custom script name must remain server-defined"
    );
    assert_eq!(active.options_schema().len(), 1);
    assert_eq!(active.options_schema()[0].id, "training");
    assert!(
        active
            .options_values()
            .get("training")
            .is_some_and(|value| value == "off"),
        "initial custom option value was not authoritative: {:?}",
        active.options_values()
    );
    assert!(
        active.snapshot().team_counts.0 + active.snapshot().team_counts.1 >= 2,
        "the configured server bot was not included in the live player counts"
    );

    client
        .session
        .active_mut()
        .expect("custom active session")
        .set_option("training".into(), "on".into())
        .expect("send schema-declared option command");
    pump_until(&mut client.session, Duration::from_secs(8), |session| {
        session.active().is_some_and(|active| {
            active
                .options_values()
                .get("training")
                .is_some_and(|v| v == "on")
        })
    })
    .unwrap_or_else(|error| panic!("schema option command did not round-trip: {error}"));
    client.session.shutdown();
    server
        .kill_and_wait(Duration::from_secs(3))
        .unwrap_or_else(|error| panic!("custom qf-server cleanup failed: {error}"));
}

fn wait_for_error(session: &mut qf_client::session::NetworkSession, timeout: Duration) -> String {
    let deadline = Instant::now() + timeout;
    loop {
        let pump_result = session.pump(test_mono_now());
        if let ConnectionUiStatus::Error(message) = session.status() {
            return message;
        }
        if let Err(error) = pump_result {
            return format!("{error} (status: {:?})", session.status());
        }
        if Instant::now() >= deadline {
            panic!(
                "BLOCKED: expected a terminal content error before deadline; last status: {:?}",
                session.status()
            );
        }
        thread::sleep(Duration::from_millis(2));
    }
}

fn assert_no_partial_files(directory: &std::path::Path) {
    let partials = fs::read_dir(directory)
        .unwrap_or_else(|error| {
            panic!(
                "cannot inspect download cache {}: {error}",
                directory.display()
            )
        })
        .filter_map(Result::ok)
        .map(|entry| entry.path())
        .filter(|path| path.extension().and_then(|ext| ext.to_str()) == Some("part"))
        .collect::<Vec<PathBuf>>();
    assert!(
        partials.is_empty(),
        "download left stale .part files: {partials:?}"
    );
}

#[test]
fn default_pure_server_content_includes_stock_assets() {
    if skip_requested(
        "QF_E2E_SKIP_CONTENT",
        "default Warsow stock-content integration",
    ) {
        return;
    }
    let _serial = real_content_e2e_guard();
    let fixture = match MapFixture::discover() {
        Ok(fixture) if fixture.is_pk3() => fixture,
        Ok(fixture) => {
            eprintln!(
                "SKIPPED: default pure-content E2E requires a real PK3 map fixture; found {}",
                fixture.path.display()
            );
            return;
        }
        Err(reason) => {
            eprintln!("SKIPPED: default pure-content E2E requires a real map fixture: {reason}");
            return;
        }
    };
    const STOCK_PACK: &str = "data0_21pure.pk3";
    const STOCK_ASSETS: [&str; 3] = [
        "models/weapons/rlauncher/rlauncher.md3",
        "models/weapons/riotgun/riotgun.md3",
        "models/weapons/gunblade/gunblade.md3",
    ];
    let Some(stock_pack_path) = qf_client::content::default_game_dirs()
        .into_iter()
        .map(|directory| directory.join(STOCK_PACK))
        .find(|path| path.is_file())
    else {
        eprintln!(
            "SKIPPED: default pure-content E2E requires the ambient stock pack {STOCK_PACK} in a default Warsow/client content root; none was found"
        );
        return;
    };
    let stock_pack_bytes = fs::read(&stock_pack_path).unwrap_or_else(|error| {
        panic!(
            "cannot read stock pack {}: {error}",
            stock_pack_path.display()
        )
    });
    let stock_hash = sha256_bytes(&stock_pack_bytes);
    let server_bin =
        resolve_binary("QF_SERVER_BIN", "qf-server").unwrap_or_else(|reason| panic!("{reason}"));

    let map = LoadedMap::load(&fixture.path, fixture.entry.as_deref())
        .unwrap_or_else(|error| panic!("cannot load selected map fixture: {error}"));
    let expected_map_entry = map.identity.entry.clone();
    let expected_map_hash = map.identity.sha256;
    let mut assets = mount_content(&[], map.map_pk3());
    assert!(
        assets
            .mounted_paks()
            .iter()
            .any(|pak| pak.sha256 == stock_hash),
        "client default roots did not mount {} from {}",
        STOCK_PACK,
        stock_pack_path.display()
    );
    let allowed_without_stock = assets
        .mounted_paks()
        .iter()
        .map(|pak| pak.sha256)
        .filter(|digest| digest != &stock_hash)
        .collect::<Vec<_>>();
    assets.set_pure_paks(Some(&allowed_without_stock));
    let stock_asset = STOCK_ASSETS
        .into_iter()
        .find(|asset| {
            qf_content::bsp::read_pk3_entry(&stock_pack_path, asset).is_ok()
                && !assets.vfs().exists(asset)
        })
        .expect("stock pack should provide a weapon asset not present in other mounted packs");
    assets.set_pure_paks(None);
    assert!(
        !assets.read(stock_asset).unwrap_or_default().is_empty(),
        "client default roots did not expose actual stock asset {stock_asset}"
    );

    let (mut server, peer, _) = start_server(
        &server_bin,
        &fixture,
        &[
            "--bind",
            "127.0.0.1:0",
            "--no-http-content",
            "--idle-timeout-ms",
            "600000",
        ],
    )
    .unwrap_or_else(|error| panic!("cannot start default-content qf-server: {error}"));
    let mut client = remote_session_from_loaded(peer, (map, assets), Some(Team::Alpha))
        .unwrap_or_else(|error| panic!("cannot create default-content client: {error}"));
    pump_until_active(&mut client.session, Duration::from_secs(30))
        .unwrap_or_else(|error| panic!("default-content client did not activate: {error}"));
    {
        let active = client
            .session
            .active()
            .expect("active default-content session");
        assert_eq!(active.loaded_map().identity.entry, expected_map_entry);
        assert_eq!(active.loaded_map().identity.sha256, expected_map_hash);
        assert_eq!(
            active
                .assets()
                .mounted_paks()
                .last()
                .and_then(|pak| pak.path.file_name()),
            fixture.path.file_name(),
            "selected map PK3 must be mounted last"
        );
        assert!(
            active.assets().vfs().is_pure(),
            "PK3 map server should use pure mode by default"
        );
        assert!(
            active.assets().vfs().pak_by_sha256(&stock_hash).is_some(),
            "server pure manifest did not retain the default stock pack"
        );
        assert!(
            !active
                .assets()
                .read(stock_asset)
                .unwrap_or_default()
                .is_empty(),
            "server pure allowlist removed actual stock asset {stock_asset}"
        );
    }
    client.session.shutdown();
    server
        .kill_and_wait(Duration::from_secs(3))
        .unwrap_or_else(|error| panic!("default-content server cleanup failed: {error}"));
}
#[test]
fn real_default_server_bots_wait_for_human_ready_and_bidi_toggle() {
    if skip_requested("QF_E2E_SKIP", "live default bot lobby/ready flow") {
        return;
    }
    let _serial = real_content_e2e_guard();
    let fixture = MapFixture::discover().unwrap_or_else(|reason| {
        panic!("BLOCKED: live bot lobby E2E requires a real map fixture. {reason}")
    });
    if !fixture.is_pk3() {
        eprintln!("SKIPPED: live bot lobby E2E requires a PK3 fixture");
        return;
    }
    let server_bin =
        resolve_binary("QF_SERVER_BIN", "qf-server").unwrap_or_else(|reason| panic!("{reason}"));
    let (mut server, peer, _) = start_server(
        &server_bin,
        &fixture,
        &[
            "--bind",
            "127.0.0.1:0",
            "--bots",
            "2",
            "--idle-timeout-ms",
            "600000",
        ],
    )
    .unwrap_or_else(|error| panic!("cannot start default-content two-bot server: {error}"));
    let mut observer = remote_session(peer, &fixture, Some(Team::Alpha))
        .unwrap_or_else(|error| panic!("cannot create live human session: {error}"));
    let activation_deadline = Instant::now() + Duration::from_secs(30);
    let mut last_status = observer.session.status();
    loop {
        observer
            .session
            .pump(test_mono_now())
            .unwrap_or_else(|error| {
                panic!("live human did not activate (last status: {last_status:?}): {error}")
            });
        let status = observer.session.status();
        if status != last_status {
            eprintln!("live bot E2E status: {status:?}");
            last_status = status.clone();
        }
        if matches!(status, ConnectionUiStatus::Active) {
            break;
        }
        assert!(
            Instant::now() < activation_deadline,
            "live human activation timed out (last status: {last_status:?})"
        );
        thread::sleep(Duration::from_millis(2));
    }

    {
        let active = observer.session.active().expect("active human");
        assert_eq!(active.snapshot().match_state, "warmup");
        assert!(
            active
                .assets()
                .mounted_paks()
                .iter()
                .any(|pak| pak.pak_name.eq_ignore_ascii_case("data0_21pure.pk3")),
            "default pure manifest omitted data0_21pure.pk3"
        );
        assert!(active.assets().vfs().is_pure());
    }
    observer
        .session
        .active_mut()
        .expect("active human")
        .join_team(qf_protocol::TeamChoiceWire::Spectator)
        .expect("switch to spectator");
    pump_until(&mut observer.session, Duration::from_secs(5), |session| {
        session
            .active()
            .is_some_and(|active| active.snapshot().local_team == Team::Spectator)
    })
    .unwrap_or_else(|error| panic!("human did not enter spectator lobby: {error}"));

    let lobby_deadline = Instant::now() + Duration::from_secs(5);
    while Instant::now() < lobby_deadline {
        observer
            .session
            .pump(test_mono_now())
            .unwrap_or_else(|error| panic!("spectator lobby pump failed: {error}"));
        let snapshot = observer
            .session
            .active()
            .expect("spectator remains active")
            .snapshot();
        assert_eq!(snapshot.local_team, Team::Spectator);
        assert_eq!(snapshot.match_state, "warmup");
        assert_eq!(snapshot.team_counts, (1, 1));
        assert!(!snapshot.can_ready);
        thread::sleep(Duration::from_millis(4));
    }

    observer
        .session
        .active_mut()
        .expect("active spectator")
        .join_team(qf_protocol::TeamChoiceWire::Alpha)
        .expect("join Alpha");
    pump_until(&mut observer.session, Duration::from_secs(5), |session| {
        session.active().is_some_and(|active| {
            let snapshot = active.snapshot();
            snapshot.local_team == Team::Alpha
                && snapshot.match_state == "warmup"
                && snapshot.can_ready
                && !snapshot.is_ready
        })
    })
    .unwrap_or_else(|error| panic!("human did not enter the waiting lobby: {error}"));

    observer
        .session
        .active_mut()
        .expect("active human")
        .toggle_ready()
        .expect("ready human");
    pump_until(&mut observer.session, Duration::from_secs(5), |session| {
        session.active().is_some_and(|active| {
            let snapshot = active.snapshot();
            snapshot.match_state == "countdown" && snapshot.is_ready && snapshot.can_ready
        })
    })
    .unwrap_or_else(|error| panic!("human/bot readiness did not start countdown: {error}"));

    observer
        .session
        .active_mut()
        .expect("countdown active")
        .toggle_ready()
        .expect("unready human");
    pump_until(&mut observer.session, Duration::from_secs(5), |session| {
        session.active().is_some_and(|active| {
            let snapshot = active.snapshot();
            snapshot.match_state == "warmup" && !snapshot.is_ready && snapshot.can_ready
        })
    })
    .unwrap_or_else(|error| panic!("countdown toggle did not return to warmup: {error}"));

    observer
        .session
        .active_mut()
        .expect("warmup active")
        .toggle_ready()
        .expect("re-ready human");
    pump_until(&mut observer.session, Duration::from_secs(8), |session| {
        session.active().is_some_and(|active| {
            let snapshot = active.snapshot();
            snapshot.match_state == "countdown" && snapshot.is_ready
        })
    })
    .unwrap_or_else(|error| panic!("re-ready did not restart countdown: {error}"));
    pump_until(&mut observer.session, Duration::from_secs(60), |session| {
        session
            .active()
            .is_some_and(|active| active.snapshot().match_state == "playing")
    })
    .unwrap_or_else(|error| panic!("accepted countdown did not enter play: {error}"));

    observer.session.shutdown();
    server
        .kill_and_wait(Duration::from_secs(3))
        .unwrap_or_else(|error| panic!("two-bot qf-server cleanup failed: {error}"));
}
