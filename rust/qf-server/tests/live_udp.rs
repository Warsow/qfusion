mod support;

use std::{
    collections::HashMap,
    ffi::OsString,
    net::{IpAddr, Ipv4Addr},
    thread,
    time::Duration,
};

use qf_protocol::{GametypeWire, OptionKind, S2CReliable, ServerFlags};
use support::{ChildGuard, MapFixture, ReadyLine, parse_ready, probe_server_data};

const SERVER_EXE: &str = env!("CARGO_BIN_EXE_qf-server");
const SWARM_EXE: &str = env!("CARGO_BIN_EXE_qf-swarm");
const TEST_PASSWORD: &str = "qf-live-subprocess-secret";
struct RunningServer {
    child: ChildGuard,
    ready: ReadyLine,
}

impl RunningServer {
    fn start(fixture: &MapFixture, extra: &[&str]) -> Self {
        let mut args = fixture.server_args();
        args.extend([
            "--bind".into(),
            "127.0.0.1:0".into(),
            "--no-http-content".into(),
        ]);
        args.extend(extra.iter().map(OsString::from));
        let mut child = ChildGuard::spawn(SERVER_EXE, args).expect("spawn qf-server process");
        let line = child
            .wait_for_stdout_line("READY", Duration::from_secs(300))
            .unwrap_or_else(|error| panic!("qf-server did not become ready: {error}"));
        let ready = parse_ready(&line, fixture)
            .unwrap_or_else(|error| panic!("qf-server emitted an invalid READY line: {error}"));
        Self { child, ready }
    }

    fn assert_exit(&mut self, timeout: Duration, expected: i32) {
        let status = self
            .child
            .wait_for_exit(timeout)
            .unwrap_or_else(|error| panic!("qf-server failed to exit: {error}"));
        assert_eq!(
            status.code(),
            Some(expected),
            "qf-server exit status; {}",
            self.child.diagnostics()
        );
    }
}

fn start_swarm(
    server: &RunningServer,
    clients: usize,
    duration_ms: u64,
    extras: &[&str],
) -> ChildGuard {
    let mut args = vec![
        OsString::from("--connect"),
        server.ready.address.to_string().into(),
        OsString::from("--clients"),
        clients.to_string().into(),
        OsString::from("--duration-ms"),
        duration_ms.to_string().into(),
    ];
    args.extend(extras.iter().map(OsString::from));
    ChildGuard::spawn(SWARM_EXE, args).expect("spawn qf-swarm real-client process")
}

fn wait_success(child: &mut ChildGuard, timeout: Duration) -> String {
    let status = child
        .wait_for_exit(timeout)
        .unwrap_or_else(|error| panic!("qf-swarm did not finish: {error}"));
    assert_eq!(
        status.code(),
        Some(0),
        "qf-swarm failed; {}",
        child.diagnostics()
    );
    child.stdout()
}

fn metrics(output: &str) -> HashMap<&str, u64> {
    let line = output
        .lines()
        .find(|line| line.starts_with("clients="))
        .unwrap_or_else(|| panic!("qf-swarm omitted its result summary: {output}"));
    line.split_whitespace()
        .map(|pair| {
            let (key, value) = pair
                .split_once('=')
                .unwrap_or_else(|| panic!("invalid qf-swarm summary token `{pair}`"));
            (
                key,
                value
                    .parse::<u64>()
                    .unwrap_or_else(|_| panic!("invalid qf-swarm metric `{pair}`")),
            )
        })
        .collect()
}

fn assert_metric(values: &HashMap<&str, u64>, key: &str, expected: u64) {
    assert_eq!(
        values.get(key).copied(),
        Some(expected),
        "unexpected {key} metric: {values:?}"
    );
}

fn assert_positive(values: &HashMap<&str, u64>, key: &str) {
    assert!(
        values.get(key).copied().unwrap_or_default() > 0,
        "expected positive {key} metric: {values:?}"
    );
}

fn assert_server_data(
    data: &S2CReliable,
    fixture: &MapFixture,
    max_clients: u8,
    flags: ServerFlags,
) {
    let S2CReliable::ServerData {
        gametype,
        flags: actual_flags,
        map_name,
        map_entry,
        max_clients: actual_max,
        local_slot,
        options_schema,
        ..
    } = data
    else {
        panic!("probe did not receive ServerData: {data:?}");
    };
    assert_eq!(*gametype, GametypeWire::Bomb);
    assert_eq!(*actual_flags, flags);
    assert_eq!(map_name, &fixture.map_name);
    assert_eq!(map_entry, &fixture.map_entry);
    assert_eq!(*actual_max, max_clients);
    assert_eq!(local_slot.as_u8(), 0);
    let carrier = options_schema.iter().find(|option| option.id == "carrier");
    assert!(
        carrier.is_some(),
        "ServerData omitted the Bomb carrier option: {options_schema:?}"
    );
    assert_eq!(carrier.unwrap().kind, OptionKind::Toggle);
}

#[test]
fn default_server_data_capacity_and_explicit_limit_rejection() {
    let fixture = MapFixture::discover().unwrap_or_else(|reason| panic!("{reason}"));
    let mut server = RunningServer::start(&fixture, &[]);
    let observed = probe_server_data(
        server.ready.address,
        server.ready.spawn_count,
        "carrier",
        "off",
        Duration::from_secs(8),
    )
    .unwrap_or_else(|error| panic!("default ServerData probe failed: {error}"));
    let S2CReliable::ServerData { max_clients, .. } = observed.server_data else {
        panic!("probe omitted default ServerData");
    };
    assert_eq!(max_clients, 16);
    server
        .child
        .kill_and_wait()
        .expect("stop capacity test server");

    let mut args = vec![
        "missing-map.pk3".into(),
        "--bots".into(),
        "2".into(),
        "--max-clients".into(),
        "2".into(),
    ];
    let mut rejected = ChildGuard::spawn(SERVER_EXE, std::mem::take(&mut args))
        .expect("spawn invalid-capacity server");
    let status = rejected
        .wait_for_exit(Duration::from_secs(8))
        .expect("invalid-capacity server should exit promptly");
    assert_eq!(status.code(), Some(1), "{}", rejected.diagnostics());
    assert!(
        rejected
            .diagnostics()
            .contains("must be less than --max-clients"),
        "explicitly undersized capacity should explain the missing human slot: {}",
        rejected.diagnostics()
    );
}
#[test]
fn real_udp_subprocess_lifecycle() {
    let fixture = MapFixture::discover().unwrap_or_else(|blocker| panic!("{blocker}"));
    assert!(!fixture.map_name.is_empty());

    let mut probe_server = RunningServer::start(
        &fixture,
        &[
            "--gametype",
            "bomb",
            "--max-clients",
            "2",
            "--no-pure",
            "--cheats",
            "--instagib",
            "--idle-timeout-ms",
            "20000",
        ],
    );
    assert_eq!(
        probe_server.ready.address.ip(),
        IpAddr::V4(Ipv4Addr::LOCALHOST)
    );
    let observed = probe_server.ready.address;
    let spawn_count = probe_server.ready.spawn_count;
    let result = probe_server_data(
        observed,
        spawn_count,
        "carrier",
        "off",
        Duration::from_secs(8),
    )
    .unwrap_or_else(|error| panic!("ServerData/options/Disconnect probe failed: {error}"));
    assert_eq!(result.sim_hz, 125);
    assert_eq!(result.snapshot_hz, 125);
    assert_server_data(
        &result.server_data,
        &fixture,
        2,
        ServerFlags {
            pure: false,
            cheats: true,
            instagib: true,
        },
    );
    assert!(
        result
            .updated_options
            .iter()
            .any(|(key, value)| key == "carrier" && value == "off")
    );
    probe_server
        .child
        .kill_and_wait()
        .expect("stop ServerData probe server");

    let mut four_client_server = RunningServer::start(
        &fixture,
        &[
            "--gametype",
            "bomb",
            "--max-clients",
            "4",
            "--password",
            TEST_PASSWORD,
            "--exit-on-disconnect",
            "--idle-timeout-ms",
            "20000",
        ],
    );
    let mut swarm = start_swarm(&four_client_server, 4, 1200, &["--password", TEST_PASSWORD]);
    let output = wait_success(&mut swarm, Duration::from_secs(15));
    let values = metrics(&output);
    assert_metric(&values, "clients", 4);
    assert_metric(&values, "active", 4);
    assert_metric(&values, "rejected", 0);
    assert_metric(&values, "ready_sent", 4);
    assert_metric(&values, "ready_seen", 4);
    assert_metric(&values, "clean_disconnects", 4);
    for key in ["snapshots", "full", "options", "movement", "movement_acks"] {
        assert_positive(&values, key);
    }
    four_client_server.assert_exit(Duration::from_secs(5), 0);

    let password_server = RunningServer::start(
        &fixture,
        &[
            "--gametype",
            "bomb",
            "--max-clients",
            "1",
            "--password",
            TEST_PASSWORD,
            "--idle-timeout-ms",
            "20000",
        ],
    );
    let mut wrong_password = start_swarm(
        &password_server,
        1,
        250,
        &[
            "--password",
            "wrong-password",
            "--expect-rejection",
            "bad-password",
        ],
    );
    let output = wait_success(&mut wrong_password, Duration::from_secs(8));
    let values = metrics(&output);
    assert_metric(&values, "active", 0);
    assert_metric(&values, "rejected", 1);
    drop(password_server);

    let full_server = RunningServer::start(
        &fixture,
        &[
            "--gametype",
            "bomb",
            "--max-clients",
            "1",
            "--idle-timeout-ms",
            "20000",
        ],
    );
    let mut two_clients = start_swarm(&full_server, 2, 700, &["--expect-rejection", "server-full"]);
    let output = wait_success(&mut two_clients, Duration::from_secs(10));
    let values = metrics(&output);
    assert_metric(&values, "active", 1);
    assert_metric(&values, "rejected", 1);
    assert_metric(&values, "clean_disconnects", 1);
    drop(full_server);

    let mut override_server = RunningServer::start(
        &fixture,
        &[
            "--gametype",
            "bomb",
            "--max-clients",
            "1",
            "--snapshot-hz",
            "20",
        ],
    );
    let override_result = probe_server_data(
        override_server.ready.address,
        override_server.ready.spawn_count,
        "carrier",
        "off",
        Duration::from_secs(8),
    )
    .expect("snapshot-rate override probe failed");
    assert_eq!(override_result.snapshot_hz, 20);
    override_server
        .child
        .kill_and_wait()
        .expect("stop snapshot-rate override server");

    let mut idle_server = RunningServer::start(
        &fixture,
        &[
            "--gametype",
            "bomb",
            "--max-clients",
            "1",
            "--idle-timeout-ms",
            "350",
        ],
    );
    thread::sleep(Duration::from_millis(700));
    assert!(
        idle_server
            .child
            .wait_for_exit(Duration::from_millis(100))
            .is_err(),
        "dedicated server exited before any client without --exit-on-disconnect"
    );
    idle_server
        .child
        .kill_and_wait()
        .expect("stop dedicated idle server");

    let mut opt_in_idle_server = RunningServer::start(
        &fixture,
        &[
            "--gametype",
            "bomb",
            "--max-clients",
            "1",
            "--exit-on-disconnect",
            "--idle-timeout-ms",
            "350",
        ],
    );
    opt_in_idle_server.assert_exit(Duration::from_secs(5), 0);
    let abandoned_server = RunningServer::start(
        &fixture,
        &[
            "--gametype",
            "bomb",
            "--max-clients",
            "1",
            "--idle-timeout-ms",
            "20000",
        ],
    );
    let mut abruptly_killed = start_swarm(&abandoned_server, 1, 30_000, &[]);
    thread::sleep(Duration::from_millis(400));
    let mut confirm_full = start_swarm(
        &abandoned_server,
        1,
        100,
        &["--expect-rejection", "server-full"],
    );
    let output = wait_success(&mut confirm_full, Duration::from_secs(8));
    let values = metrics(&output);
    assert_metric(&values, "active", 0);
    assert_metric(&values, "rejected", 1);
    abruptly_killed
        .kill_and_wait()
        .expect("kill and reap abrupt qf-swarm process");
    thread::sleep(Duration::from_millis(10_500));

    let mut replacement = start_swarm(&abandoned_server, 1, 500, &[]);
    let output = wait_success(&mut replacement, Duration::from_secs(10));
    let values = metrics(&output);
    assert_metric(&values, "active", 1);
    assert_metric(&values, "rejected", 0);
    assert_metric(&values, "clean_disconnects", 1);
    drop(abandoned_server);
}
