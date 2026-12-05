mod common;

use common::MapFixture;
use std::ffi::OsString;
use std::fs::{self, File};
use std::io::Read;
use std::path::{Path, PathBuf};
use std::process::{Child, Command, ExitStatus, Stdio};
use std::thread;
use std::time::{Duration, Instant};

struct ScratchDir(PathBuf);

impl ScratchDir {
    fn create() -> Self {
        let target_dir = std::env::var_os("CARGO_TARGET_DIR")
            .map(PathBuf::from)
            .unwrap_or_else(|| PathBuf::from("target"));
        let path = target_dir.join(format!("local-launch-e2e-{}", std::process::id()));
        if path.exists() {
            fs::remove_dir_all(&path).expect("remove stale local-launch test output");
        }
        fs::create_dir_all(&path).expect("create local-launch test output");
        Self(path)
    }
}

impl Drop for ScratchDir {
    fn drop(&mut self) {
        if let Ok(pid) = fs::read_to_string(self.0.join("server.pid"))
            && let Ok(pid) = pid.parse::<u32>()
            && process_is_alive(pid)
        {
            force_kill_process(pid);
        }
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn binary_name(stem: &str) -> String {
    if cfg!(windows) {
        format!("{stem}.exe")
    } else {
        stem.to_owned()
    }
}

fn compile_helper(source: &Path, binary: &Path) {
    let rustc = std::env::var_os("RUSTC").unwrap_or_else(|| OsString::from("rustc"));
    let status = Command::new(rustc)
        .arg("--edition=2024")
        .arg(source)
        .arg("-o")
        .arg(binary)
        .status()
        .expect("compile local-launch helper");
    assert!(status.success(), "local-launch helper compilation failed");
}

fn isolated_path_without_server(tools: &Path) -> OsString {
    let server = binary_name("qf-server");
    let mut paths = vec![tools.to_path_buf()];
    paths.extend(
        std::env::split_paths(&std::env::var_os("PATH").unwrap_or_default())
            .filter(|directory| !directory.join(&server).is_file()),
    );
    assert!(
        paths
            .iter()
            .all(|directory| !directory.join(&server).is_file()),
        "test PATH unexpectedly includes qf-server"
    );
    std::env::join_paths(paths).expect("join isolated PATH")
}

fn process_is_alive(pid: u32) -> bool {
    if cfg!(windows) {
        Command::new("tasklist")
            .args(["/FO", "CSV", "/NH", "/FI"])
            .arg(format!("PID eq {pid}"))
            .output()
            .is_ok_and(|output| String::from_utf8_lossy(&output.stdout).contains(&pid.to_string()))
    } else {
        Command::new("ps")
            .args(["-p", &pid.to_string(), "-o", "pid="])
            .output()
            .is_ok_and(|output| !output.stdout.is_empty())
    }
}

fn force_kill_process(pid: u32) {
    if cfg!(windows) {
        let _ = Command::new("taskkill")
            .args(["/PID", &pid.to_string(), "/T", "/F"])
            .output();
    } else {
        let _ = Command::new("kill").args(["-9", &pid.to_string()]).output();
    }
}

fn wait_for_exit(child: &mut Child, timeout: Duration, log_path: &Path) -> ExitStatus {
    let deadline = Instant::now() + timeout;
    loop {
        if let Some(status) = child.try_wait().expect("poll qf-client process") {
            return status;
        }
        if Instant::now() >= deadline {
            let _ = child.kill();
            let _ = child.wait();
            let output = fs::read_to_string(log_path).unwrap_or_default();
            panic!("qf-client exceeded the bounded local-launch test timeout: {output}");
        }
        thread::sleep(Duration::from_millis(50));
    }
}

fn run_logged(mut command: Command, log_path: &Path, timeout: Duration) -> (ExitStatus, String) {
    let log = File::create(log_path).expect("create test process log");
    let stderr = log.try_clone().expect("clone test process log");
    let mut child = command
        .stdin(Stdio::null())
        .stdout(Stdio::from(log))
        .stderr(Stdio::from(stderr))
        .spawn()
        .expect("start qf-client process");
    let status = wait_for_exit(&mut child, timeout, log_path);
    let mut output = String::new();
    File::open(log_path)
        .expect("open test process log")
        .read_to_string(&mut output)
        .expect("read test process log");
    (status, output)
}

fn add_map_args(command: &mut Command, fixture: &MapFixture) {
    command.arg(&fixture.path);
    let needs_entry = fixture
        .entry
        .as_ref()
        .is_some_and(|_| qf_content::bsp::read_pk3_bsp(&fixture.path, None).is_err());
    if needs_entry {
        command.arg("--entry").arg(
            fixture
                .entry
                .as_deref()
                .expect("entry required for ambiguous PK3"),
        );
    }
}

#[test]
fn fresh_target_build_invokes_cargo_and_reaps_managed_child() {
    let fixture = MapFixture::discover().unwrap_or_else(|reason| {
        panic!("BLOCKED: local launch E2E requires a real map fixture. {reason}")
    });
    let scratch = ScratchDir::create();
    let target_dir = scratch.0.join("fresh-target");
    let profile_dir = target_dir.join("debug");
    let tools_dir = scratch.0.join("tools");
    fs::create_dir_all(&profile_dir).expect("create fresh target profile");
    fs::create_dir_all(&tools_dir).expect("create fake Cargo directory");

    let client = profile_dir.join(binary_name("qf-client"));
    fs::copy(env!("CARGO_BIN_EXE_qf-client"), &client).expect("copy qf-client into fresh target");
    let server = profile_dir.join(binary_name("qf-server"));
    assert!(
        !server.exists(),
        "fresh target unexpectedly has sibling qf-server"
    );

    let server_stub_source = scratch.0.join("server_stub.rs");
    let server_stub = scratch.0.join(binary_name("server-stub"));
    fs::write(
        &server_stub_source,
        r#"use std::{env, fs, io::Write, net::UdpSocket, thread, time::Duration};
fn main() {
    fs::write(env::var_os("QF_TEST_PID_FILE").unwrap(), std::process::id().to_string()).unwrap();
    let socket = UdpSocket::bind("127.0.0.1:0").unwrap();
    println!("READY {}", socket.local_addr().unwrap());
    std::io::stdout().flush().unwrap();
    thread::sleep(Duration::from_secs(120));
}
"#,
    )
    .expect("write qf-server test stub");
    compile_helper(&server_stub_source, &server_stub);

    let cargo_stub_source = scratch.0.join("cargo_stub.rs");
    let cargo_stub = tools_dir.join(binary_name("cargo"));
    fs::write(
        &cargo_stub_source,
        r#"use std::{env, fs, path::PathBuf};
fn main() {
    let args = env::args_os().skip(1).collect::<Vec<_>>();
    let manifest = PathBuf::from(env::var_os("QF_TEST_MANIFEST").unwrap());
    assert_eq!(env::current_dir().unwrap(), manifest.parent().unwrap());
    assert_eq!(args.len(), 5);
    assert_eq!(args[0], "build");
    assert_eq!(args[1], "--manifest-path");
    assert_eq!(PathBuf::from(&args[2]), manifest);
    assert_eq!(args[3], "--bin");
    assert_eq!(args[4], "qf-server");
    assert!(!args.iter().any(|arg| arg == "--release"));
    let target = PathBuf::from(env::var_os("CARGO_TARGET_DIR").unwrap());
    let server = target.join("debug").join(if cfg!(windows) { "qf-server.exe" } else { "qf-server" });
    fs::copy(env::var_os("QF_TEST_SERVER_STUB").unwrap(), server).unwrap();
    println!("FAKE_CARGO_BUILD_OK");
}
"#,
    )
    .expect("write Cargo test stub");
    compile_helper(&cargo_stub_source, &cargo_stub);

    let workspace_root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .expect("Rust workspace directory")
        .parent()
        .expect("workspace root")
        .to_path_buf();
    let manifest = workspace_root.join("Cargo.toml");
    let path = isolated_path_without_server(&tools_dir);
    let cargo_home = scratch.0.join("empty-cargo-home");
    fs::create_dir_all(&cargo_home).expect("create isolated Cargo home");
    let pid_file = scratch.0.join("server.pid");
    let mut launch = Command::new(&client);
    add_map_args(&mut launch, &fixture);
    launch
        .arg("--screenshot")
        .arg(scratch.0.join("session.png"))
        .args(["--hud", "qf-local-launch-e2e-missing-hud", "--freeplay"])
        .env_remove("QF_SERVER_BIN")
        .env("CARGO_TARGET_DIR", &target_dir)
        .env_remove("CARGO_BUILD_TARGET")
        .env_remove("CARGO_ENCODED_RUSTFLAGS")
        .env_remove("RUSTFLAGS")
        .env("CARGO_HOME", &cargo_home)
        .env("APPDATA", scratch.0.join("empty-appdata"))
        .env("QF_TEST_MANIFEST", manifest)
        .env("QF_TEST_SERVER_STUB", &server_stub)
        .env("QF_TEST_PID_FILE", &pid_file)
        .env("PATH", path);
    let (status, output) = run_logged(
        launch,
        &scratch.0.join("fresh-target.log"),
        Duration::from_secs(180),
    );

    assert!(
        server.is_file(),
        "automatic build did not create qf-server: {output}"
    );
    assert!(
        output.contains("FAKE_CARGO_BUILD_OK"),
        "Cargo build fallback did not run: {output}"
    );
    assert!(
        output.contains("screenshot connection failed:"),
        "client did not exercise the managed server session: {output}"
    );
    assert!(
        !status.success(),
        "stub server unexpectedly established a session"
    );

    let pid = fs::read_to_string(&pid_file)
        .expect("server helper recorded its PID")
        .parse::<u32>()
        .expect("server helper PID is numeric");
    let deadline = Instant::now() + Duration::from_secs(3);
    while process_is_alive(pid) && Instant::now() < deadline {
        thread::sleep(Duration::from_millis(25));
    }
    assert!(
        !process_is_alive(pid),
        "managed server child {pid} remained alive"
    );
}
