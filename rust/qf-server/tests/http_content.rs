use qf_content::sha256::{format_hex, sha256_bytes};
use qf_content::vfs::MountedPak;
use qf_server::http_content::{ContentIndex, HttpContentServer};
use std::collections::{HashMap, HashSet};
use std::fs;
use std::io::{Read, Write};
use std::net::{SocketAddr, TcpStream};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, RwLock};
use std::time::{Duration, Instant};

static NEXT_FIXTURE: AtomicU64 = AtomicU64::new(0);

struct Fixture {
    dir: PathBuf,
    path: PathBuf,
}

impl Fixture {
    fn create(name: &str, bytes: &[u8]) -> Self {
        let id = NEXT_FIXTURE.fetch_add(1, Ordering::Relaxed);
        let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join(".http-content-fixtures")
            .join(format!("{}-{}-{}", name, std::process::id(), id));
        fs::create_dir_all(&dir).unwrap();
        let path = dir.join(name);
        fs::write(&path, bytes).unwrap();
        Self { dir, path }
    }

    fn cleanup(&self) {
        let _ = fs::remove_dir_all(&self.dir);
        if let Some(parent) = self.dir.parent() {
            let _ = fs::remove_dir(parent);
        }
    }
}

impl Drop for Fixture {
    fn drop(&mut self) {
        self.cleanup();
    }
}

struct HttpResponse {
    status: u16,
    headers: HashMap<String, String>,
    body: Vec<u8>,
}

fn request(addr: SocketAddr, method: &str, target: &str, headers: &[(&str, &str)]) -> HttpResponse {
    let mut stream = TcpStream::connect(addr).unwrap();
    stream
        .set_read_timeout(Some(Duration::from_secs(2)))
        .unwrap();
    stream
        .set_write_timeout(Some(Duration::from_secs(2)))
        .unwrap();

    let mut request = format!("{method} {target} HTTP/1.1\r\nHost: 127.0.0.1\r\n");
    for (name, value) in headers {
        request.push_str(name);
        request.push_str(": ");
        request.push_str(value);
        request.push_str("\r\n");
    }
    request.push_str("Connection: close\r\n\r\n");
    stream.write_all(request.as_bytes()).unwrap();

    let mut wire = Vec::new();
    stream.read_to_end(&mut wire).unwrap();
    parse_response(&wire)
}

fn parse_response(wire: &[u8]) -> HttpResponse {
    let end = wire
        .windows(4)
        .position(|w| w == b"\r\n\r\n")
        .unwrap_or(wire.len());
    let head_end = if end == wire.len() { wire.len() } else { end };
    let head = std::str::from_utf8(&wire[..head_end]).unwrap();
    let mut lines = head.split("\r\n");
    let status_line = lines.next().unwrap();
    let status = status_line
        .split_whitespace()
        .nth(1)
        .unwrap()
        .parse::<u16>()
        .unwrap();
    let mut headers = HashMap::new();
    for line in lines {
        if let Some((name, value)) = line.split_once(':') {
            headers.insert(name.to_ascii_lowercase(), value.trim().to_string());
        }
    }
    let body = if end < wire.len() {
        wire[end + 4..].to_vec()
    } else {
        Vec::new()
    };
    HttpResponse {
        status,
        headers,
        body,
    }
}

fn holding_streams(addr: SocketAddr, count: usize) -> Vec<TcpStream> {
    let mut streams = Vec::with_capacity(count);
    for _ in 0..count {
        let mut stream = TcpStream::connect(addr).unwrap();
        stream
            .set_read_timeout(Some(Duration::from_secs(2)))
            .unwrap();
        stream
            .set_write_timeout(Some(Duration::from_secs(2)))
            .unwrap();
        stream
            .write_all(b"GET /files/limits.pk3 HTTP/1.1\r\nHost: 127.0.0.1\r\nX-Hold: held\r\n")
            .unwrap();
        streams.push(stream);
        std::thread::sleep(Duration::from_millis(25));
    }
    streams
}

struct TestServer {
    fixture: Fixture,
    index: Arc<ContentIndex>,
    sessions: Arc<RwLock<HashSet<(u32, u32)>>>,
    server: HttpContentServer,
}

impl TestServer {
    fn new(name: &str, bytes: &[u8]) -> Self {
        let fixture = Fixture::create(name, bytes);
        let digest = sha256_bytes(bytes);
        let pak = MountedPak {
            pak_name: name.to_string(),
            path: fixture.path.clone(),
            size_bytes: bytes.len() as u64,
            sha256: digest,
        };
        let mut allowed = HashSet::new();
        allowed.insert(digest);
        let index = Arc::new(ContentIndex::from_paks(&[pak], &allowed).unwrap());
        let sessions: Arc<RwLock<HashSet<(u32, u32)>>> =
            Arc::new(RwLock::new(HashSet::from([(7, 11)])));
        let server = HttpContentServer::bind(
            "127.0.0.1:0".parse().unwrap(),
            Arc::clone(&index),
            Arc::clone(&sessions),
        )
        .unwrap();
        Self {
            fixture,
            index,
            sessions,
            server,
        }
    }

    fn addr(&self) -> SocketAddr {
        self.server.local_addr().unwrap()
    }
}

impl Drop for TestServer {
    fn drop(&mut self) {
        let _ = self.server.shutdown();
        self.fixture.cleanup();
    }
}

#[test]
fn authentication_statuses_and_full_sha256_get() {
    let bytes: Vec<u8> = (0..4096)
        .map(|i| u8::try_from((i * 37 + 11) % 256).unwrap())
        .collect();
    let fixture = TestServer::new("main-fixture.pk3", &bytes);

    let missing = request(fixture.addr(), "GET", "/files/main-fixture.pk3", &[]);
    assert_eq!(missing.status, 401);

    let malformed = request(
        fixture.addr(),
        "GET",
        "/files/main-fixture.pk3",
        &[("X-QF-Session", "not-a-session")],
    );
    assert_eq!(malformed.status, 401);

    let duplicate = request(
        fixture.addr(),
        "GET",
        "/files/main-fixture.pk3",
        &[("X-QF-Session", "7:11"), ("x-qf-session", "7:11")],
    );
    assert_eq!(duplicate.status, 401);

    let unknown = request(
        fixture.addr(),
        "GET",
        "/files/main-fixture.pk3",
        &[("X-QF-Session", "99:100")],
    );
    assert_eq!(unknown.status, 403);

    fixture.sessions.write().unwrap().remove(&(7, 11));
    let revoked = request(
        fixture.addr(),
        "GET",
        "/files/main-fixture.pk3",
        &[("X-QF-Session", "7:11")],
    );
    assert_eq!(revoked.status, 403);

    fixture.sessions.write().unwrap().insert((7, 11));
    let digest = sha256_bytes(&bytes);
    let hex = format_hex(&digest);
    let by_sha = request(
        fixture.addr(),
        "GET",
        &format!("/files/{hex}.pk3"),
        &[("X-QF-Session", "7:11")],
    );
    assert_eq!(by_sha.status, 200);
    assert_eq!(by_sha.body, bytes);
    assert_eq!(
        by_sha.headers.get("content-length").unwrap(),
        &bytes.len().to_string()
    );
    let by_name = request(
        fixture.addr(),
        "GET",
        "/files/main-fixture.pk3",
        &[("X-QF-Session", "7:11")],
    );
    assert_eq!(by_name.status, 200);
    assert_eq!(by_name.body, bytes);
    assert_eq!(sha256_bytes(&by_name.body), digest);

    let manifest = fixture.index.manifest();
    assert_eq!(manifest.len(), 1);
    assert_eq!(manifest[0].pak_name, "main-fixture.pk3");
    assert_eq!(manifest[0].sha256, digest);
}

#[test]
fn head_range_resume_and_invalid_ranges() {
    let bytes: Vec<u8> = (0..8193)
        .map(|i| u8::try_from((i * 19 + 23) % 251).unwrap())
        .collect();
    let fixture = TestServer::new("resume-fixture.pk3", &bytes);

    let head = request(
        fixture.addr(),
        "HEAD",
        "/files/resume-fixture.pk3",
        &[("X-QF-Session", "7:11")],
    );
    assert_eq!(head.status, 200);
    assert_eq!(head.body, Vec::<u8>::new());
    assert_eq!(
        head.headers.get("content-length").unwrap(),
        &bytes.len().to_string()
    );
    assert_eq!(head.headers.get("accept-ranges").unwrap(), "bytes");

    let offset = 2113usize;
    let partial = request(
        fixture.addr(),
        "GET",
        "/files/resume-fixture.pk3",
        &[
            ("X-QF-Session", "7:11"),
            ("Range", &format!("bytes={offset}-")),
        ],
    );
    assert_eq!(partial.status, 206);
    assert_eq!(partial.body, bytes[offset..]);
    assert_eq!(
        partial.headers.get("content-range").unwrap(),
        &format!("bytes {offset}-{}/{}", bytes.len() - 1, bytes.len())
    );
    assert_eq!(
        partial.headers.get("content-length").unwrap(),
        &(bytes.len() - offset).to_string()
    );

    for invalid in ["bytes=-10", "bytes=0-3", "items=100-", "bytes=999999-"] {
        let response = request(
            fixture.addr(),
            "GET",
            "/files/resume-fixture.pk3",
            &[("X-QF-Session", "7:11"), ("Range", invalid)],
        );
        assert_eq!(response.status, 416, "range {invalid}");
        assert_eq!(
            response.headers.get("content-range").unwrap(),
            &format!("bytes */{}", bytes.len())
        );
        assert_eq!(response.body, Vec::<u8>::new());
    }

    let duplicate_range = request(
        fixture.addr(),
        "GET",
        "/files/resume-fixture.pk3",
        &[
            ("X-QF-Session", "7:11"),
            ("Range", "bytes=10-"),
            ("Range", "bytes=20-"),
        ],
    );
    assert_eq!(duplicate_range.status, 416);
}

#[test]
fn traversal_encoded_separators_and_exact_path_rejection() {
    let bytes = b"traversal fixture";
    let fixture = TestServer::new("exact.pk3", bytes);

    for target in [
        "/files/../exact.pk3",
        "/files/./exact.pk3",
        "/files//exact.pk3",
        "/files/%2e%2e%2fexact.pk3",
        "/files/exact%2fpayload.pk3",
        "/files/exact%5cpayload.pk3",
        "/files/exact\\payload.pk3",
        "/files/exact.pk3?download=1",
        "/files/exact.pk3#fragment",
    ] {
        let response = request(fixture.addr(), "GET", target, &[("X-QF-Session", "7:11")]);
        assert_eq!(response.status, 400, "target {target}");
    }

    let unknown_exact = request(
        fixture.addr(),
        "GET",
        "/files/Exact.pk3",
        &[("X-QF-Session", "7:11")],
    );
    assert_eq!(unknown_exact.status, 404);
}

#[test]
fn duplicate_basename_is_rejected() {
    let base = Path::new(env!("CARGO_MANIFEST_DIR")).join(".http-content-fixtures");
    let first_dir = base.join(format!("ambiguous-one-{}", std::process::id()));
    let second_dir = base.join(format!("ambiguous-two-{}", std::process::id()));
    fs::create_dir_all(&first_dir).unwrap();
    fs::create_dir_all(&second_dir).unwrap();

    let first_bytes = b"first exact fixture";
    let second_bytes = b"second exact fixture";
    let first_path = first_dir.join("same-name.pk3");
    let second_path = second_dir.join("same-name.pk3");
    fs::write(&first_path, first_bytes).unwrap();
    fs::write(&second_path, second_bytes).unwrap();

    let first_sha = sha256_bytes(first_bytes);
    let second_sha = sha256_bytes(second_bytes);
    let paks = vec![
        MountedPak {
            pak_name: "same-name.pk3".to_string(),
            path: first_path,
            size_bytes: first_bytes.len() as u64,
            sha256: first_sha,
        },
        MountedPak {
            pak_name: "same-name.pk3".to_string(),
            path: second_path,
            size_bytes: second_bytes.len() as u64,
            sha256: second_sha,
        },
    ];
    let allowed = HashSet::from([first_sha, second_sha]);
    assert!(ContentIndex::from_paks(&paks, &allowed).is_err());

    let _ = fs::remove_dir_all(&first_dir);
    let _ = fs::remove_dir_all(&second_dir);
    let _ = fs::remove_dir(&base);
}

#[test]
fn connection_per_ip_and_total_caps_and_bounded_teardown() {
    let bytes = b"connection limit fixture";
    let fixture = TestServer::new("limits.pk3", bytes);

    let two = holding_streams(fixture.addr(), 2);
    let mut extra = TcpStream::connect(fixture.addr()).unwrap();
    extra
        .set_read_timeout(Some(Duration::from_secs(2)))
        .unwrap();
    let mut bytes503 = Vec::new();
    let _ = extra.read_to_end(&mut bytes503);
    let third_response = parse_response(&bytes503);
    assert_eq!(third_response.status, 503);
    drop(extra);
    drop(two);
    std::thread::sleep(Duration::from_millis(150));

    let sixteen = holding_streams(fixture.addr(), 16);
    let mut seventeenth = TcpStream::connect(fixture.addr()).unwrap();
    seventeenth
        .set_read_timeout(Some(Duration::from_secs(2)))
        .unwrap();
    let mut overflow = Vec::new();
    let _ = seventeenth.read_to_end(&mut overflow);
    let overflow_response = parse_response(&overflow);
    assert_eq!(overflow_response.status, 503);
    drop(seventeenth);

    let started = Instant::now();
    fixture.server.shutdown().unwrap();
    assert!(started.elapsed() < Duration::from_millis(2500));
    drop(sixteen);
}
