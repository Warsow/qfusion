use crate::{ServerError, ServerResult, net::ActiveSessions};
use qf_content::{sha256::Sha256, vfs::MountedPak};
use qf_protocol::PakDescriptor;
use std::{
    collections::{HashMap, HashSet},
    fs::File,
    io::{self, Read, Seek, SeekFrom, Write},
    net::{IpAddr, Shutdown, SocketAddr, TcpListener, TcpStream},
    path::{Path, PathBuf},
    sync::{
        Arc, Mutex,
        atomic::{AtomicBool, AtomicU64, Ordering},
    },
    thread::{self, JoinHandle},
    time::{Duration, Instant},
};

const HEADER_LIMIT: usize = 16 * 1024;
const IO_TIMEOUT: Duration = Duration::from_secs(5);

#[derive(Clone)]
struct IndexedPak {
    path: PathBuf,
    size: u64,
    sha: [u8; 32],
}

pub struct ContentIndex {
    by_name: HashMap<String, IndexedPak>,
    by_sha: HashMap<[u8; 32], IndexedPak>,
    manifest: Vec<PakDescriptor>,
}

impl ContentIndex {
    pub fn from_paks(paks: &[MountedPak], allowed: &HashSet<[u8; 32]>) -> ServerResult<Self> {
        Self::from_paks_with_required(paks, allowed, allowed)
    }

    /// Builds an index in input order, marking only the listed archive digests required.
    pub fn from_paks_with_required(
        paks: &[MountedPak],
        allowed: &HashSet<[u8; 32]>,
        required: &HashSet<[u8; 32]>,
    ) -> ServerResult<Self> {
        let selected: Vec<&MountedPak> = paks
            .iter()
            .filter(|p| allowed.contains(&p.sha256))
            .collect();
        let mut by_name = HashMap::new();
        let mut normalized_names = HashSet::new();
        let mut by_sha = HashMap::new();
        let mut manifest = Vec::new();
        for pak in selected {
            if pak.pak_name.is_empty()
                || pak.pak_name == "."
                || pak.pak_name == ".."
                || pak.pak_name.contains('/')
                || pak.pak_name.contains('\\')
                || !pak.pak_name.to_ascii_lowercase().ends_with(".pk3")
                || !pak.pak_name.is_ascii()
            {
                return Err(ServerError::new("invalid PK3 basename"));
            }
            if !normalized_names.insert(pak.pak_name.to_ascii_lowercase()) {
                return Err(ServerError::new("duplicate PK3 basename"));
            }
            if by_sha.contains_key(&pak.sha256) {
                return Err(ServerError::new("duplicate PK3 SHA-256"));
            }
            let meta = std::fs::metadata(&pak.path)
                .map_err(|e| ServerError::new(format!("cannot stat PK3: {e}")))?;
            if !meta.is_file() {
                return Err(ServerError::new("PK3 is not a regular file"));
            }
            if meta.len() != pak.size_bytes {
                return Err(ServerError::new("PK3 size mismatch"));
            }
            let actual = sha256_file(&pak.path)
                .map_err(|e| ServerError::new(format!("cannot verify PK3: {e}")))?;
            if actual != pak.sha256 {
                return Err(ServerError::new("PK3 SHA-256 mismatch"));
            }
            let indexed = IndexedPak {
                path: pak.path.clone(),
                size: pak.size_bytes,
                sha: pak.sha256,
            };
            by_name.insert(pak.pak_name.clone(), indexed.clone());
            by_sha.insert(pak.sha256, indexed);
            manifest.push(PakDescriptor {
                pak_name: pak.pak_name.clone(),
                size_bytes: pak.size_bytes,
                sha256: pak.sha256,
                required: required.contains(&pak.sha256),
            });
        }
        Ok(Self {
            by_name,
            by_sha,
            manifest,
        })
    }

    pub fn manifest(&self) -> Vec<PakDescriptor> {
        self.manifest.clone()
    }

    fn find(&self, target: &str) -> Option<&IndexedPak> {
        let name = target.strip_prefix("/files/")?;
        if let Some(hex) = name.strip_suffix(".pk3")
            && hex.len() == 64
            && hex.as_bytes().iter().all(u8::is_ascii_hexdigit)
        {
            let mut digest = [0u8; 32];
            for i in 0..32 {
                digest[i] = u8::from_str_radix(&hex[i * 2..i * 2 + 2], 16).ok()?;
            }
            return self.by_sha.get(&digest);
        }
        self.by_name.get(name)
    }
}

#[derive(Default)]
struct LimiterState {
    total: usize,
    per_ip: HashMap<IpAddr, usize>,
}

struct Limiter {
    state: Mutex<LimiterState>,
}
impl Limiter {
    fn acquire(self: &Arc<Self>, ip: IpAddr) -> Option<ConnectionGuard> {
        let mut state = self.state.lock().ok()?;
        if state.total >= 16 || *state.per_ip.get(&ip).unwrap_or(&0) >= 2 {
            return None;
        }
        state.total += 1;
        *state.per_ip.entry(ip).or_insert(0) += 1;
        Some(ConnectionGuard {
            limiter: Arc::clone(self),
            ip,
        })
    }
}
struct ConnectionGuard {
    limiter: Arc<Limiter>,
    ip: IpAddr,
}
impl Drop for ConnectionGuard {
    fn drop(&mut self) {
        if let Ok(mut state) = self.limiter.state.lock() {
            state.total = state.total.saturating_sub(1);
            if let Some(count) = state.per_ip.get_mut(&self.ip) {
                *count = count.saturating_sub(1);
                if *count == 0 {
                    state.per_ip.remove(&self.ip);
                }
            }
        }
    }
}

#[cfg(test)]
mod limiter_tests {
    use super::*;

    #[test]
    fn global_limit_rejects_seventeenth_connection_across_ips() {
        let limiter = Arc::new(Limiter {
            state: Mutex::new(LimiterState::default()),
        });
        let mut guards = Vec::new();
        for host in 1..=16 {
            let ip = IpAddr::V4(std::net::Ipv4Addr::new(10, 0, 0, host));
            guards.push(
                limiter
                    .acquire(ip)
                    .expect("connection is under the global cap"),
            );
        }

        let seventeenth_ip = IpAddr::V4(std::net::Ipv4Addr::new(10, 0, 1, 1));
        assert!(limiter.acquire(seventeenth_ip).is_none());

        drop(guards);
        assert!(limiter.acquire(seventeenth_ip).is_some());
    }
}
pub struct HttpContentServer {
    listener: Arc<TcpListener>,
    stop: Arc<AtomicBool>,
    accept_handle: Mutex<Option<JoinHandle<()>>>,
    worker_handles: Arc<Mutex<Vec<JoinHandle<()>>>>,
    active: Arc<Mutex<HashMap<u64, TcpStream>>>,
}

fn reap_finished_handles(handles: &Arc<Mutex<Vec<JoinHandle<()>>>>) {
    if let Ok(mut list) = handles.lock() {
        let mut unfinished = Vec::new();
        for handle in list.drain(..) {
            if handle.is_finished() {
                let _ = handle.join();
            } else {
                unfinished.push(handle);
            }
        }
        *list = unfinished;
    }
}

impl HttpContentServer {
    pub fn bind(
        addr: SocketAddr,
        content: Arc<ContentIndex>,
        sessions: ActiveSessions,
    ) -> io::Result<Self> {
        let listener = Arc::new(TcpListener::bind(addr)?);
        listener.set_nonblocking(true)?;
        let stop = Arc::new(AtomicBool::new(false));
        let limiter = Arc::new(Limiter {
            state: Mutex::new(LimiterState::default()),
        });
        let workers = Arc::new(Mutex::new(Vec::new()));
        let active = Arc::new(Mutex::new(HashMap::new()));
        let next_socket_id = Arc::new(AtomicU64::new(1));

        let listener2 = Arc::clone(&listener);
        let stop2 = Arc::clone(&stop);
        let workers2 = Arc::clone(&workers);
        let active2 = Arc::clone(&active);
        let next_socket_id2 = Arc::clone(&next_socket_id);
        let accept_handle = thread::spawn(move || {
            while !stop2.load(Ordering::Acquire) {
                reap_finished_handles(&workers2);
                if stop2.load(Ordering::Acquire) {
                    break;
                }
                match listener2.accept() {
                    Ok((mut stream, peer)) => {
                        if stop2.load(Ordering::Acquire) {
                            let _ = stream.shutdown(Shutdown::Both);
                            break;
                        }
                        // Accepted sockets can inherit the listener's nonblocking mode.
                        if stream.set_nonblocking(false).is_err()
                            || stream.set_read_timeout(Some(IO_TIMEOUT)).is_err()
                            || stream.set_write_timeout(Some(IO_TIMEOUT)).is_err()
                        {
                            let _ = stream.shutdown(Shutdown::Both);
                            continue;
                        }
                        let guard = match limiter.acquire(peer.ip()) {
                            Some(g) => g,
                            None => {
                                let _ = send_status(
                                    &mut stream,
                                    "503 Service Unavailable",
                                    &[("Content-Length", "0")],
                                    false,
                                );
                                let _ = stream.shutdown(Shutdown::Both);
                                continue;
                            }
                        };
                        let socket_id = next_socket_id2.fetch_add(1, Ordering::Relaxed);
                        if let Ok(cloned) = stream.try_clone()
                            && let Ok(mut list) = active2.lock()
                            && !stop2.load(Ordering::Acquire)
                        {
                            list.insert(socket_id, cloned);
                        }
                        let c = Arc::clone(&content);
                        let s = Arc::clone(&sessions);
                        let stopped = Arc::clone(&stop2);
                        let active3 = Arc::clone(&active2);
                        let handle = thread::spawn(move || {
                            serve_connection(stream, guard, c, s, &stopped);
                            if let Ok(mut list) = active3.lock() {
                                list.remove(&socket_id);
                            }
                        });
                        if let Ok(mut list) = workers2.lock() {
                            list.push(handle);
                        }
                    }
                    Err(e) if e.kind() == io::ErrorKind::WouldBlock => {
                        thread::sleep(Duration::from_millis(10))
                    }
                    Err(_) => {
                        if stop2.load(Ordering::Acquire) {
                            break;
                        }
                        thread::sleep(Duration::from_millis(10));
                    }
                }
            }
        });

        Ok(Self {
            listener,
            stop,
            accept_handle: Mutex::new(Some(accept_handle)),
            worker_handles: workers,
            active,
        })
    }

    pub fn local_addr(&self) -> io::Result<SocketAddr> {
        self.listener.local_addr()
    }

    pub fn shutdown(&self) -> io::Result<()> {
        self.stop.store(true, Ordering::Release);
        if let Ok(mut active) = self.active.lock() {
            for stream in active.values() {
                let _ = stream.shutdown(Shutdown::Both);
            }
            active.clear();
        }
        if let Ok(mut slot) = self.accept_handle.lock()
            && let Some(handle) = slot.take()
        {
            let deadline = Instant::now() + Duration::from_millis(750);
            while !handle.is_finished() && Instant::now() < deadline {
                thread::sleep(Duration::from_millis(10));
            }
            if handle.is_finished() {
                let _ = handle.join();
            }
        }
        let deadline = Instant::now() + Duration::from_secs(2);
        while Instant::now() < deadline {
            let mut unfinished = Vec::new();
            if let Ok(mut handles) = self.worker_handles.lock() {
                for handle in handles.drain(..) {
                    if handle.is_finished() {
                        let _ = handle.join();
                    } else {
                        unfinished.push(handle);
                    }
                }
                *handles = unfinished;
            }
            if self
                .worker_handles
                .lock()
                .map(|h| h.is_empty())
                .unwrap_or(true)
            {
                break;
            }
            thread::sleep(Duration::from_millis(10));
        }
        Ok(())
    }
}
impl Drop for HttpContentServer {
    fn drop(&mut self) {
        let _ = self.shutdown();
    }
}

struct Request {
    method: String,
    target: String,
    headers: Vec<(String, String)>,
}
fn serve_connection(
    mut stream: TcpStream,
    _guard: ConnectionGuard,
    content: Arc<ContentIndex>,
    sessions: ActiveSessions,
    stop: &AtomicBool,
) {
    let bytes = match read_request(&mut stream) {
        Ok(bytes) => bytes,
        Err(ReadError::Oversized) => {
            let _ = send_status(
                &mut stream,
                "431 Request Header Fields Too Large",
                &[("Content-Length", "0")],
                false,
            );
            let _ = stream.shutdown(Shutdown::Both);
            return;
        }
        Err(ReadError::Timeout) => {
            let _ = send_status(
                &mut stream,
                "408 Request Timeout",
                &[("Content-Length", "0")],
                false,
            );
            let _ = stream.shutdown(Shutdown::Both);
            return;
        }
        Err(_) => {
            let _ = send_status(
                &mut stream,
                "400 Bad Request",
                &[("Content-Length", "0")],
                false,
            );
            let _ = stream.shutdown(Shutdown::Both);
            return;
        }
    };
    let request = match parse_request(&bytes) {
        Ok(r) => r,
        Err(_) => {
            let _ = send_status(
                &mut stream,
                "400 Bad Request",
                &[("Content-Length", "0")],
                false,
            );
            let _ = stream.shutdown(Shutdown::Both);
            return;
        }
    };

    if request.method != "GET" && request.method != "HEAD" {
        let _ = send_status(
            &mut stream,
            "405 Method Not Allowed",
            &[("Allow", "GET, HEAD"), ("Content-Length", "0")],
            false,
        );
        let _ = stream.shutdown(Shutdown::Both);
        return;
    }
    if !valid_target(&request.target) {
        let _ = send_status(
            &mut stream,
            "400 Bad Request",
            &[("Content-Length", "0")],
            false,
        );
        let _ = stream.shutdown(Shutdown::Both);
        return;
    }

    let session_headers: Vec<&str> = request
        .headers
        .iter()
        .filter(|(n, _)| n.eq_ignore_ascii_case("x-qf-session"))
        .map(|(_, v)| v.as_str())
        .collect();
    if session_headers.len() != 1 {
        let _ = send_status(
            &mut stream,
            "401 Unauthorized",
            &[("Content-Length", "0")],
            false,
        );
        let _ = stream.shutdown(Shutdown::Both);
        return;
    }
    let session = match parse_session(session_headers[0]) {
        Some(s) => s,
        None => {
            let _ = send_status(
                &mut stream,
                "401 Unauthorized",
                &[("Content-Length", "0")],
                false,
            );
            let _ = stream.shutdown(Shutdown::Both);
            return;
        }
    };
    let authorized = sessions
        .read()
        .map(|set| set.contains(&session))
        .unwrap_or(false);
    if !authorized {
        let _ = send_status(
            &mut stream,
            "403 Forbidden",
            &[("Content-Length", "0")],
            false,
        );
        let _ = stream.shutdown(Shutdown::Both);
        return;
    }

    let pak = match content.find(&request.target) {
        Some(p) => p,
        None => {
            let _ = send_status(
                &mut stream,
                "404 Not Found",
                &[("Content-Length", "0")],
                false,
            );
            let _ = stream.shutdown(Shutdown::Both);
            return;
        }
    };

    let range_headers: Vec<&str> = request
        .headers
        .iter()
        .filter(|(n, _)| n.eq_ignore_ascii_case("range"))
        .map(|(_, v)| v.as_str())
        .collect();
    if range_headers.len() > 1 {
        return_416(&mut stream, pak.size);
        return;
    }
    let range = if let Some(value) = range_headers.first() {
        match parse_range(value, pak.size) {
            Ok(r) => Some(r),
            Err(_) => {
                return_416(&mut stream, pak.size);
                return;
            }
        }
    } else {
        None
    };

    let mut file = match File::open(&pak.path) {
        Ok(f) => f,
        Err(_) => {
            let _ = send_status(
                &mut stream,
                "500 Internal Server Error",
                &[("Content-Length", "0")],
                false,
            );
            let _ = stream.shutdown(Shutdown::Both);
            return;
        }
    };
    match verify_file(&mut file, pak.size, &pak.sha) {
        Ok(true) => {}
        _ => {
            let _ = send_status(
                &mut stream,
                "500 Internal Server Error",
                &[("Content-Length", "0")],
                false,
            );
            let _ = stream.shutdown(Shutdown::Both);
            return;
        }
    }

    let (status, offset, length) = if let Some((start, end)) = range {
        ("206 Partial Content", start, end - start + 1)
    } else {
        ("200 OK", 0, pak.size)
    };
    let length_text = length.to_string();
    let mut headers = vec![
        ("Content-Type", "application/octet-stream"),
        ("Content-Length", length_text.as_str()),
        ("Accept-Ranges", "bytes"),
        ("Connection", "close"),
    ];
    let range_text;
    if let Some((_, end)) = range {
        range_text = format!("bytes {offset}-{end}/{}", pak.size);
        headers.push(("Content-Range", range_text.as_str()));
    }
    if send_status(&mut stream, status, &headers, request.method == "HEAD").is_err() {
        let _ = stream.shutdown(Shutdown::Both);
        return;
    }
    if request.method == "HEAD" {
        let _ = stream.shutdown(Shutdown::Both);
        return;
    }
    if file.seek(SeekFrom::Start(offset)).is_err() {
        let _ = stream.shutdown(Shutdown::Both);
        return;
    }

    let mut remaining = length;
    let mut buffer = [0u8; 64 * 1024];
    while remaining > 0 && !stop.load(Ordering::Acquire) {
        let count = remaining.min(buffer.len() as u64) as usize;
        match file.read(&mut buffer[..count]) {
            Ok(0) => break,
            Ok(n) => {
                if stream.write_all(&buffer[..n]).is_err() {
                    break;
                }
                remaining -= n as u64;
            }
            Err(e) if e.kind() == io::ErrorKind::Interrupted => continue,
            Err(_) => break,
        }
    }
    let _ = stream.shutdown(Shutdown::Both);
}

fn return_416(stream: &mut TcpStream, size: u64) {
    let cr = format!("bytes */{size}");
    let _ = send_status(
        stream,
        "416 Range Not Satisfiable",
        &[("Content-Range", cr.as_str()), ("Content-Length", "0")],
        false,
    );
    let _ = stream.shutdown(Shutdown::Both);
}

#[derive(Clone, Copy)]
enum ReadError {
    Oversized,
    Timeout,
    Closed,
}

fn read_request(stream: &mut TcpStream) -> Result<Vec<u8>, ReadError> {
    let mut bytes = Vec::with_capacity(1024);
    let mut chunk = [0u8; 1024];
    loop {
        match stream.read(&mut chunk) {
            Ok(0) => return Err(ReadError::Closed),
            Ok(n) => {
                if bytes.len().saturating_add(n) > HEADER_LIMIT {
                    return Err(ReadError::Oversized);
                }
                bytes.extend_from_slice(&chunk[..n]);
                if bytes.windows(4).any(|w| w == b"\r\n\r\n") {
                    return Ok(bytes);
                }
            }
            Err(e)
                if e.kind() == io::ErrorKind::WouldBlock || e.kind() == io::ErrorKind::TimedOut =>
            {
                return Err(ReadError::Timeout);
            }
            Err(e) if e.kind() == io::ErrorKind::Interrupted => continue,
            Err(_) => return Err(ReadError::Closed),
        }
    }
}

fn parse_request(bytes: &[u8]) -> Result<Request, ()> {
    if bytes.contains(&0) {
        return Err(());
    }
    let end = bytes.windows(4).position(|w| w == b"\r\n\r\n").ok_or(())?;
    let head = &bytes[..end];
    let mut i = 0;
    while i < head.len() {
        if head[i] == 13 {
            if i + 1 >= head.len() || head[i + 1] != 10 {
                return Err(());
            }
            i += 2;
        } else if head[i] == 10 {
            return Err(());
        } else {
            i += 1;
        }
    }
    let text = std::str::from_utf8(head).map_err(|_| ())?;
    let mut lines = text.split("\r\n");
    let mut parts = lines.next().ok_or(())?.split(' ');
    let method = parts.next().ok_or(())?.to_string();
    let target = parts.next().ok_or(())?.to_string();
    let version = parts.next().ok_or(())?;
    if parts.next().is_some() || (version != "HTTP/1.0" && version != "HTTP/1.1") {
        return Err(());
    }

    let mut headers = Vec::new();
    for line in lines {
        if line.is_empty() {
            continue;
        }
        if line
            .as_bytes()
            .first()
            .is_some_and(|b| *b == b' ' || *b == b'\t')
        {
            return Err(());
        }
        let (name, value) = line.split_once(':').ok_or(())?;
        if name.is_empty() || !name.as_bytes().iter().all(|b| is_token(*b)) {
            return Err(());
        }
        if value.as_bytes().iter().any(|b| *b < 32 && *b != b'\t') {
            return Err(());
        }
        headers.push((
            name.to_ascii_lowercase(),
            value.trim_matches([' ', '\t']).to_string(),
        ));
    }
    let mut transfer = 0;
    let mut host = 0;
    let mut content_length = 0;
    for (name, value) in &headers {
        if name == "transfer-encoding" {
            transfer += 1;
        }
        if name == "host" {
            host += 1;
        }
        if name == "content-length" {
            content_length += 1;
            if value != "0" {
                return Err(());
            }
        }
    }
    if transfer != 0 || host > 1 || content_length > 1 {
        return Err(());
    }
    Ok(Request {
        method,
        target,
        headers,
    })
}

fn is_token(b: u8) -> bool {
    matches!(b, b'!'|b'#'|b'$'|b'%'|b'&'|b'\''|b'*'|b'+'|b'-'|b'.'|b'^'|b'_'|b'`'|b'|'|b'~'|b'0'..=b'9'|b'A'..=b'Z'|b'a'..=b'z')
}

fn valid_target(target: &str) -> bool {
    if target.len() > 2048
        || !target.is_ascii()
        || !target.starts_with("/files/")
        || target.contains(['%', '?', '#', '\\', ' ', '\r', '\n'])
        || target.contains("//")
        || target.contains("/./")
    {
        return false;
    }
    let name = &target[7..];
    !(name.is_empty() || name.contains('/') || name == "." || name == "..")
}
fn parse_session(value: &str) -> Option<(u32, u32)> {
    let value = value.trim_matches([' ', '\t']);
    if value.is_empty() {
        return None;
    }
    if value.len() == 16 && value.as_bytes().iter().all(u8::is_ascii_hexdigit) {
        let a = u32::from_str_radix(&value[..8], 16).ok()?;
        let b = u32::from_str_radix(&value[8..], 16).ok()?;
        return Some((a, b));
    }
    let pos = value.find([':', '-', ',', '/', '|', ';', ' ', '\t'])?;
    if pos == 0 || pos + 1 >= value.len() {
        return None;
    }
    let left = value[..pos].trim_matches([' ', '\t']);
    let right = value[pos + 1..].trim_matches([' ', '\t']);
    if left.is_empty()
        || right.is_empty()
        || right.contains([':', '-', ',', '/', '|', ';', ' ', '\t'])
    {
        return None;
    }
    let parse = |text: &str| -> Option<u32> {
        if let Some(hex) = text.strip_prefix("0x") {
            u32::from_str_radix(hex, 16).ok()
        } else if let Some(hex) = text.strip_prefix("0X") {
            u32::from_str_radix(hex, 16).ok()
        } else {
            text.parse::<u32>().ok()
        }
    };
    Some((parse(left)?, parse(right)?))
}

fn parse_range(value: &str, size: u64) -> Result<(u64, u64), ()> {
    let value = value.trim_matches([' ', '\t']);
    let rest = if value.len() >= 6 && value[..6].eq_ignore_ascii_case("bytes=") {
        &value[6..]
    } else {
        return Err(());
    };
    if rest.is_empty() || rest.contains(',') || rest.contains([' ', '\t']) {
        return Err(());
    }
    let (offset_text, end_text) = rest.split_once('-').ok_or(())?;
    if offset_text.is_empty()
        || !offset_text.as_bytes().iter().all(u8::is_ascii_digit)
        || (!end_text.is_empty() && !end_text.as_bytes().iter().all(u8::is_ascii_digit))
    {
        return Err(());
    }
    let offset = offset_text.parse::<u64>().map_err(|_| ())?;
    if size == 0 || offset >= size {
        return Err(());
    }
    let end = if end_text.is_empty() {
        size - 1
    } else {
        let end = end_text.parse::<u64>().map_err(|_| ())?;
        if end < offset || end >= size {
            return Err(());
        }
        end
    };
    Ok((offset, end))
}

fn send_status(
    stream: &mut TcpStream,
    status: &str,
    headers: &[(&str, &str)],
    _head_only: bool,
) -> io::Result<()> {
    let mut response = format!("HTTP/1.1 {status}\r\n");
    for (name, value) in headers {
        response.push_str(name);
        response.push_str(": ");
        response.push_str(value);
        response.push_str("\r\n");
    }
    if !headers
        .iter()
        .any(|(name, _)| name.eq_ignore_ascii_case("connection"))
    {
        response.push_str("Connection: close\r\n");
    }
    response.push_str("\r\n");
    stream.write_all(response.as_bytes())
}

fn sha256_file(path: &Path) -> io::Result<[u8; 32]> {
    let mut file = File::open(path)?;
    sha256_reader(&mut file)
}

fn verify_file(file: &mut File, size: u64, sha: &[u8; 32]) -> io::Result<bool> {
    if file.metadata()?.len() != size {
        return Ok(false);
    }
    file.seek(SeekFrom::Start(0))?;
    let actual = sha256_reader(file)?;
    file.seek(SeekFrom::Start(0))?;
    Ok(actual == *sha)
}

fn sha256_reader(reader: &mut impl Read) -> io::Result<[u8; 32]> {
    let mut hash = Sha256::new();
    let mut buffer = [0u8; 64 * 1024];
    loop {
        match reader.read(&mut buffer) {
            Ok(0) => break,
            Ok(n) => hash.update(&buffer[..n]),
            Err(e) if e.kind() == io::ErrorKind::Interrupted => continue,
            Err(e) => return Err(e),
        }
    }
    Ok(hash.finalize())
}

#[cfg(test)]
mod http_content_tests {
    use super::*;
    use qf_content::{sha256::sha256_bytes, vfs::MountedPak};
    use std::path::PathBuf;

    struct FixtureDir(PathBuf);

    impl FixtureDir {
        fn new() -> Self {
            let root = std::env::var_os("CARGO_TARGET_DIR")
                .map(PathBuf::from)
                .unwrap_or_else(|| PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../target"))
                .join("http-content-required-tests")
                .join(std::process::id().to_string());
            let _ = std::fs::remove_dir_all(&root);
            std::fs::create_dir_all(&root).unwrap();
            Self(root)
        }
    }

    impl Drop for FixtureDir {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }

    #[test]
    fn selected_map_pack_is_required_and_remains_last_in_manifest_order() {
        let fixture = FixtureDir::new();
        let base_path = fixture.0.join("base.pk3");
        let map_path = fixture.0.join("arena.pk3");
        let base_bytes = b"optional pack bytes";
        let map_bytes = b"active map pack bytes";
        std::fs::write(&base_path, base_bytes).unwrap();
        std::fs::write(&map_path, map_bytes).unwrap();
        let base_sha = sha256_bytes(base_bytes);
        let map_sha = sha256_bytes(map_bytes);
        let paks = [
            MountedPak {
                pak_name: "base.pk3".into(),
                path: base_path,
                size_bytes: base_bytes.len() as u64,
                sha256: base_sha,
            },
            MountedPak {
                pak_name: "arena.pk3".into(),
                path: map_path,
                size_bytes: map_bytes.len() as u64,
                sha256: map_sha,
            },
        ];
        let allowed = HashSet::from([base_sha, map_sha]);
        let required = HashSet::from([map_sha]);

        let manifest = ContentIndex::from_paks_with_required(&paks, &allowed, &required)
            .unwrap()
            .manifest();

        assert_eq!(manifest.len(), 2);
        assert_eq!(manifest[0].pak_name, "base.pk3");
        assert!(!manifest[0].required);
        assert_eq!(manifest[1].pak_name, "arena.pk3");
        assert!(manifest[1].required);
    }

    #[test]
    fn range_accepts_open_and_bounded_suffixes() {
        assert_eq!(parse_range("bytes=3-", 10), Ok((3, 9)));
        assert_eq!(parse_range("bytes=3-7", 10), Ok((3, 7)));
        assert!(parse_range("bytes=8-3", 10).is_err());
        assert!(parse_range("bytes=3-10", 10).is_err());
    }
}
