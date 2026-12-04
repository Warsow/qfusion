//! Construction of local and remote network-only client sessions.
//!
//! The factory owns launch-mode differences, but both paths return the same
//! [`crate::session::NetworkSession`] runtime and a monotonic origin used for all protocol time.

use std::net::{IpAddr, Ipv4Addr, Ipv6Addr, SocketAddr, ToSocketAddrs, UdpSocket};
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};

use crate::cli::CliOptions;
use crate::content::{LoadedMap, mount_content};
use crate::session::net::{ClientPhase, ClientResources, ConnectConfig};
use crate::session::{LocalServerConfig, LocalServerProcess, NetworkSession};

/// The network runtime and monotonic clock origin for one launch.
pub struct SessionLaunch {
    /// Network-only session; local runs own their qf-server child here.
    pub session: NetworkSession,
    /// Origin paired with the `MonoTime::ZERO` passed into the connection phase.
    pub clock_origin: Instant,
}

static LAST_NONCE: AtomicU64 = AtomicU64::new(1);

fn next_nonce() -> u64 {
    let wall_clock = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap_or_default()
        .as_nanos() as u64;
    let mut previous = LAST_NONCE.load(Ordering::Relaxed);
    loop {
        let nonce = wall_clock.max(previous.saturating_add(1)).max(1);
        match LAST_NONCE.compare_exchange_weak(
            previous,
            nonce,
            Ordering::Relaxed,
            Ordering::Relaxed,
        ) {
            Ok(_) => return nonce,
            Err(observed) => previous = observed,
        }
    }
}

fn bind_for_peer(peer: SocketAddr, loopback: bool) -> Result<UdpSocket, String> {
    let local = match (peer.ip(), loopback) {
        (IpAddr::V4(_), true) => SocketAddr::new(IpAddr::V4(Ipv4Addr::LOCALHOST), 0),
        (IpAddr::V6(_), true) => SocketAddr::new(IpAddr::V6(Ipv6Addr::LOCALHOST), 0),
        (IpAddr::V4(_), false) => SocketAddr::new(IpAddr::V4(Ipv4Addr::UNSPECIFIED), 0),
        (IpAddr::V6(_), false) => SocketAddr::new(IpAddr::V6(Ipv6Addr::UNSPECIFIED), 0),
    };
    let socket = UdpSocket::bind(local).map_err(|error| format!("UDP bind {local}: {error}"))?;
    socket
        .set_nonblocking(true)
        .map_err(|error| format!("configure nonblocking UDP socket: {error}"))?;
    Ok(socket)
}

/// Build the local or remote network session for a CLI request.
///
/// `start_match` is reserved for bounded local Bomb screenshot setup; ordinary
/// local window launches leave match start under server control.
pub fn create_session(options: &CliOptions, start_match: bool) -> Result<SessionLaunch, String> {
    let (peer, preloaded, assets, local_server) = if let Some(input) = &options.input {
        let map = LoadedMap::load(input, options.entry.as_deref())
            .map_err(|error| format!("failed to preload map: {error}"))?;
        let assets = mount_content(&options.game_dirs, map.map_pk3());
        let server = LocalServerProcess::spawn(&LocalServerConfig {
            map_input: input.clone(),
            entry: options.entry.clone(),
            game_dirs: options.game_dirs.clone(),
            gametype: options.gametype.clone(),
            bots: options.bots,
            start_match: start_match && options.gametype == crate::session::GametypeKind::Bomb,
            server_bin: options.server_bin.clone(),
            startup_timeout: Duration::from_secs(300),
        })
        .map_err(|error| format!("failed to start local qf-server: {error}"))?;
        let peer = server.server_addr();
        (peer, Some(map), assets, Some(server))
    } else if let Some(connect) = &options.connect {
        let peer = connect
            .as_str()
            .to_socket_addrs()
            .map_err(|error| format!("cannot resolve server '{connect}': {error}"))?
            .next()
            .ok_or_else(|| format!("server '{connect}' resolved to no addresses"))?;
        (peer, None, mount_content(&options.game_dirs, None), None)
    } else {
        return Err("choose a local map or --connect HOST:PORT".into());
    };

    let socket = bind_for_peer(peer, local_server.is_some())?;
    let clock_origin = Instant::now();
    let phase = ClientPhase::connect(
        ConnectConfig {
            addr: peer,
            nonce: next_nonce(),
            name: options.name.clone(),
            user_info: Vec::new(),
            password: options.password.clone(),
            initial_team: options.team,
            no_downloads: options.no_downloads,
            downloads_dir: crate::config::paths::downloads_dir(),
        },
        qf_protocol::MonoTime::ZERO,
    )
    .map_err(|error| format!("cannot initialize client connection: {error}"))?;
    let resources = ClientResources::new(assets, preloaded);
    let session = NetworkSession::new(socket, phase, resources, local_server)
        .map_err(|error| format!("cannot construct network session: {error}"))?;
    Ok(SessionLaunch {
        session,
        clock_origin,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn launch_nonces_are_nonzero_and_distinct() {
        let first = next_nonce();
        let second = next_nonce();
        assert_ne!(first, 0);
        assert_ne!(second, 0);
        assert_ne!(first, second);
    }

    #[test]
    fn socket_family_matches_peer_family() {
        let v4 = bind_for_peer("127.0.0.1:1".parse().unwrap(), true).unwrap();
        let v6 = bind_for_peer("[::1]:1".parse().unwrap(), true).unwrap();
        assert!(v4.local_addr().unwrap().is_ipv4());
        assert!(v6.local_addr().unwrap().is_ipv6());
    }
}
