mod core;
mod runtime;
mod snapshot;

use std::{
    collections::HashSet,
    net::SocketAddr,
    sync::{Arc, RwLock},
    time::Duration,
};

use qf_protocol::{BoundedDatagram, MonoTime, S2CReliable, SpawnCount};

use crate::{ServerMatch, ServerResult};

pub type ActiveSessions = Arc<RwLock<HashSet<(u32, u32)>>>;

pub struct NetConfig {
    pub bind: SocketAddr,
    pub spawn_count: SpawnCount,
    pub snapshot_hz: u16,
    pub password: Option<String>,
    pub server_data: S2CReliable,
    pub cookie_secret: [u8; 16],
    pub token_seed: [u8; 32],
}

pub struct ServerCore {
    inner: core::Impl,
}

pub struct Outbound {
    pub addr: SocketAddr,
    pub datagram: BoundedDatagram,
}

impl ServerCore {
    pub fn new(
        config: NetConfig,
        game: ServerMatch,
        sessions: ActiveSessions,
    ) -> ServerResult<Self> {
        core::Impl::new(config, game, sessions).map(|inner| Self { inner })
    }

    pub fn handle_datagram(
        &mut self,
        now: MonoTime,
        addr: SocketAddr,
        bytes: &[u8],
    ) -> ServerResult<()> {
        self.inner.handle_datagram(now, addr, bytes)
    }

    pub fn tick(&mut self, now: MonoTime) -> ServerResult<()> {
        self.inner.tick(now)
    }

    pub fn poll_transmit(&mut self, now: MonoTime) -> ServerResult<Option<Outbound>> {
        self.inner.poll_transmit(now)
    }

    pub fn poll_timeout(&self) -> Option<MonoTime> {
        self.inner.poll_timeout()
    }

    pub fn human_count(&self) -> usize {
        self.inner.human_count()
    }

    pub fn ever_had_human(&self) -> bool {
        self.inner.ever_had_human()
    }

    pub fn game(&self) -> &ServerMatch {
        self.inner.game()
    }

    pub fn set_builtin_content_listener(&mut self, local_addr: SocketAddr) {
        self.inner.set_builtin_content_listener(local_addr);
    }
}

pub struct UdpServer {
    inner: runtime::Impl,
}

impl UdpServer {
    pub fn bind(addr: SocketAddr, core: ServerCore) -> ServerResult<Self> {
        runtime::Impl::bind(addr, core).map(|inner| Self { inner })
    }

    pub fn local_addr(&self) -> std::io::Result<SocketAddr> {
        self.inner.local_addr()
    }

    pub fn run(&mut self, exit_on_disconnect: bool, idle_timeout: Duration) -> ServerResult<()> {
        self.inner.run(exit_on_disconnect, idle_timeout)
    }
}
