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

/// Maximum UDP datagrams received in one server-loop pass.
pub const UDP_RECEIVE_DRAIN_BUDGET: usize = 256;

/// Maximum UDP datagrams sent in one server-loop pass.
pub const UDP_OUTBOUND_DRAIN_BUDGET: usize = 256;

/// Delay before retrying a nonblocking UDP send that returned `WouldBlock`.
pub const UDP_OUTBOUND_RETRY_DELAY: Duration = Duration::from_millis(1);

/// Maximum time spent draining outbound traffic after a requested server exit.
pub const UDP_DISCONNECT_DRAIN_GRACE: Duration = Duration::from_millis(500);

const SPIN_GUARD: Duration = Duration::from_micros(100);
#[cfg(windows)]
const SLEEP_QUANTUM: Duration = Duration::from_millis(16);
#[cfg(not(windows))]
const SLEEP_QUANTUM: Duration = Duration::from_millis(2);

/// The pacing operation to perform before the next bounded server-loop pass.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum PacingAction {
    /// Sleep only the portion of the deadline that is safe from OS timer rounding.
    Sleep(Duration),
    /// Yield the current thread while continuing to poll I/O and server work.
    Yield,
    /// Spin briefly while continuing to poll I/O and server work.
    Spin,
}

/// Choose pacing from the earliest monotonic deadline without sleeping across its timer guard.
///
/// Both the production UDP loop and trace-limited loop use this policy. All deadlines must share
/// the same monotonic origin as `now`. When the remaining time
/// is below the platform's sleep quantum, callers must continue bounded receive, tick, and send
/// work before yielding or spinning; this avoids coarse Windows sleeps delaying an 8 ms tick.
pub fn server_pacing_action(
    now: MonoTime,
    deadlines: impl IntoIterator<Item = MonoTime>,
) -> PacingAction {
    let Some(deadline) = deadlines.into_iter().min_by_key(|deadline| deadline.0) else {
        return PacingAction::Yield;
    };
    let remaining = deadline.0.saturating_sub(now.0);
    pacing_action_for_remaining(remaining, SLEEP_QUANTUM)
}

fn pacing_action_for_remaining(remaining: Duration, sleep_quantum: Duration) -> PacingAction {
    if remaining <= SPIN_GUARD {
        PacingAction::Spin
    } else if remaining > sleep_quantum {
        PacingAction::Sleep(remaining - sleep_quantum)
    } else {
        PacingAction::Yield
    }
}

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

#[cfg(test)]
mod pacing_tests {
    use super::{PacingAction, pacing_action_for_remaining, server_pacing_action};
    use qf_protocol::MonoTime;
    use std::time::Duration;

    #[test]
    fn sleep_starts_only_after_the_platform_quantum() {
        for quantum in [Duration::from_millis(2), Duration::from_millis(16)] {
            assert_eq!(
                pacing_action_for_remaining(quantum, quantum),
                PacingAction::Yield
            );
            assert_eq!(
                pacing_action_for_remaining(quantum + Duration::from_nanos(1), quantum),
                PacingAction::Sleep(Duration::from_nanos(1))
            );
        }
    }

    #[test]
    fn pacing_uses_the_earliest_deadline_and_preserves_a_spin_guard() {
        let now = MonoTime(Duration::from_millis(10));
        #[cfg(windows)]
        let expected = PacingAction::Sleep(Duration::from_millis(4));
        #[cfg(not(windows))]
        let expected = PacingAction::Sleep(Duration::from_millis(18));
        assert_eq!(
            server_pacing_action(
                now,
                [
                    MonoTime(Duration::from_millis(40)),
                    MonoTime(Duration::from_millis(30))
                ]
            ),
            expected
        );
        assert_eq!(
            pacing_action_for_remaining(Duration::from_micros(100), Duration::from_millis(2)),
            PacingAction::Spin
        );
        assert_eq!(
            pacing_action_for_remaining(Duration::from_micros(101), Duration::from_millis(2)),
            PacingAction::Yield
        );
    }
}
