use std::{
    io,
    net::{SocketAddr, UdpSocket},
    time::{Duration, Instant},
};

use qf_protocol::MonoTime;

use super::ServerCore;
use crate::{ServerError, ServerResult};

const DISCONNECT_DRAIN_GRACE: Duration = Duration::from_millis(500);
const OUTBOUND_RETRY_DELAY: Duration = Duration::from_millis(1);
const RECEIVE_DRAIN_BUDGET: usize = 256;

pub(crate) struct Impl {
    socket: UdpSocket,
    core: ServerCore,
}

impl Impl {
    pub(crate) fn bind(addr: SocketAddr, core: ServerCore) -> ServerResult<Self> {
        let socket = UdpSocket::bind(addr)
            .map_err(|error| ServerError::new(format!("UDP bind failed: {error}")))?;
        socket
            .set_nonblocking(true)
            .map_err(|error| ServerError::new(format!("UDP nonblocking setup failed: {error}")))?;
        Ok(Self { socket, core })
    }

    pub(crate) fn local_addr(&self) -> io::Result<SocketAddr> {
        self.socket.local_addr()
    }

    fn drain_receive(&mut self, now: MonoTime, buffer: &mut [u8]) -> ServerResult<()> {
        for _ in 0..RECEIVE_DRAIN_BUDGET {
            match self.socket.recv_from(buffer) {
                Ok((length, addr)) => self.core.handle_datagram(now, addr, &buffer[..length])?,
                Err(error) if error.kind() == io::ErrorKind::WouldBlock => break,
                Err(error)
                    if matches!(
                        error.kind(),
                        io::ErrorKind::Interrupted | io::ErrorKind::ConnectionReset
                    ) =>
                {
                    continue;
                }
                Err(error) => {
                    return Err(ServerError::new(format!("UDP receive failed: {error}")));
                }
            }
        }
        Ok(())
    }

    pub(crate) fn run(
        &mut self,
        exit_on_disconnect: bool,
        idle_timeout: Duration,
    ) -> ServerResult<()> {
        let started = Instant::now();
        let result = self.run_loop(started, exit_on_disconnect, idle_timeout);
        self.core.inner.shutdown(MonoTime(started.elapsed()));
        result
    }

    fn run_loop(
        &mut self,
        started: Instant,
        exit_on_disconnect: bool,
        idle_timeout: Duration,
    ) -> ServerResult<()> {
        let mut buffer = [0_u8; 65_536];
        let mut disconnect_drain_deadline = None;
        let mut pending_outbound = None;
        loop {
            let now = MonoTime(started.elapsed());
            self.drain_receive(now, &mut buffer)?;

            let now = MonoTime(started.elapsed());
            self.core.tick(now)?;
            let mut retry_outbound = false;
            loop {
                if pending_outbound.is_none() {
                    pending_outbound = self.core.poll_transmit(now)?;
                }

                let send_result = match pending_outbound.as_ref() {
                    Some(outbound) => Some(
                        self.socket
                            .send_to(outbound.datagram.as_slice(), outbound.addr),
                    ),
                    None => None,
                };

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
                        return Err(ServerError::new(format!("UDP send failed: {error}")));
                    }
                }
            }

            if exit_on_disconnect {
                if self.core.ever_had_human() {
                    if self.core.human_count() == 0 {
                        let deadline = *disconnect_drain_deadline
                            .get_or_insert_with(|| Instant::now() + DISCONNECT_DRAIN_GRACE);
                        if Instant::now() >= deadline {
                            return Ok(());
                        }
                    } else {
                        disconnect_drain_deadline = None;
                    }
                } else if started.elapsed() >= idle_timeout {
                    return Ok(());
                }
            }

            let max_sleep = Duration::from_millis(5);
            let sleep = if retry_outbound {
                OUTBOUND_RETRY_DELAY
            } else {
                self.core
                    .poll_timeout()
                    .map(|deadline| deadline.saturating_sub(now))
                    .unwrap_or(max_sleep)
                    .min(max_sleep)
            };
            std::thread::sleep(sleep.max(Duration::from_millis(1)));
        }
    }
}

impl Drop for Impl {
    fn drop(&mut self) {
        self.core.inner.shutdown(MonoTime::ZERO);
    }
}
