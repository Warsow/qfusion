use std::{
    hint::spin_loop,
    io,
    net::{SocketAddr, UdpSocket},
    time::{Duration, Instant},
};

use qf_protocol::MonoTime;

use super::{
    PacingAction, ServerCore, UDP_DISCONNECT_DRAIN_GRACE, UDP_OUTBOUND_DRAIN_BUDGET,
    UDP_OUTBOUND_RETRY_DELAY, UDP_RECEIVE_DRAIN_BUDGET, server_pacing_action,
};
use crate::{ServerError, ServerResult};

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
        for _ in 0..UDP_RECEIVE_DRAIN_BUDGET {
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
        let mut retry_deadline = None;
        let mut pending_outbound = None;
        loop {
            let now = MonoTime(started.elapsed());
            self.drain_receive(now, &mut buffer)?;

            let now = MonoTime(started.elapsed());
            self.core.tick(now)?;

            let retry_due = retry_deadline.is_none_or(|deadline: MonoTime| now.0 >= deadline.0);
            let mut outbound_budget_exhausted = false;
            if retry_due {
                retry_deadline = None;
                let mut sent = 0;
                for _ in 0..UDP_OUTBOUND_DRAIN_BUDGET {
                    let transmit_now = MonoTime(started.elapsed());
                    if pending_outbound.is_none() {
                        pending_outbound = self.core.poll_transmit(transmit_now)?;
                    }
                    let Some(outbound) = pending_outbound.as_ref() else {
                        break;
                    };

                    match self
                        .socket
                        .send_to(outbound.datagram.as_slice(), outbound.addr)
                    {
                        Ok(_) => {
                            pending_outbound = None;
                            sent += 1;
                        }
                        Err(error) if error.kind() == io::ErrorKind::ConnectionReset => {
                            pending_outbound = None;
                            sent += 1;
                        }
                        Err(error)
                            if matches!(
                                error.kind(),
                                io::ErrorKind::WouldBlock | io::ErrorKind::Interrupted
                            ) =>
                        {
                            let retry_now = MonoTime(started.elapsed());
                            retry_deadline = Some(MonoTime(
                                retry_now.0.saturating_add(UDP_OUTBOUND_RETRY_DELAY),
                            ));
                            break;
                        }
                        Err(error) => {
                            return Err(ServerError::new(format!("UDP send failed: {error}")));
                        }
                    }
                }
                outbound_budget_exhausted = sent == UDP_OUTBOUND_DRAIN_BUDGET;
            }

            let now = MonoTime(started.elapsed());
            if exit_on_disconnect {
                if self.core.ever_had_human() {
                    if self.core.human_count() == 0 {
                        let deadline = *disconnect_drain_deadline.get_or_insert_with(|| {
                            MonoTime(now.0.saturating_add(UDP_DISCONNECT_DRAIN_GRACE))
                        });
                        if now.0 >= deadline.0 {
                            return Ok(());
                        }
                    } else {
                        disconnect_drain_deadline = None;
                    }
                } else if now.0 >= idle_timeout {
                    return Ok(());
                }
            }

            let pacing_now = MonoTime(started.elapsed());
            let idle_deadline = (exit_on_disconnect && !self.core.ever_had_human())
                .then_some(MonoTime(idle_timeout));
            let pending_work_deadline = outbound_budget_exhausted.then_some(pacing_now);
            match server_pacing_action(
                pacing_now,
                [
                    self.core.poll_timeout(),
                    disconnect_drain_deadline,
                    retry_deadline,
                    idle_deadline,
                    pending_work_deadline,
                ]
                .into_iter()
                .flatten(),
            ) {
                PacingAction::Sleep(duration) => std::thread::sleep(duration),
                PacingAction::Yield => std::thread::yield_now(),
                PacingAction::Spin => spin_loop(),
            }
        }
    }
}

impl Drop for Impl {
    fn drop(&mut self) {
        self.core.inner.shutdown(MonoTime::ZERO);
    }
}
