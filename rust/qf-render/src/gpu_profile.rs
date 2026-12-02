//! GPU timestamp readback and rolling frame timing statistics.
//!
//! This module is available only with the crate's `profile` feature.  It uses
//! three in-flight query slots so that a completed frame can be read back while
//! the next frames are rendered.  World timestamps occupy query indices zero
//! and one; HUD timestamps occupy indices two and three when the HUD pass opts
//! into profiling.
//!
//! Profiling is disabled at construction time when the selected adapter does not
//! expose [`wgpu::Features::TIMESTAMP_QUERY`].  When it is disabled, renderer
//! code receives `None` from [`crate::gpu_profile::GpuProfiler::new`] and continues without GPU
//! timestamp writes.

use std::sync::{
    Arc,
    atomic::{AtomicU8, Ordering},
};

const SLOT_COUNT: usize = 3;
const QUERY_COUNT: u32 = 4;
const QUERY_BYTES: u64 = QUERY_COUNT as u64 * size_of::<u64>() as u64;

const STATE_AVAILABLE: u8 = 0;
const STATE_PENDING: u8 = 1;
const STATE_READY: u8 = 2;
const STATE_FAILED: u8 = 3;

struct Slot {
    query_set: wgpu::QuerySet,
    resolve: wgpu::Buffer,
    readback: wgpu::Buffer,
    state: Arc<AtomicU8>,
    hud_queried: bool,
}

#[derive(Default)]
struct Rolling {
    samples: u64,
    sum_ms: f64,
    max_ms: f64,
}

impl Rolling {
    fn push(&mut self, value: f64) {
        self.samples += 1;
        self.sum_ms += value;
        self.max_ms = self.max_ms.max(value);
    }

    fn average_ms(&self) -> f64 {
        self.sum_ms / self.samples.max(1) as f64
    }
}

/// Rotating GPU timestamp profiler for world and optional HUD render passes.
///
/// A slot represents one submitted frame's four possible timestamp queries.
/// Call [`Self::begin_frame`], attach its returned slot to world
/// and optionally HUD passes, encode resolution and copy, submit, then map and
/// later wait for/read the slot.  The implementation may temporarily return no
/// slot if all three readback buffers are still in flight.
pub struct GpuProfiler {
    slots: Vec<Slot>,
    next: usize,
    timestamp_period: f32,
    warned_unavailable: bool,
    world: Rolling,
    hud: Rolling,
}

impl GpuProfiler {
    /// Creates a profiler if the adapter supports timestamp queries.
    ///
    /// The queue supplies the timestamp period used to convert raw GPU ticks
    /// into milliseconds.  If `supported_features` lacks
    /// [`wgpu::Features::TIMESTAMP_QUERY`], this method returns `None` and logs
    /// the adapter limitation.
    pub fn new(
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        supported_features: wgpu::Features,
    ) -> Option<Self> {
        if !supported_features.contains(wgpu::Features::TIMESTAMP_QUERY) {
            tracing::info!("GPU timestamp profiling unavailable: adapter lacks TIMESTAMP_QUERY");
            return None;
        }
        let slots = (0..SLOT_COUNT)
            .map(|index| Slot {
                query_set: device.create_query_set(&wgpu::QuerySetDescriptor {
                    label: Some(&format!("GPU timestamps {index}")),
                    ty: wgpu::QueryType::Timestamp,
                    count: QUERY_COUNT,
                }),
                resolve: device.create_buffer(&wgpu::BufferDescriptor {
                    label: Some(&format!("GPU timestamp resolve {index}")),
                    size: QUERY_BYTES,
                    usage: wgpu::BufferUsages::QUERY_RESOLVE | wgpu::BufferUsages::COPY_SRC,
                    mapped_at_creation: false,
                }),
                readback: device.create_buffer(&wgpu::BufferDescriptor {
                    label: Some(&format!("GPU timestamp readback {index}")),
                    size: QUERY_BYTES,
                    usage: wgpu::BufferUsages::COPY_DST | wgpu::BufferUsages::MAP_READ,
                    mapped_at_creation: false,
                }),
                state: Arc::new(AtomicU8::new(STATE_AVAILABLE)),
                hud_queried: false,
            })
            .collect();
        Some(Self {
            slots,
            next: 0,
            timestamp_period: queue.get_timestamp_period(),
            warned_unavailable: false,
            world: Rolling::default(),
            hud: Rolling::default(),
        })
    }

    /// Acquires an available timestamp slot for a frame.
    ///
    /// Polling and readback harvesting may release older slots.  The return
    /// value is an index valid only for this profiler and must be passed to
    /// [`Self::world_timestamps`],
    /// [`Self::hud_timestamps`],
    /// [`Self::resolve_and_copy`],
    /// [`Self::map_after_submit`], and
    /// [`Self::wait_for_slot`].  Returns `None` while every
    /// slot is pending or otherwise not yet available.
    pub fn begin_frame(&mut self, device: &wgpu::Device) -> Option<usize> {
        if let Err(error) = device.poll(wgpu::PollType::Poll) {
            tracing::warn!(target: "qf_render::gpu", %error, "GPU timestamp poll failed");
        }
        self.harvest_ready();
        for offset in 0..self.slots.len() {
            let index = (self.next + offset) % self.slots.len();
            if self.slots[index].state.load(Ordering::Acquire) == STATE_AVAILABLE {
                self.next = (index + 1) % self.slots.len();
                self.slots[index].hud_queried = false;
                return Some(index);
            }
        }
        if !self.warned_unavailable {
            tracing::debug!(target: "qf_render::gpu", "all GPU timestamp slots are in flight");
            self.warned_unavailable = true;
        }
        None
    }

    /// Returns timestamp writes for the beginning and end of the world pass.
    ///
    /// The returned values use query indices zero and one of `slot`.  `slot`
    /// should have come from [`Self::begin_frame`].
    ///
    /// # Panics
    ///
    /// Panics if `slot` is not a valid index for this profiler's slots.
    pub fn world_timestamps(&self, slot: usize) -> wgpu::RenderPassTimestampWrites<'_> {
        wgpu::RenderPassTimestampWrites {
            query_set: &self.slots[slot].query_set,
            beginning_of_pass_write_index: Some(0),
            end_of_pass_write_index: Some(1),
        }
    }

    /// Returns timestamp writes for the beginning and end of the HUD pass.
    ///
    /// Calling this method marks the slot as having a HUD pass, causing
    /// [`Self::resolve_and_copy`] to resolve all four query
    /// indices instead of only the world pair.  `slot` should be active from
    /// [`Self::begin_frame`].
    ///
    /// # Panics
    ///
    /// Panics if `slot` is not a valid index for this profiler's slots.
    pub fn hud_timestamps(&mut self, slot: usize) -> wgpu::RenderPassTimestampWrites<'_> {
        self.slots[slot].hud_queried = true;
        wgpu::RenderPassTimestampWrites {
            query_set: &self.slots[slot].query_set,
            beginning_of_pass_write_index: Some(2),
            end_of_pass_write_index: Some(3),
        }
    }

    /// Resolves this frame's timestamp queries and copies them to its readback buffer.
    ///
    /// This appends GPU commands to `encoder` and must be called before
    /// submitting the encoder.  It resolves only the world pair unless
    /// [`Self::hud_timestamps`] was called for `slot`.
    ///
    /// # Panics
    ///
    /// Panics if `slot` is not a valid index for this profiler's slots.
    pub fn resolve_and_copy(&self, encoder: &mut wgpu::CommandEncoder, slot: usize) {
        let slot = &self.slots[slot];
        let count = if slot.hud_queried { 4 } else { 2 };
        encoder.resolve_query_set(&slot.query_set, 0..count, &slot.resolve, 0);
        encoder.copy_buffer_to_buffer(&slot.resolve, 0, &slot.readback, 0, QUERY_BYTES);
    }

    /// Requests asynchronous CPU readback after the frame submission completes.
    ///
    /// The slot becomes pending immediately and is promoted to ready or failed
    /// by the asynchronous map callback.  Call this after submitting the encoder
    /// that contains the resolve/copy commands.
    ///
    /// # Panics
    ///
    /// Panics if `slot` is not a valid index for this profiler's slots.
    pub fn map_after_submit(&self, slot: usize) {
        let slot = &self.slots[slot];
        let state = Arc::clone(&slot.state);
        state.store(STATE_PENDING, Ordering::Release);
        slot.readback
            .slice(..)
            .map_async(wgpu::MapMode::Read, move |result| {
                state.store(
                    if result.is_ok() {
                        STATE_READY
                    } else {
                        STATE_FAILED
                    },
                    Ordering::Release,
                );
            });
    }

    /// Blocks until a pending slot is no longer pending and harvests completed samples.
    ///
    /// Polling waits indefinitely for device work.  If the wait or readback fails,
    /// the slot is released and a warning is emitted.  Completed world and optional
    /// HUD durations are added to the profiler's rolling statistics.
    ///
    /// # Panics
    ///
    /// Panics if `slot` is not a valid index for this profiler's slots.
    pub fn wait_for_slot(&mut self, device: &wgpu::Device, slot: usize) {
        while self.slots[slot].state.load(Ordering::Acquire) == STATE_PENDING {
            if let Err(error) = device.poll(wgpu::PollType::Wait {
                submission_index: None,
                timeout: None,
            }) {
                tracing::warn!(target: "qf_render::gpu", %error, "GPU timestamp wait failed");
                self.slots[slot]
                    .state
                    .store(STATE_FAILED, Ordering::Release);
            }
        }
        self.harvest_ready();
    }

    fn harvest_ready(&mut self) {
        for index in 0..self.slots.len() {
            let state = self.slots[index].state.load(Ordering::Acquire);
            if state == STATE_FAILED {
                self.slots[index]
                    .state
                    .store(STATE_AVAILABLE, Ordering::Release);
                tracing::warn!(target: "qf_render::gpu", "GPU timestamp readback failed");
                continue;
            }
            if state != STATE_READY {
                continue;
            }
            let (timestamps, hud_queried) = {
                let slot = &self.slots[index];
                let mapped = slot
                    .readback
                    .slice(..)
                    .get_mapped_range()
                    .expect("completed GPU timestamp mapping");
                let mut timestamps = [0u64; QUERY_COUNT as usize];
                let chunks = mapped.as_chunks::<8>().0;
                for (target, bytes) in timestamps.iter_mut().zip(chunks) {
                    *target = u64::from_ne_bytes(*bytes);
                }
                (timestamps, slot.hud_queried)
            };
            self.slots[index].readback.unmap();
            self.slots[index]
                .state
                .store(STATE_AVAILABLE, Ordering::Release);
            self.warned_unavailable = false;

            let world_ms = timestamp_delta_ms(timestamps[0], timestamps[1], self.timestamp_period);
            self.world.push(world_ms);
            let hud_ms = if hud_queried {
                let hud_ms =
                    timestamp_delta_ms(timestamps[2], timestamps[3], self.timestamp_period);
                self.hud.push(hud_ms);
                Some(hud_ms)
            } else {
                None
            };
            tracing::debug!(
                target: "qf_render::gpu",
                world_gpu_ms = world_ms,
                world_avg_gpu_ms = self.world.average_ms(),
                world_peak_gpu_ms = self.world.max_ms,
                hud_gpu_ms = hud_ms,
                hud_avg_gpu_ms = self.hud.average_ms(),
                hud_peak_gpu_ms = self.hud.max_ms,
                "GPU frame timings"
            );
        }
    }
}

fn timestamp_delta_ms(start: u64, end: u64, timestamp_period: f32) -> f64 {
    end.saturating_sub(start) as f64 * f64::from(timestamp_period) / 1_000_000.0
}

#[cfg(test)]
mod tests {
    use super::timestamp_delta_ms;

    #[test]
    fn timestamp_delta_uses_period_and_milliseconds() {
        assert_eq!(timestamp_delta_ms(10, 20, 1_000.0), 0.01);
        assert_eq!(timestamp_delta_ms(20, 10, 1_000.0), 0.0);
    }
}
