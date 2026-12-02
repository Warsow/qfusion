//! GPU staging, texture uploads, and backend preference helpers.
//!
//! Most buffer uploads are built from a [`wgpu::util::StagingBelt`].  Large
//! texture arrays are packed into copy-aligned staging memory, with 256-byte
//! row padding and 64-byte buffer offsets as required by `wgpu`.  Cubemaps and
//! standalone textures submit copies immediately; [`crate::upload::with_texture_upload_batch`]
//! can defer many 2-D uploads to one thread-local batch.
//!
//! Batched upload functions cache ordinary labeled textures within the active
//! closure.  Empty labels and the lightmap-atlas label bypass that cache.
//! Nested texture-upload batches are invalid and trigger an assertion.

#![allow(clippy::field_reassign_with_default, clippy::question_mark)]
use std::cell::RefCell;
use std::collections::HashMap;
use std::collections::hash_map::DefaultHasher;
use std::hash::{Hash, Hasher};

use qf_content::image::Rgba8Image;
use wgpu::util::StagingBelt;

/// Default size of a new [`wgpu::util::StagingBelt`] chunk, in bytes.
pub const STAGING_CHUNK_SIZE: u64 = 1024 * 1024;
const TEXTURE_STAGING_CHUNK_SIZE: u64 = 16 * 1024 * 1024;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
struct PackedMip {
    offset: u64,
    row_bytes: u64,
    padded_row_bytes: u32,
}

fn align_up(value: u64, alignment: u64) -> u64 {
    value.next_multiple_of(alignment)
}

fn packed_mip_layout(mips: &[Rgba8Image]) -> (Vec<PackedMip>, u64) {
    assert!(!mips.is_empty(), "texture upload requires at least one mip");
    let mut layouts = Vec::with_capacity(mips.len());
    let mut offset = 0;
    for mip in mips {
        assert!(
            mip.width > 0 && mip.height > 0,
            "texture mip dimensions must be non-zero"
        );
        let row_bytes = u64::from(mip.width)
            .checked_mul(4)
            .expect("mip row size overflow");
        assert_eq!(
            mip.pixels.len() as u64,
            row_bytes * u64::from(mip.height),
            "texture mip pixels do not match dimensions"
        );
        let padded_row_bytes =
            align_up(row_bytes, wgpu::COPY_BYTES_PER_ROW_ALIGNMENT as u64) as u32;
        offset = align_up(offset, wgpu::COPY_BUFFER_ALIGNMENT);
        layouts.push(PackedMip {
            offset,
            row_bytes,
            padded_row_bytes,
        });
        offset = offset
            .checked_add(u64::from(padded_row_bytes) * u64::from(mip.height))
            .expect("packed texture size overflow");
    }
    (layouts, offset)
}

#[derive(Clone, Eq, Hash, PartialEq)]
struct TextureCacheKey {
    label: String,
    width: u32,
    height: u32,
    mip_count: usize,
    pixel_hash: u64,
    pixel_prefix: Vec<u8>,
}

fn texture_cache_key(label: &str, mips: &[Rgba8Image]) -> Option<TextureCacheKey> {
    if label.is_empty() || label == "lightmap atlas" {
        return None;
    }
    let mut hasher = DefaultHasher::new();
    for mip in mips {
        mip.width.hash(&mut hasher);
        mip.height.hash(&mut hasher);
        mip.pixels.hash(&mut hasher);
    }
    Some(TextureCacheKey {
        label: label.to_owned(),
        width: mips[0].width,
        height: mips[0].height,
        mip_count: mips.len(),
        pixel_hash: hasher.finish(),
        pixel_prefix: mips[0].pixels.iter().take(16).copied().collect(),
    })
}

fn write_packed_mips(
    buffer: &wgpu::Buffer,
    base_offset: u64,
    mips: &[Rgba8Image],
    layouts: &[PackedMip],
) {
    let last = layouts.last().expect("non-empty mip layout");
    let size = last.offset
        + u64::from(last.padded_row_bytes) * u64::from(mips.last().expect("non-empty mips").height);
    let mut mapped = buffer
        .slice(base_offset..base_offset + size)
        .get_mapped_range_mut()
        .expect("texture staging buffer is mapped");
    mapped.slice(..).fill(0);
    for (mip, layout) in mips.iter().zip(layouts) {
        for row in 0..mip.height as usize {
            let src = row * layout.row_bytes as usize;
            let dst = (layout.offset as usize) + row * layout.padded_row_bytes as usize;
            mapped
                .slice(dst..dst + layout.row_bytes as usize)
                .copy_from_slice(&mip.pixels[src..src + layout.row_bytes as usize]);
        }
    }
}

fn record_texture_copies(
    encoder: &mut wgpu::CommandEncoder,
    buffer: &wgpu::Buffer,
    base_offset: u64,
    texture: &wgpu::Texture,
    mips: &[Rgba8Image],
    layouts: &[PackedMip],
) {
    for (mip_level, (mip, layout)) in mips.iter().zip(layouts).enumerate() {
        encoder.copy_buffer_to_texture(
            wgpu::TexelCopyBufferInfo {
                buffer,
                layout: wgpu::TexelCopyBufferLayout {
                    offset: base_offset + layout.offset,
                    bytes_per_row: Some(layout.padded_row_bytes),
                    rows_per_image: Some(mip.height),
                },
            },
            wgpu::TexelCopyTextureInfo {
                texture,
                mip_level: mip_level as u32,
                origin: wgpu::Origin3d::ZERO,
                aspect: wgpu::TextureAspect::All,
            },
            wgpu::Extent3d {
                width: mip.width,
                height: mip.height,
                depth_or_array_layers: 1,
            },
        );
    }
}

fn resize_nearest(image: &Rgba8Image, width: u32, height: u32) -> Rgba8Image {
    if image.width == width && image.height == height {
        return image.clone();
    }

    let mut pixels = vec![0u8; width as usize * height as usize * 4];
    for y in 0..height as usize {
        let src_y = y * image.height as usize / height as usize;
        for x in 0..width as usize {
            let src_x = x * image.width as usize / width as usize;
            let src = (src_y * image.width as usize + src_x) * 4;
            let dst = (y * width as usize + x) * 4;
            pixels[dst..dst + 4].copy_from_slice(&image.pixels[src..src + 4]);
        }
    }
    Rgba8Image {
        width,
        height,
        pixels,
    }
}

/// Uploads six RGBA8 faces and returns a cube texture view.
///
/// The faces are resized with nearest-neighbor sampling to the maximum width
/// and height found in the input.  The texture has six array layers and one
/// mip level, uses `Rgba8Unorm`, and is suitable for cube sampling.  The
/// implementation immediately submits a copy encoder to `queue`.
///
/// Callers should provide positive, 4-byte RGBA face dimensions and keep the
/// faces allocated until queue submission is complete.
pub fn upload_cubemap(
    device: &wgpu::Device,
    queue: &wgpu::Queue,
    label: &str,
    faces: &[Rgba8Image; 6],
) -> wgpu::TextureView {
    let width = faces.iter().map(|face| face.width).max().unwrap_or(1);
    let height = faces.iter().map(|face| face.height).max().unwrap_or(1);
    let faces: [Rgba8Image; 6] = std::array::from_fn(|i| resize_nearest(&faces[i], width, height));

    let row_bytes = u64::from(width)
        .checked_mul(4)
        .expect("cubemap row size overflow");
    let padded_row_bytes = align_up(row_bytes, wgpu::COPY_BYTES_PER_ROW_ALIGNMENT as u64);
    let face_size = align_up(
        padded_row_bytes * u64::from(height),
        wgpu::COPY_BUFFER_ALIGNMENT,
    );

    let texture = device.create_texture(&wgpu::TextureDescriptor {
        label: Some(label),
        size: wgpu::Extent3d {
            width,
            height,
            depth_or_array_layers: 6,
        },
        mip_level_count: 1,
        sample_count: 1,
        dimension: wgpu::TextureDimension::D2,
        format: wgpu::TextureFormat::Rgba8Unorm,
        usage: wgpu::TextureUsages::TEXTURE_BINDING | wgpu::TextureUsages::COPY_DST,
        view_formats: &[],
    });

    let staging = device.create_buffer(&wgpu::BufferDescriptor {
        label: Some("cubemap staging"),
        size: face_size * 6,
        usage: wgpu::BufferUsages::COPY_SRC,
        mapped_at_creation: true,
    });
    {
        let mut mapped = staging
            .slice(..)
            .get_mapped_range_mut()
            .expect("cubemap staging buffer is mapped");
        mapped.slice(..).fill(0);
        for (face_index, face) in faces.iter().enumerate() {
            let face_offset = face_index as u64 * face_size;
            for row in 0..height as usize {
                let src = row * row_bytes as usize;
                let dst = face_offset as usize + row * padded_row_bytes as usize;
                mapped
                    .slice(dst..dst + row_bytes as usize)
                    .copy_from_slice(&face.pixels[src..src + row_bytes as usize]);
            }
        }
    }
    staging.unmap();

    let mut encoder = device.create_command_encoder(&wgpu::CommandEncoderDescriptor {
        label: Some("cubemap upload"),
    });
    for (face_index, _) in faces.iter().enumerate() {
        encoder.copy_buffer_to_texture(
            wgpu::TexelCopyBufferInfo {
                buffer: &staging,
                layout: wgpu::TexelCopyBufferLayout {
                    offset: face_index as u64 * face_size,
                    bytes_per_row: Some(padded_row_bytes as u32),
                    rows_per_image: Some(height),
                },
            },
            wgpu::TexelCopyTextureInfo {
                texture: &texture,
                mip_level: 0,
                origin: wgpu::Origin3d {
                    x: 0,
                    y: 0,
                    z: face_index as u32,
                },
                aspect: wgpu::TextureAspect::All,
            },
            wgpu::Extent3d {
                width,
                height,
                depth_or_array_layers: 1,
            },
        );
    }
    queue.submit([encoder.finish()]);

    let mut view_descriptor = wgpu::TextureViewDescriptor::default();
    view_descriptor.dimension = Some(wgpu::TextureViewDimension::Cube);
    view_descriptor.base_array_layer = 0;
    view_descriptor.array_layer_count = Some(6);
    texture.create_view(&view_descriptor)
}

struct StagingChunk {
    buffer: wgpu::Buffer,
    used: u64,
    capacity: u64,
}

struct TextureUploadBatch {
    encoder: wgpu::CommandEncoder,
    chunks: Vec<StagingChunk>,
    cache: HashMap<TextureCacheKey, wgpu::TextureView>,
    has_commands: bool,
}

impl TextureUploadBatch {
    fn new(device: &wgpu::Device) -> Self {
        Self {
            encoder: device.create_command_encoder(&wgpu::CommandEncoderDescriptor {
                label: Some("texture upload batch"),
            }),
            chunks: Vec::new(),
            cache: HashMap::new(),
            has_commands: false,
        }
    }

    fn reserve(&mut self, device: &wgpu::Device, needed: u64) -> (usize, u64) {
        if let Some(chunk) = self.chunks.last() {
            let offset = align_up(chunk.used, wgpu::COPY_BUFFER_ALIGNMENT);
            if offset.saturating_add(needed) <= chunk.capacity {
                let index = self.chunks.len() - 1;
                self.chunks[index].used = offset + needed;
                return (index, offset);
            }
        }
        let capacity = needed.max(TEXTURE_STAGING_CHUNK_SIZE);
        let buffer = device.create_buffer(&wgpu::BufferDescriptor {
            label: Some("texture upload staging chunk"),
            size: capacity,
            usage: wgpu::BufferUsages::COPY_SRC,
            mapped_at_creation: true,
        });
        self.chunks.push(StagingChunk {
            buffer,
            used: needed,
            capacity,
        });
        (self.chunks.len() - 1, 0)
    }
}

thread_local! {
    static TEXTURE_UPLOAD_BATCH: RefCell<Option<TextureUploadBatch>> = const { RefCell::new(None) };
}

fn create_texture(device: &wgpu::Device, label: &str, mips: &[Rgba8Image]) -> wgpu::Texture {
    device.create_texture(&wgpu::TextureDescriptor {
        label: Some(label),
        size: wgpu::Extent3d {
            width: mips[0].width,
            height: mips[0].height,
            depth_or_array_layers: 1,
        },
        mip_level_count: mips.len() as u32,
        sample_count: 1,
        dimension: wgpu::TextureDimension::D2,
        format: wgpu::TextureFormat::Rgba8Unorm,
        usage: wgpu::TextureUsages::TEXTURE_BINDING | wgpu::TextureUsages::COPY_DST,
        view_formats: &[],
    })
}

/// Uploads a mip chain and returns a 2-D texture view.
///
/// The mip chain must be non-empty, contain positive dimensions, and have
/// exactly `width * height * 4` RGBA bytes for every mip.  Violations currently
/// panic in the packed-layout validation.  Mips are copied from a tightly
/// padded staging buffer into an `Rgba8Unorm` texture with `TEXTURE_BINDING`
/// and `COPY_DST` usage.
///
/// When called inside [`with_texture_upload_batch`], ordinary labeled textures
/// are cached and deferred until the batch guard is dropped.  Otherwise this
/// function creates and submits a standalone staging encoder immediately.
pub fn upload_texture(
    device: &wgpu::Device,
    queue: &wgpu::Queue,
    label: &str,
    mips: &[qf_content::image::Rgba8Image],
) -> wgpu::TextureView {
    let (layouts, packed_size) = packed_mip_layout(mips);
    let cache_key = texture_cache_key(label, mips);
    if let Some(view) = TEXTURE_UPLOAD_BATCH.with(|slot| {
        let mut slot = slot.borrow_mut();
        let Some(batch) = slot.as_mut() else {
            return None;
        };
        if let Some(key) = &cache_key
            && let Some(view) = batch.cache.get(key)
        {
            return Some(view.clone());
        }

        let texture = create_texture(device, label, mips);
        let (chunk_index, base_offset) = batch.reserve(device, packed_size);
        write_packed_mips(
            &batch.chunks[chunk_index].buffer,
            base_offset,
            mips,
            &layouts,
        );
        record_texture_copies(
            &mut batch.encoder,
            &batch.chunks[chunk_index].buffer,
            base_offset,
            &texture,
            mips,
            &layouts,
        );
        batch.has_commands = true;
        let view = texture.create_view(&Default::default());
        if let Some(key) = cache_key.clone() {
            batch.cache.insert(key, view.clone());
        }
        Some(view)
    }) {
        return view;
    }

    let texture = create_texture(device, label, mips);
    let staging = device.create_buffer(&wgpu::BufferDescriptor {
        label: Some("texture upload staging"),
        size: packed_size,
        usage: wgpu::BufferUsages::COPY_SRC,
        mapped_at_creation: true,
    });
    write_packed_mips(&staging, 0, mips, &layouts);
    staging.unmap();
    let mut encoder = device.create_command_encoder(&wgpu::CommandEncoderDescriptor {
        label: Some("standalone texture upload"),
    });
    record_texture_copies(&mut encoder, &staging, 0, &texture, mips, &layouts);
    queue.submit([encoder.finish()]);
    texture.create_view(&Default::default())
}

struct TextureUploadBatchGuard<'a> {
    queue: &'a wgpu::Queue,
}

impl Drop for TextureUploadBatchGuard<'_> {
    fn drop(&mut self) {
        let batch = TEXTURE_UPLOAD_BATCH.with(|slot| slot.borrow_mut().take());
        let Some(batch) = batch else {
            return;
        };
        if std::thread::panicking() {
            for chunk in &batch.chunks {
                chunk.buffer.unmap();
            }
            return;
        }

        profiling::scope!("render::texture_upload_submit");
        for chunk in &batch.chunks {
            chunk.buffer.unmap();
        }
        if batch.has_commands {
            self.queue.submit([batch.encoder.finish()]);
        }
    }
}

/// Executes `f` while batching 2-D texture copies on the current thread.
///
/// The batch is thread-local and is submitted from a drop guard after `f`
/// returns.  The guard also unmaps all staging chunks.  Nested calls assert,
/// and if `f` panics the guard unmaps chunks without submitting the batch.
/// Calls to [`crate::upload::upload_texture`] made while the batch is active
/// record their staging writes and copy commands in this thread-local batch.
///
/// # Panics
///
/// Panics if a texture upload batch is already active on this thread.
pub fn with_texture_upload_batch<R>(
    device: &wgpu::Device,
    queue: &wgpu::Queue,
    f: impl FnOnce() -> R,
) -> R {
    TEXTURE_UPLOAD_BATCH.with(|slot| {
        let mut slot = slot.borrow_mut();
        assert!(slot.is_none(), "texture upload batches cannot be nested");
        *slot = Some(TextureUploadBatch::new(device));
    });
    let guard = TextureUploadBatchGuard { queue };
    let result = f();
    drop(guard);
    result
}

/// Returns the preferred `wgpu` backend set for this process and platform.
///
/// `WGPU_BACKEND` takes precedence and is parsed through `wgpu`'s environment
/// support; an invalid value falls back to all backends.  With no override,
/// Windows prefers Vulkan and other platforms prefer `PRIMARY`.
pub fn preferred_backends() -> wgpu::Backends {
    if std::env::var_os("WGPU_BACKEND").is_some() {
        return wgpu::Backends::from_env().unwrap_or(wgpu::Backends::all());
    }
    if cfg!(target_os = "windows") {
        wgpu::Backends::VULKAN
    } else {
        wgpu::Backends::PRIMARY
    }
}

/// Returns backend sets to try, in preference order.
///
/// If `WGPU_BACKEND` is set, this returns only
/// [`crate::upload::preferred_backends`].  Otherwise it
/// first returns the platform/preference set and then falls back to all
/// backends.
pub fn backend_attempts() -> Vec<wgpu::Backends> {
    if std::env::var_os("WGPU_BACKEND").is_some() {
        return vec![preferred_backends()];
    }
    vec![preferred_backends(), wgpu::Backends::all()]
}

/// Creates a staging belt using [`crate::upload::STAGING_CHUNK_SIZE`].
///
/// The returned belt owns a copy of `device` internally and allocates chunks
/// on demand.  It must be recycled with the same encoder/submission pattern
/// used by `wgpu::util::StagingBelt`.
pub fn create_staging_belt(device: &wgpu::Device) -> StagingBelt {
    StagingBelt::new(device.clone(), STAGING_CHUNK_SIZE)
}

/// Copies `data` into a GPU buffer through `belt` and appends a copy command.
///
/// An empty `data` slice is a no-op.  Non-empty data is padded through the
/// next [`wgpu::COPY_BUFFER_ALIGNMENT`] boundary, copied into the mapping,
/// zero-filled after the real bytes, and uploaded at `offset` in `target`.
/// `offset` and target size remain caller responsibilities.
pub fn write_buffer(
    belt: &mut StagingBelt,
    encoder: &mut wgpu::CommandEncoder,
    target: &wgpu::Buffer,
    offset: u64,
    data: &[u8],
) {
    if data.is_empty() {
        return;
    }

    let size = data
        .len()
        .next_multiple_of(wgpu::COPY_BUFFER_ALIGNMENT as usize);
    let mut mapped = belt.write_buffer(
        encoder,
        target,
        offset,
        wgpu::BufferSize::new(size as u64).expect("non-empty upload"),
    );
    mapped.slice(..data.len()).copy_from_slice(data);
    mapped.slice(data.len()..).fill(0);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn packs_rows_to_copy_alignment() {
        for (width, height, expected) in [(1, 1, 256), (3, 3, 256), (64, 64, 256), (100, 50, 512)] {
            let mip = Rgba8Image {
                width,
                height,
                pixels: vec![0; width as usize * height as usize * 4],
            };
            let (layout, total) = packed_mip_layout(&[mip]);
            assert_eq!(layout[0].row_bytes, u64::from(width) * 4);
            assert_eq!(layout[0].padded_row_bytes, expected);
            assert_eq!(layout[0].offset % wgpu::COPY_BUFFER_ALIGNMENT, 0);
            assert_eq!(
                layout[0].padded_row_bytes % wgpu::COPY_BYTES_PER_ROW_ALIGNMENT,
                0
            );
            assert_eq!(total, u64::from(expected) * u64::from(height));
        }
    }

    #[test]
    fn aligns_each_mip_in_packed_buffer() {
        let dimensions = [(100, 50), (50, 25), (25, 13), (1, 1)];
        let mips: Vec<_> = dimensions
            .into_iter()
            .map(|(width, height)| Rgba8Image {
                width,
                height,
                pixels: vec![1; width as usize * height as usize * 4],
            })
            .collect();
        let (layouts, total) = packed_mip_layout(&mips);
        for (index, layout) in layouts.iter().enumerate() {
            assert_eq!(layout.offset % wgpu::COPY_BUFFER_ALIGNMENT, 0);
            assert_eq!(
                layout.padded_row_bytes % wgpu::COPY_BYTES_PER_ROW_ALIGNMENT,
                0
            );
            if index > 0 {
                let previous = layouts[index - 1];
                let previous_end = previous.offset
                    + u64::from(previous.padded_row_bytes) * u64::from(mips[index - 1].height);
                assert!(layout.offset >= previous_end);
            }
        }
        assert!(total > layouts.last().unwrap().offset);
    }

    fn test_device() -> Option<(wgpu::Device, wgpu::Queue)> {
        for backends in backend_attempts() {
            let mut descriptor = wgpu::InstanceDescriptor::new_without_display_handle();
            descriptor.backends = backends;
            let instance = wgpu::Instance::new(descriptor);
            if let Ok(adapter) = pollster::block_on(
                instance.request_adapter(&wgpu::RequestAdapterOptions::default()),
            ) && let Ok(device) =
                pollster::block_on(adapter.request_device(&wgpu::DeviceDescriptor::default()))
            {
                return Some(device);
            }
        }
        None
    }

    #[test]
    fn uploads_texture_standalone_and_in_batch() {
        let Some((device, queue)) = test_device() else {
            eprintln!("skipped: no wgpu adapter available");
            return;
        };
        let mips = Rgba8Image {
            width: 3,
            height: 3,
            pixels: (0..3 * 3).flat_map(|i| [i as u8, 20, 40, 255]).collect(),
        }
        .mip_chain();
        let _standalone = upload_texture(&device, &queue, "standalone test", &mips);
        with_texture_upload_batch(&device, &queue, || {
            let _first = upload_texture(&device, &queue, "batched test", &mips);
            let _cached = upload_texture(&device, &queue, "batched test", &mips);
            let _other = upload_texture(&device, &queue, "other batched test", &mips);
        });
        device.poll(wgpu::PollType::wait_indefinitely()).unwrap();
    }
}
