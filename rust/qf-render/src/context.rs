//! Shared ownership of the `wgpu` device and the resources used for uploads.
//!
//! A context is created either for a native window surface or for a device
//! with no presentation target.  Both constructors try the backend preferences
//! in [`crate::upload::backend_attempts`] and return an error if no suitable
//! adapter or device can be selected.

use crate::upload;

/// A live `wgpu` device/queue pair and the staging state shared by renderers.
///
/// The queue and device are paired with the adapter used during construction.
/// The staging belt belongs to this context and should be used with the encoder
/// and submission lifecycle followed by the renderer.  `supported_features`
/// records the adapter's advertised feature set; it is not a promise that every
/// optional renderer can allocate resources.
pub struct GpuContext {
    /// Device used to create textures, buffers, pipelines, encoders, and passes.
    pub device: wgpu::Device,
    /// Queue used to submit encoders and upload CPU-side data.
    pub queue: wgpu::Queue,
    /// Reusable staging belt for incremental buffer uploads.
    pub uploads: wgpu::util::StagingBelt,
    /// Features supported by the selected adapter.
    pub supported_features: wgpu::Features,
}

impl GpuContext {
    /// Requests a GPU context that has no compatible presentation surface.
    ///
    /// Adapter selection is retried across [`crate::upload::backend_attempts`].
    /// In a build with the `profile` feature, this also requests the
    /// [`wgpu::Features::TIMESTAMP_QUERY`] feature when the adapter advertises
    /// it.  Without the feature, timestamp profiling remains unavailable.
    ///
    /// # Errors
    ///
    /// Returns an error when no adapter can be found or the selected adapter
    /// cannot create a device and queue.
    pub fn new_headless() -> Result<Self, Box<dyn std::error::Error>> {
        let mut last_error = String::new();
        for backends in upload::backend_attempts() {
            let mut descriptor = wgpu::InstanceDescriptor::new_without_display_handle();
            descriptor.backends = backends;
            let instance = wgpu::Instance::new(descriptor);
            match pollster::block_on(
                instance.request_adapter(&wgpu::RequestAdapterOptions::default()),
            ) {
                Ok(adapter) => return Self::from_adapter(adapter),
                Err(error) => last_error = error.to_string(),
            }
        }
        Err(format!("no wgpu adapter available (last backend error: {last_error})").into())
    }

    /// Creates a GPU context and `wgpu` surface for `target`.
    ///
    /// `target` is cloned while trying backends and must convert into a
    /// `'static` [`wgpu::SurfaceTarget`].  A surface is created first so that
    /// only adapters compatible with presentation are considered.  The returned
    /// adapter is the one that was used to create the device.
    ///
    /// # Errors
    ///
    /// Returns an error if the target cannot be converted or no compatible
    /// adapter/device can be selected.  The final error includes the last
    /// backend-selection error text.
    pub fn new_with_surface<T>(
        target: T,
    ) -> Result<(Self, wgpu::Surface<'static>, wgpu::Adapter), Box<dyn std::error::Error>>
    where
        T: Into<wgpu::SurfaceTarget<'static>> + Clone,
    {
        let mut last_error = String::new();
        for backends in upload::backend_attempts() {
            let mut descriptor = wgpu::InstanceDescriptor::new_without_display_handle();
            descriptor.backends = backends;
            let instance = wgpu::Instance::new(descriptor);
            let surface = match instance.create_surface(target.clone()) {
                Ok(surface) => surface,
                Err(error) => {
                    last_error = error.to_string();
                    continue;
                }
            };
            match pollster::block_on(instance.request_adapter(&wgpu::RequestAdapterOptions {
                compatible_surface: Some(&surface),
                ..Default::default()
            })) {
                Ok(adapter) => {
                    let context = Self::from_adapter(adapter.clone())?;
                    return Ok((context, surface, adapter));
                }
                Err(error) => last_error = error.to_string(),
            }
        }
        Err(format!("no compatible wgpu adapter (last backend error: {last_error})").into())
    }

    fn from_adapter(adapter: wgpu::Adapter) -> Result<Self, Box<dyn std::error::Error>> {
        let supported_features = adapter.features();
        let required_features = if cfg!(feature = "profile") {
            supported_features & wgpu::Features::TIMESTAMP_QUERY
        } else {
            wgpu::Features::empty()
        };
        let (device, queue) =
            pollster::block_on(adapter.request_device(&wgpu::DeviceDescriptor {
                required_features,
                ..Default::default()
            }))?;
        let uploads = upload::create_staging_belt(&device);
        Ok(Self {
            device,
            queue,
            uploads,
            supported_features,
        })
    }
}
