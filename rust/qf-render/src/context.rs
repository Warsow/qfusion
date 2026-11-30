use crate::upload;

pub struct GpuContext {
    pub device: wgpu::Device,
    pub queue: wgpu::Queue,
    pub uploads: wgpu::util::StagingBelt,
    pub supported_features: wgpu::Features,
}

impl GpuContext {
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
