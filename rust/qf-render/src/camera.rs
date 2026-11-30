use qf_math::{Mat4, Vec3, ViewAngles, fov_y_from_x};
use qf_sim::movement::pmove::ZOOM_TIME;

pub const DEFAULT_FOV_X: f32 = 100.0;
pub const ZOOM_FOV_X: f32 = 30.0;
pub const DEPTH_FORMAT: wgpu::TextureFormat = wgpu::TextureFormat::Depth32Float;

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct CameraView {
    pub eye: [f32; 3],
    pub view_angles: [f32; 3],
    pub aspect: f32,
    pub fov_x: f32,
    pub zoom_time: i32,
}

impl CameraView {
    pub fn effective_fov_x(self) -> f32 {
        zoomed_fov(self.fov_x, self.zoom_time)
    }

    pub fn view_projection(self) -> Mat4 {
        view_projection(
            self.eye,
            self.view_angles,
            self.aspect,
            self.effective_fov_x(),
        )
    }
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct VisibilityMask(pub u64);

impl VisibilityMask {
    pub const NONE: Self = Self(0);
    pub const ALL: Self = Self(u64::MAX);

    pub const fn contains(self, bit: u32) -> bool {
        bit < 64 && self.0 & (1_u64 << bit) != 0
    }
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Frustum {
    planes: [[f32; 4]; 6],
}

impl Frustum {
    pub fn from_view_projection(mvp: Mat4) -> Self {
        let row = |index| {
            [
                mvp.0[0][index],
                mvp.0[1][index],
                mvp.0[2][index],
                mvp.0[3][index],
            ]
        };
        let r0 = row(0);
        let r1 = row(1);
        let r2 = row(2);
        let r3 = row(3);
        let combine = |a: [f32; 4], b: [f32; 4], sign: f32| {
            normalize_plane(std::array::from_fn(|i| a[i] + b[i] * sign))
        };
        Self {
            planes: [
                combine(r3, r0, 1.0),
                combine(r3, r0, -1.0),
                combine(r3, r1, 1.0),
                combine(r3, r1, -1.0),
                normalize_plane(r2),
                combine(r3, r2, -1.0),
            ],
        }
    }

    pub fn intersects_bounds(self, mins: Vec3, maxs: Vec3) -> bool {
        let center = (mins + maxs) * 0.5;
        let extents = (maxs - mins) * 0.5;
        self.planes.iter().all(|plane| {
            let normal = Vec3::new(plane[0], plane[1], plane[2]);
            let radius = extents.x * normal.x.abs()
                + extents.y * normal.y.abs()
                + extents.z * normal.z.abs();
            normal.dot(center) + plane[3] + radius >= 0.0
        })
    }
}

fn normalize_plane(plane: [f32; 4]) -> [f32; 4] {
    let length = (plane[0] * plane[0] + plane[1] * plane[1] + plane[2] * plane[2]).sqrt();
    if length > 0.0 {
        plane.map(|value| value / length)
    } else {
        plane
    }
}

pub fn zoomed_fov(fov_x: f32, zoom_time: i32) -> f32 {
    let amount = zoom_time.clamp(0, ZOOM_TIME) as f32 / ZOOM_TIME as f32;
    fov_x + (ZOOM_FOV_X - fov_x) * amount
}

pub fn view_projection(eye: [f32; 3], view_angles: [f32; 3], aspect: f32, fov_x: f32) -> Mat4 {
    let fov_y = fov_y_from_x(fov_x, aspect);
    let eye = Vec3::from_array(eye);
    let forward = ViewAngles::from_array(view_angles).forward();
    let view = Mat4::look_at_rh(eye, eye + forward, Vec3::Z);
    let projection = Mat4::perspective_rh_reversed_z(fov_y, aspect, 1.0, 16_384.0);
    projection * view
}

pub fn create_depth_view(device: &wgpu::Device, width: u32, height: u32) -> wgpu::TextureView {
    device
        .create_texture(&wgpu::TextureDescriptor {
            label: Some("depth"),
            size: wgpu::Extent3d {
                width,
                height,
                depth_or_array_layers: 1,
            },
            mip_level_count: 1,
            sample_count: 1,
            dimension: wgpu::TextureDimension::D2,
            format: DEPTH_FORMAT,
            usage: wgpu::TextureUsages::RENDER_ATTACHMENT,
            view_formats: &[],
        })
        .create_view(&Default::default())
}

pub fn begin_world_pass_with_timestamps<'a>(
    encoder: &'a mut wgpu::CommandEncoder,
    color: &wgpu::TextureView,
    depth: &wgpu::TextureView,
    timestamp_writes: Option<wgpu::RenderPassTimestampWrites<'_>>,
) -> wgpu::RenderPass<'a> {
    encoder.begin_render_pass(&wgpu::RenderPassDescriptor {
        label: Some("BSP world"),
        color_attachments: &[Some(wgpu::RenderPassColorAttachment {
            view: color,
            depth_slice: None,
            resolve_target: None,
            ops: wgpu::Operations {
                load: wgpu::LoadOp::Clear(wgpu::Color {
                    r: 0.05,
                    g: 0.06,
                    b: 0.09,
                    a: 1.0,
                }),
                store: wgpu::StoreOp::Store,
            },
        })],
        depth_stencil_attachment: Some(wgpu::RenderPassDepthStencilAttachment {
            view: depth,
            depth_ops: Some(wgpu::Operations {
                load: wgpu::LoadOp::Clear(0.0),
                store: wgpu::StoreOp::Discard,
            }),
            stencil_ops: None,
        }),
        timestamp_writes,
        occlusion_query_set: None,
        multiview_mask: None,
    })
}

pub fn begin_world_pass<'a>(
    encoder: &'a mut wgpu::CommandEncoder,
    color: &wgpu::TextureView,
    depth: &wgpu::TextureView,
) -> wgpu::RenderPass<'a> {
    begin_world_pass_with_timestamps(encoder, color, depth, None)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn zoom_fov_matches_legacy_transition() {
        assert_eq!(zoomed_fov(DEFAULT_FOV_X, 0), DEFAULT_FOV_X);
        assert_eq!(
            zoomed_fov(DEFAULT_FOV_X, ZOOM_TIME / 2),
            (DEFAULT_FOV_X + ZOOM_FOV_X) * 0.5
        );
        assert_eq!(zoomed_fov(DEFAULT_FOV_X, ZOOM_TIME), ZOOM_FOV_X);
    }

    #[test]
    fn frustum_accepts_in_front_and_rejects_behind_camera() {
        let camera = CameraView {
            eye: [0.0, 0.0, 0.0],
            view_angles: [0.0, 0.0, 0.0],
            aspect: 1.0,
            fov_x: 90.0,
            zoom_time: 0,
        };
        let frustum = Frustum::from_view_projection(camera.view_projection());
        assert!(frustum.intersects_bounds(Vec3::new(99.0, -1.0, -1.0), Vec3::new(101.0, 1.0, 1.0)));
        assert!(
            !frustum.intersects_bounds(Vec3::new(-101.0, -1.0, -1.0), Vec3::new(-99.0, 1.0, 1.0))
        );
    }
}
