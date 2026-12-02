//! Camera and world-rendering primitives.
//!
//! Positions in this module use the engine's right-handed, Z-up world
//! coordinate system.  [`crate::camera::CameraView::view_angles`] is an array in
//! `(pitch, yaw, roll)` order, with pitch and yaw in degrees and positive
//! pitch looking up.  [`crate::camera::view_projection`] converts a horizontal field of view
//! and the viewport aspect ratio into a right-handed, reversed-Z perspective
//! matrix with a near plane of `1.0` and a far plane of `16_384.0`.
//!
//! The depth helpers pair with the reversed-Z convention: depth values are
//! cleared to `0.0`, and [`crate::camera::DEPTH_FORMAT`] is a 32-bit floating-point depth
//! attachment.  [`crate::camera::begin_world_pass`] clears the world color and depth and
//! starts the common opaque/transparent world pass.

use qf_math::{Mat4, Vec3, ViewAngles, fov_y_from_x};
use qf_sim::movement::pmove::ZOOM_TIME;

/// Default horizontal field of view, in degrees.
pub const DEFAULT_FOV_X: f32 = 100.0;
/// Horizontal field of view used at the end of the zoom transition.
pub const ZOOM_FOV_X: f32 = 30.0;
/// Texture format used for all crate-created depth attachments.
pub const DEPTH_FORMAT: wgpu::TextureFormat = wgpu::TextureFormat::Depth32Float;

/// Complete camera inputs needed to derive a world-view-projection matrix.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct CameraView {
    /// Camera position in right-handed, Z-up world coordinates.
    pub eye: [f32; 3],
    /// Euler view angles in `(pitch, yaw, roll)` degree order.
    pub view_angles: [f32; 3],
    /// Render-target aspect ratio, normally `width / height`.
    pub aspect: f32,
    /// Horizontal field of view in degrees before zoom interpolation.
    pub fov_x: f32,
    /// Current zoom progress in the engine's `0..=ZOOM_TIME` range.
    pub zoom_time: i32,
}

impl CameraView {
    /// Returns the horizontal field of view after applying the zoom transition.
    ///
    /// `zoom_time` is clamped to `0..=qf_sim::movement::pmove::ZOOM_TIME`.
    /// A value of zero returns `fov_x`; the upper bound returns [`ZOOM_FOV_X`].
    ///
    /// # Example
    /// ```
    /// use qf_render::camera::CameraView;
    ///
    /// let camera = CameraView {
    ///     eye: [0.0, 0.0, 0.0],
    ///     view_angles: [0.0, 90.0, 0.0],
    ///     aspect: 16.0 / 9.0,
    ///     fov_x: 100.0,
    ///     zoom_time: 0,
    /// };
    /// assert_eq!(camera.effective_fov_x(), 100.0);
    /// ```
    pub fn effective_fov_x(self) -> f32 {
        zoomed_fov(self.fov_x, self.zoom_time)
    }

    /// Builds this camera's reversed-Z view-projection matrix.
    ///
    /// The returned matrix is suitable for world-space model, BSP, effect, and
    /// frustum calculations.  It uses `Vec3::Z` as the view up direction and
    /// the effective zoomed field of view.
    pub fn view_projection(self) -> Mat4 {
        view_projection(
            self.eye,
            self.view_angles,
            self.aspect,
            self.effective_fov_x(),
        )
    }
}

/// 64-bit set of visibility or scene bits.
///
/// Bit indices outside `0..64` are not present.  [`crate::camera::VisibilityMask::NONE`] is
/// the empty set and [`crate::camera::VisibilityMask::ALL`] contains every representable bit.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct VisibilityMask(
    /// The raw 64-bit mask.  Bit `n` corresponds to `1_u64 << n`.
    pub u64,
);

impl VisibilityMask {
    /// Mask with no bits set.
    pub const NONE: Self = Self(0);
    /// Mask with all 64 bits set.
    pub const ALL: Self = Self(u64::MAX);

    /// Returns whether `bit` is in range and set in this mask.
    ///
    /// This method is `const` and never treats an out-of-range index as set.
    pub const fn contains(self, bit: u32) -> bool {
        bit < 64 && self.0 & (1_u64 << bit) != 0
    }
}

/// Six-plane view frustum extracted from a view-projection matrix.
///
/// The planes are normalized by the private plane helper internally.  A finite,
/// non-degenerate matrix is required for meaningful culling; the returned
/// frustum contains no publicly mutable plane data.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Frustum {
    planes: [[f32; 4]; 6],
}

impl Frustum {
    /// Extracts and normalizes the six clipping planes of `mvp`.
    ///
    /// The matrix is assumed to use the same reversed-Z convention as
    /// [`crate::camera::view_projection`].  This function does not validate matrix finiteness
    /// or degenerate scaling.
    ///
    /// # Example
    /// ```
    /// use qf_render::camera::{CameraView, Frustum};
    ///
    /// let camera = CameraView {
    ///     eye: [0.0, 0.0, 0.0],
    ///     view_angles: [0.0, 0.0, 0.0],
    ///     aspect: 1.0,
    ///     fov_x: 90.0,
    ///     zoom_time: 0,
    /// };
    /// let frustum = Frustum::from_view_projection(camera.view_projection());
    /// assert!(frustum.intersects_bounds(
    ///     [99.0, -1.0, -1.0].into(),
    ///     [101.0, 1.0, 1.0].into(),
    /// ));
    /// ```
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

    /// Conservatively tests whether an axis-aligned world-space box may be in
    /// the frustum.
    ///
    /// `mins` and `maxs` are opposite corners of a box.  The test uses each
    /// box's sphere-like plane radius and therefore can report a false positive
    /// near a plane, but should not report a false negative for a valid finite
    /// box.  Reversed-Z clipping is accounted for by
    /// [`crate::camera::Frustum::from_view_projection`].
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

/// Normalizes a homogeneous plane while preserving a zero vector unchanged.
fn normalize_plane(plane: [f32; 4]) -> [f32; 4] {
    let length = (plane[0] * plane[0] + plane[1] * plane[1] + plane[2] * plane[2]).sqrt();
    if length > 0.0 {
        plane.map(|value| value / length)
    } else {
        plane
    }
}

/// Interpolates horizontal field of view while entering or leaving aim zoom.
///
/// `zoom_time` is clamped to the simulation's zoom interval.  At zero the
/// result is exactly `fov_x`; at `ZOOM_TIME` it is [`crate::camera::ZOOM_FOV_X`].
///
/// # Example
/// ```
/// use qf_render::camera::{DEFAULT_FOV_X, ZOOM_FOV_X, zoomed_fov};
///
/// assert_eq!(zoomed_fov(DEFAULT_FOV_X, 0), DEFAULT_FOV_X);
/// assert_eq!(zoomed_fov(DEFAULT_FOV_X, i32::MAX), ZOOM_FOV_X);
/// ```
pub fn zoomed_fov(fov_x: f32, zoom_time: i32) -> f32 {
    let amount = zoom_time.clamp(0, ZOOM_TIME) as f32 / ZOOM_TIME as f32;
    fov_x + (ZOOM_FOV_X - fov_x) * amount
}

/// Builds a reversed-Z view-projection matrix from camera primitives.
///
/// `eye` and `view_angles` use world coordinates and `(pitch, yaw, roll)` degree
/// order.  `aspect` is `width / height`, `fov_x` is horizontal degrees, and the
/// result uses a near plane of `1.0` and far plane of `16_384.0`.
pub fn view_projection(eye: [f32; 3], view_angles: [f32; 3], aspect: f32, fov_x: f32) -> Mat4 {
    let fov_y = fov_y_from_x(fov_x, aspect);
    let eye = Vec3::from_array(eye);
    let forward = ViewAngles::from_array(view_angles).forward();
    let view = Mat4::look_at_rh(eye, eye + forward, Vec3::Z);
    let projection = Mat4::perspective_rh_reversed_z(fov_y, aspect, 1.0, 16_384.0);
    projection * view
}

/// Creates a one-sample 32-bit floating-point depth texture view.
///
/// The texture has exactly the requested 2-D dimensions, mip level one,
/// array length one, and is allocated with [`crate::camera::DEPTH_FORMAT`] for
/// render attachments.  Renderers clear it to `0.0` because the matrices use
/// reversed-Z depth.
///
/// `width` and `height` should both be at least one.  Callers resize and
/// recreate this view whenever the target surface or offscreen target changes.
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

/// Begins the common world pass and optionally attaches GPU timestamp writes.
///
/// The pass labels itself `"BSP world"`, clears the color target to the dark
/// blue-gray clear value `(0.05, 0.06, 0.09, 1.0)`, clears reversed-Z depth to
/// `0.0`, and discards depth storage at pass end.  `timestamp_writes` may add
/// beginning/end queries; callers provide a profiler slot or `None`.
///
/// The returned pass borrows `encoder` and lasts until it is dropped.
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

/// Begins the common world pass without GPU timestamp writes.
///
/// This is equivalent to
/// [`crate::camera::begin_world_pass_with_timestamps`] with `timestamp_writes`
/// set to `None`.  The pass clears color/depth and is suitable for callers that
/// do not use the optional profiling feature.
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
