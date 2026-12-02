use qf_math::{Bounds, Vec3};

use qf_content::bsp::{ModelPose, Trace, TracePlane};

use super::CONTENT_SOLID;

/// Collision and inline-brush-model queries used by map entities and movers.
///
/// Implementations supply BSP or test-world behavior for model-local bounds,
/// absolute box overlap and transformed or untransformed traces. The default
/// [`Self::trace_model`] implementation sweeps an axis-aligned model bounding
/// box and ignores rotation. A renderer or stateful asset manager is not needed.
pub trait BrushModels {
    /// Local bounds of inline model `index` (`*index` in entity strings).
    fn model_bounds(&self, index: usize) -> Option<(Vec3, Vec3)>;
    /// Whether an absolute box touches the model translated by `origin`.
    fn box_touches_model(&self, index: usize, origin: Vec3, mins: Vec3, maxs: Vec3) -> bool;
    /// `CM_TransformedBoxTrace` against inline model `index` at `pose`, for a
    /// `(start, end, mins, maxs)` sweep. `None` when the model cannot be hit.
    ///
    /// The default sweeps against the model's bounding box, ignoring rotation.
    fn trace_model(
        &self,
        index: usize,
        pose: &ModelPose,
        sweep: (Vec3, Vec3, Vec3, Vec3),
        _mask: u32,
    ) -> Option<Trace> {
        let (bmins, bmaxs) = self.model_bounds(index)?;
        let (start, end, mins, maxs) = sweep;
        let origin = pose.origin;
        Some(sweep_box(
            bmins + origin - maxs,
            bmaxs + origin - mins,
            start,
            end,
        ))
    }
}

/// Ray against the open box `lo..hi`, with the legacy 1/32 unit clip epsilon.
pub(super) fn sweep_box(lo: Vec3, hi: Vec3, start: Vec3, end: Vec3) -> Trace {
    const EPSILON: f32 = 1.0 / 32.0;
    let miss = Trace {
        fraction: 1.0,
        end_position: end,
        plane: None,
        contents: 0,
        surface_flags: 0,
        shader: None,
        start_solid: false,
        all_solid: false,
    };
    let bounds = Bounds::new(lo, hi);
    if bounds.contains_open(start) {
        return Trace {
            fraction: 0.0,
            end_position: start,
            contents: CONTENT_SOLID,
            start_solid: true,
            all_solid: bounds.contains_open(end),
            ..miss
        };
    }
    let (mut enter, mut leave) = (f32::NEG_INFINITY, f32::INFINITY);
    let mut normal = Vec3::ZERO;
    for axis in 0..3 {
        let delta = end[axis] - start[axis];
        if delta == 0.0 {
            if start[axis] <= lo[axis] || start[axis] >= hi[axis] {
                return miss;
            }
            continue;
        }
        let (near, far, sign) = if delta > 0.0 {
            (lo[axis], hi[axis], -1.0)
        } else {
            (hi[axis], lo[axis], 1.0)
        };
        let t_near = (near - start[axis]) / delta;
        let t_far = (far - start[axis]) / delta;
        if t_near > enter {
            enter = t_near;
            normal = Vec3::ZERO;
            normal[axis] = sign;
        }
        leave = leave.min(t_far);
    }
    if enter >= leave || !(0.0..1.0).contains(&enter) {
        return miss;
    }
    let length = (end - start).length();
    let fraction = (enter - EPSILON / length.max(EPSILON)).max(0.0);
    Trace {
        fraction,
        end_position: start.lerp(end, fraction),
        plane: Some(TracePlane { normal, dist: 0.0 }),
        contents: CONTENT_SOLID,
        ..miss
    }
}

impl BrushModels for qf_content::bsp::Bsp {
    fn model_bounds(&self, index: usize) -> Option<(Vec3, Vec3)> {
        self.models
            .get(index)
            .map(|model| (Vec3::from_array(model.mins), Vec3::from_array(model.maxs)))
    }

    fn box_touches_model(&self, index: usize, origin: Vec3, mins: Vec3, maxs: Vec3) -> bool {
        // MASK_ALL: trigger brushes carry no solid contents.
        self.box_touches_model(
            index,
            origin.to_array(),
            mins.to_array(),
            maxs.to_array(),
            u32::MAX,
        )
        .unwrap_or(false)
    }

    fn trace_model(
        &self,
        index: usize,
        pose: &ModelPose,
        sweep: (Vec3, Vec3, Vec3, Vec3),
        mask: u32,
    ) -> Option<Trace> {
        let (start, end, mins, maxs) = sweep;
        self.trace_model(
            index,
            pose,
            (
                start.to_array(),
                end.to_array(),
                mins.to_array(),
                maxs.to_array(),
            ),
            mask,
        )
        .ok()
    }
}
