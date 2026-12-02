use qf_math::Vec3;

use super::{Bsp, ModelPose, Trace, TraceError};

impl Bsp {
    /// Tests whether a box at a world-space origin overlaps an inline model.
    ///
    /// `mins` and `maxs` are relative to `origin`, so callers describe the box
    /// without constructing a separate sweep end point.  The call mirrors a
    /// zero-length [`crate::bsp::Bsp::trace_model`] and counts touching plane geometry as
    /// overlap.  It returns `false` for model 0 (the world), an unknown model,
    /// or a zero/unused content mask.
    ///
    /// All origin and bound components must be finite, and each axis must satisfy
    /// `mins[axis] <= maxs[axis]`.
    ///
    /// # Errors
    ///
    /// Returns [`crate::bsp::TraceError::NonFiniteInput`] for NaN or infinite coordinates,
    /// or [`crate::bsp::TraceError::InvertedBounds`] when a bound has `mins > maxs`.
    pub fn box_touches_model(
        &self,
        model: usize,
        origin: [f32; 3],
        mins: [f32; 3],
        maxs: [f32; 3],
        contents_mask: u32,
    ) -> Result<bool, TraceError> {
        #[cfg(feature = "profile-collision")]
        profiling::scope!("Bsp::box_touches_model");
        if origin
            .iter()
            .chain(mins.iter())
            .chain(maxs.iter())
            .any(|x| !x.is_finite())
        {
            return Err(TraceError::NonFiniteInput);
        }
        if (0..3).any(|axis| mins[axis] > maxs[axis]) {
            return Err(TraceError::InvertedBounds);
        }
        let trace = self.trace_model(
            model,
            &ModelPose::translated(Vec3::from_array(origin)),
            ([0.0; 3], [0.0; 3], mins, maxs),
            contents_mask,
        );
        Ok(trace.is_ok_and(|t| t.start_solid))
    }

    /// Sweeps a box through an inline brush model placed at `pose`
    /// (`CM_TransformedBoxTrace`).
    ///
    /// The end points are moved into the model's frame, so the box itself is
    /// never rotated; the hit plane normal is rotated back to world space.
    /// Brushes and solid patch faces of the model are both clipped. Model 0
    /// and unknown models never hit.
    ///
    /// `sweep.0` and `sweep.1` are the world-space start and end positions in
    /// BSP units.  `sweep.2` and `sweep.3` are inclusive box offsets around
    /// each position and must satisfy `mins[axis] <= maxs[axis]`.  `pose`
    /// translates and may rotate the model; the swept box remains axis-aligned
    /// in world space.
    ///
    /// Model 0, unknown model indices, and a zero content mask return an
    /// unobstructed trace at fraction `1.0`.  Matching brush and patch records
    /// are selected with `brush.contents & contents_mask != 0`.
    ///
    /// # Errors
    ///
    /// Returns [`crate::bsp::TraceError::NonFiniteInput`] if a sweep coordinate,
    /// box bound, or pose origin is not finite.  Returns
    /// [`crate::bsp::TraceError::InvertedBounds`] if any bound axis has
    /// `mins > maxs`.
    pub fn trace_model(
        &self,
        model: usize,
        pose: &ModelPose,
        sweep: ([f32; 3], [f32; 3], [f32; 3], [f32; 3]),
        contents_mask: u32,
    ) -> Result<Trace, TraceError> {
        #[cfg(feature = "profile-collision")]
        profiling::scope!("Bsp::trace_model");
        let (start, end, mins, maxs) = sweep;
        if start
            .iter()
            .chain(end.iter())
            .chain(mins.iter())
            .chain(maxs.iter())
            .chain(pose.origin.to_array().iter())
            .any(|x| !x.is_finite())
        {
            return Err(TraceError::NonFiniteInput);
        }
        if (0..3).any(|axis| mins[axis] > maxs[axis]) {
            return Err(TraceError::InvertedBounds);
        }
        let mut result = Trace {
            fraction: 1.0,
            end_position: Vec3::from_array(end),
            plane: None,
            contents: 0,
            surface_flags: 0,
            shader: None,
            start_solid: false,
            all_solid: false,
        };
        if model == 0 || contents_mask == 0 {
            return Ok(result);
        }
        let Some(model) = self.models.get(model) else {
            return Ok(result);
        };

        let start_local = pose
            .world_to_local_point(Vec3::from_array(start))
            .to_array();
        let end_local = pose.world_to_local_point(Vec3::from_array(end)).to_array();
        let local_sweep = (start_local, end_local, mins, maxs);
        self.clip_model(model, local_sweep, contents_mask, &mut result);

        if result.fraction < 1.0 {
            if let Some(plane) = result.plane.as_mut() {
                plane.normal = pose.local_to_world_dir(plane.normal);
            }
            result.end_position =
                Vec3::from_array(start).lerp(Vec3::from_array(end), result.fraction);
        } else {
            result.end_position = Vec3::from_array(end);
        }
        Ok(result)
    }

    fn clip_model(
        &self,
        model: &super::super::Model,
        sweep: ([f32; 3], [f32; 3], [f32; 3], [f32; 3]),
        contents_mask: u32,
        result: &mut Trace,
    ) {
        let (start, end, mins, maxs) = sweep;
        let (first, count) = (model.first_brush as usize, model.num_brushes as usize);
        if let Some(brushes) = self.brushes.get(first..first + count) {
            for brush in brushes {
                if brush.contents as u32 & contents_mask != 0 {
                    self.clip_brush(brush, start, end, mins, maxs, result);
                    if result.all_solid {
                        return;
                    }
                }
            }
        }
        let (first, count) = (model.first_face as usize, model.num_faces as usize);
        let Some(faces) = self.face_patch.get(first..first + count) else {
            return;
        };
        for patch_index in faces.iter().flatten() {
            let patch = &self.patches[*patch_index];
            if patch.contents as u32 & contents_mask != 0 {
                self.clip_patch(patch, sweep, result);
                if result.all_solid {
                    return;
                }
            }
        }
    }
}
