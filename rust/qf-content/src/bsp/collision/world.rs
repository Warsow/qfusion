use qf_math::Vec3;

use super::{
    Brush, Bsp, DIST_EPSILON, PatchCollide, Plane, Segment, Trace, TraceError, TracePlane,
};

impl Bsp {
    /// Sweeps an axis-aligned box through world BSP geometry.
    ///
    /// `start` and `end` are world-space positions in BSP units.  `mins` and
    /// `maxs` are the box offsets around the moving origin; a point trace uses
    /// `[0.0; 3]` for both.  `contents_mask` selects geometry by bitwise
    /// `brush.contents & mask` or `patch.contents & mask` membership.
    ///
    /// The BSP node tree is used to visit relevant leaves, and brushes and solid
    /// Bezier patch facets are clipped as convex plane sets.  Duplicate leaves
    /// and patch/brush references are avoided.  The result reports the earliest
    /// contact in sweep fraction order.
    ///
    /// When `start == end`, this function performs the legacy position test:
    /// nearby leaves are checked and touching geometry counts as
    /// [`crate::bsp::Trace::start_solid`] and [`crate::bsp::Trace::all_solid`].
    /// Outside such a hit, [`crate::bsp::Trace::fraction`] remains `1.0`.
    ///
    /// # Errors
    ///
    /// Returns [`crate::bsp::TraceError::NonFiniteInput`] if any coordinate or bound is not
    /// finite.  Returns [`crate::bsp::TraceError::InvertedBounds`] if
    /// `mins[axis] > maxs[axis]` on any axis.
    ///
    /// # Example
    ///
    /// A BSP with no collision nodes immediately returns an unobstructed trace:
    ///
    /// ```rust
    /// use qf_content::bsp::{Bsp, Counts, Format, LightmapAtlas};
    /// use qf_content::bsp::lightgrid::LightGrid;
    ///
    /// let bsp = Bsp {
    ///     format: Format::Ibsp,
    ///     magic: "IBSP".into(),
    ///     version: 46,
    ///     lumps: vec![],
    ///     entities: String::new(),
    ///     parsed_entities: vec![],
    ///     shaders: vec![],
    ///     planes: vec![],
    ///     nodes: vec![],
    ///     leafs: vec![],
    ///     leaf_faces: vec![],
    ///     leaf_brushes: vec![],
    ///     brushes: vec![],
    ///     brush_sides: vec![],
    ///     models: vec![],
    ///     vertices: vec![],
    ///     elements: vec![],
    ///     faces: vec![],
    ///     lightmaps: LightmapAtlas::default(),
    ///     lightgrid: LightGrid::default(),
    ///     patches: vec![],
    ///     face_patch: vec![],
    ///     counts: Counts::default(),
    ///     diagnostics: vec![],
    /// };
    ///
    /// let trace = bsp.trace(
    ///     [0.0, 0.0, 0.0],
    ///     [64.0, 0.0, 0.0],
    ///     [-16.0, -16.0, -24.0],
    ///     [16.0, 16.0, 40.0],
    ///     1,
    /// ).unwrap();
    /// assert_eq!(trace.fraction, 1.0);
    /// assert_eq!(trace.end_position.to_array(), [64.0, 0.0, 0.0]);
    /// assert!(!trace.start_solid);
    /// ```
    pub fn trace(
        &self,
        start: [f32; 3],
        end: [f32; 3],
        mins: [f32; 3],
        maxs: [f32; 3],
        contents_mask: u32,
    ) -> Result<Trace, TraceError> {
        #[cfg(feature = "profile-collision")]
        profiling::scope!("Bsp::trace");
        if start
            .iter()
            .chain(end.iter())
            .chain(mins.iter())
            .chain(maxs.iter())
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
        if self.nodes.is_empty() || contents_mask == 0 {
            return Ok(result);
        }

        if start == end {
            return Ok(self.position_test(start, mins, maxs, contents_mask, result));
        }

        let extents = std::array::from_fn(|axis| (-mins[axis]).max(maxs[axis]));
        let mut seen_brushes = vec![false; self.brushes.len()];
        let mut seen_patches = vec![false; self.patches.len()];
        let mut stack = vec![Segment {
            node: 0,
            start_fraction: 0.0,
            end_fraction: 1.0,
            start,
            end,
        }];

        while let Some(segment) = stack.pop() {
            if result.fraction <= segment.start_fraction {
                continue;
            }
            if segment.node < 0 {
                let leaf_index = (-i64::from(segment.node) - 1) as usize;
                let leaf = &self.leafs[leaf_index];
                for &brush_index in &self.leaf_brushes
                    [leaf.first_leaf_brush..leaf.first_leaf_brush + leaf.num_leaf_brushes]
                {
                    if seen_brushes[brush_index] {
                        continue;
                    }
                    seen_brushes[brush_index] = true;
                    let brush = &self.brushes[brush_index];
                    if brush.contents as u32 & contents_mask != 0 {
                        self.clip_brush(brush, start, end, mins, maxs, &mut result);
                        if result.all_solid {
                            break;
                        }
                    }
                }
                if result.all_solid {
                    continue;
                }
                for &face_index in &self.leaf_faces
                    [leaf.first_leaf_face..leaf.first_leaf_face + leaf.num_leaf_faces]
                {
                    let Some(patch_index) = self.face_patch[face_index] else {
                        continue;
                    };
                    if seen_patches[patch_index] {
                        continue;
                    }
                    seen_patches[patch_index] = true;
                    let patch = &self.patches[patch_index];
                    if patch.contents as u32 & contents_mask != 0 {
                        self.clip_patch(patch, (start, end, mins, maxs), &mut result);
                        if result.all_solid {
                            break;
                        }
                    }
                }
                continue;
            }

            let node = &self.nodes[segment.node as usize];
            let plane = &self.planes[node.plane];
            let n = Vec3::from_array(plane.normal);
            let t1 = n.dot(Vec3::from_array(segment.start)) - plane.dist;
            let t2 = n.dot(Vec3::from_array(segment.end)) - plane.dist;
            let offset = n.abs().dot(Vec3::from_array(extents));

            if t1 >= offset && t2 >= offset {
                stack.push(Segment {
                    node: node.children[0],
                    ..segment
                });
                continue;
            }
            if t1 < -offset && t2 < -offset {
                stack.push(Segment {
                    node: node.children[1],
                    ..segment
                });
                continue;
            }

            let (side, near_fraction, far_fraction) = if t1 < t2 {
                let inverse = 1.0 / (t1 - t2);
                (
                    1,
                    (t1 - offset + DIST_EPSILON) * inverse,
                    (t1 + offset + DIST_EPSILON) * inverse,
                )
            } else if t1 > t2 {
                let inverse = 1.0 / (t1 - t2);
                (
                    0,
                    (t1 + offset + DIST_EPSILON) * inverse,
                    (t1 - offset - DIST_EPSILON) * inverse,
                )
            } else {
                (0, 1.0, 0.0)
            };
            let near_fraction = near_fraction.clamp(0.0, 1.0);
            let far_fraction = far_fraction.clamp(0.0, 1.0);
            let seg_start = Vec3::from_array(segment.start);
            let seg_end = Vec3::from_array(segment.end);
            let near_mid = seg_start.lerp(seg_end, near_fraction).to_array();
            let far_mid = seg_start.lerp(seg_end, far_fraction).to_array();
            let mid_fraction = segment.start_fraction
                + (segment.end_fraction - segment.start_fraction) * near_fraction;
            let far_mid_fraction = segment.start_fraction
                + (segment.end_fraction - segment.start_fraction) * far_fraction;

            stack.push(Segment {
                node: node.children[side ^ 1],
                start_fraction: far_mid_fraction,
                end_fraction: segment.end_fraction,
                start: far_mid,
                end: segment.end,
            });
            stack.push(Segment {
                node: node.children[side],
                start_fraction: segment.start_fraction,
                end_fraction: mid_fraction,
                start: segment.start,
                end: near_mid,
            });
        }

        if result.fraction < 1.0 {
            result.end_position =
                Vec3::from_array(start).lerp(Vec3::from_array(end), result.fraction);
        }
        Ok(result)
    }

    /// The legacy `start == end` special case: no sweep, just whether the box overlaps solid
    /// geometry. Every leaf within one unit of the box is tested and touching faces count as
    /// inside, so a box flush against a wall is start-solid (a swept trace would skip the leaf).
    fn position_test(
        &self,
        origin: [f32; 3],
        mins: [f32; 3],
        maxs: [f32; 3],
        contents_mask: u32,
        mut result: Trace,
    ) -> Trace {
        #[cfg(feature = "profile-collision")]
        profiling::scope!("Bsp::position_test");
        let box_mins: [f32; 3] = std::array::from_fn(|axis| origin[axis] + mins[axis] - 1.0);
        let box_maxs: [f32; 3] = std::array::from_fn(|axis| origin[axis] + maxs[axis] + 1.0);
        let center: [f32; 3] = std::array::from_fn(|axis| (box_mins[axis] + box_maxs[axis]) * 0.5);
        let half: [f32; 3] = std::array::from_fn(|axis| (box_maxs[axis] - box_mins[axis]) * 0.5);

        let mut stack = vec![0i32];
        let mut leaves = Vec::new();
        while let Some(node) = stack.pop() {
            if node < 0 {
                leaves.push((-i64::from(node) - 1) as usize);
                continue;
            }
            let node = &self.nodes[node as usize];
            let plane = &self.planes[node.plane];
            let n = Vec3::from_array(plane.normal);
            let distance = n.dot(Vec3::from_array(center)) - plane.dist;
            let offset = n.abs().dot(Vec3::from_array(half));
            if distance >= offset {
                stack.push(node.children[0]);
            } else if distance <= -offset {
                stack.push(node.children[1]);
            } else {
                stack.push(node.children[1]);
                stack.push(node.children[0]);
            }
        }

        let mut seen_brushes = vec![false; self.brushes.len()];
        let mut seen_patches = vec![false; self.patches.len()];
        let solid = |planes: &mut dyn Iterator<Item = &Plane>| {
            for plane in planes {
                let support = support_point(origin, mins, maxs, plane.normal);
                if Vec3::from_array(plane.normal).dot(Vec3::from_array(support)) > plane.dist {
                    return false;
                }
            }
            true
        };
        for leaf_index in leaves {
            let leaf = &self.leafs[leaf_index];
            for &brush_index in &self.leaf_brushes
                [leaf.first_leaf_brush..leaf.first_leaf_brush + leaf.num_leaf_brushes]
            {
                if std::mem::replace(&mut seen_brushes[brush_index], true) {
                    continue;
                }
                let brush = &self.brushes[brush_index];
                if brush.contents as u32 & contents_mask == 0 || brush.num_sides == 0 {
                    continue;
                }
                let sides = &self.brush_sides[brush.first_side..brush.first_side + brush.num_sides];
                if solid(&mut sides.iter().map(|side| &self.planes[side.plane])) {
                    return Self::inside(result, origin, brush.contents as u32);
                }
            }
            for &face_index in
                &self.leaf_faces[leaf.first_leaf_face..leaf.first_leaf_face + leaf.num_leaf_faces]
            {
                let Some(patch_index) = self.face_patch[face_index] else {
                    continue;
                };
                if std::mem::replace(&mut seen_patches[patch_index], true) {
                    continue;
                }
                let patch = &self.patches[patch_index];
                if patch.contents as u32 & contents_mask == 0 {
                    continue;
                }
                for facet in &patch.facets {
                    if !facet.planes.is_empty() && solid(&mut facet.planes.iter()) {
                        return Self::inside(result, origin, patch.contents as u32);
                    }
                }
            }
        }
        result.end_position = Vec3::from_array(origin);
        result
    }

    fn inside(mut trace: Trace, origin: [f32; 3], contents: u32) -> Trace {
        trace.start_solid = true;
        trace.all_solid = true;
        trace.fraction = 0.0;
        trace.contents = contents;
        trace.end_position = Vec3::from_array(origin);
        trace
    }

    /// Tests whether an absolute-coordinate box touches an inline brush model.
    ///
    /// Mirrors the legacy `GClip_EntityContact` for brush models: a zero-length
    /// box trace against the model translated by `origin` (brushes and patch
    /// faces), where "start solid" means overlap (touching faces count).
    /// Model 0 is the world and is rejected.
    pub(super) fn clip_brush(
        &self,
        brush: &Brush,
        start: [f32; 3],
        end: [f32; 3],
        mins: [f32; 3],
        maxs: [f32; 3],
        trace: &mut Trace,
    ) {
        let sides = &self.brush_sides[brush.first_side..brush.first_side + brush.num_sides];
        self.clip_planes(
            sides
                .iter()
                .map(|side| (&self.planes[side.plane], side.shader)),
            brush.contents,
            (start, end, mins, maxs),
            trace,
        );
    }

    pub(super) fn clip_patch(
        &self,
        patch: &PatchCollide,
        sweep: ([f32; 3], [f32; 3], [f32; 3], [f32; 3]),
        trace: &mut Trace,
    ) {
        let (start, end, mins, maxs) = sweep;
        if !sweep_overlaps(
            sweep,
            patch.bounds.mins.to_array(),
            patch.bounds.maxs.to_array(),
        ) {
            return;
        }
        for facet in &patch.facets {
            if !sweep_overlaps(
                sweep,
                facet.bounds.mins.to_array(),
                facet.bounds.maxs.to_array(),
            ) {
                continue;
            }
            self.clip_planes(
                facet.planes.iter().map(|p| (p, patch.shader)),
                patch.contents,
                (start, end, mins, maxs),
                trace,
            );
            if trace.all_solid {
                return;
            }
        }
    }

    /// Clips the swept box against a convex set of planes (brush or patch facet).
    fn clip_planes<'a>(
        &self,
        sides: impl Iterator<Item = (&'a Plane, usize)>,
        contents: i32,
        sweep: ([f32; 3], [f32; 3], [f32; 3], [f32; 3]),
        trace: &mut Trace,
    ) {
        let (start, end, mins, maxs) = sweep;
        let mut enter_fraction = -1.0f32;
        let mut leave_fraction = 1.0f32;
        let mut lead_plane: Option<&Plane> = None;
        let mut lead_shader = None;
        let mut get_out = false;
        let mut start_out = false;
        let mut any_side = false;

        for (plane, shader) in sides {
            any_side = true;
            let start_support = support_point(start, mins, maxs, plane.normal);
            let end_support = support_point(end, mins, maxs, plane.normal);
            let normal = Vec3::from_array(plane.normal);
            let d1 = normal.dot(Vec3::from_array(start_support)) - plane.dist;
            let d2 = normal.dot(Vec3::from_array(end_support)) - plane.dist;

            if d2 > 0.0 {
                get_out = true;
            }
            if d1 > 0.0 {
                start_out = true;
            }
            if d1 > 0.0 && d2 >= d1 {
                return;
            }
            if d1 <= 0.0 && d2 <= 0.0 {
                continue;
            }
            let difference = d1 - d2;
            if difference > 0.0 {
                let fraction = (d1 - DIST_EPSILON) * (1.0 / difference);
                if fraction > enter_fraction {
                    enter_fraction = fraction;
                    lead_plane = Some(plane);
                    lead_shader = Some(shader);
                }
            } else if difference < 0.0 {
                let fraction = (d1 + DIST_EPSILON) * (1.0 / difference);
                if fraction < leave_fraction {
                    leave_fraction = fraction;
                }
            }
        }

        if !any_side {
            return;
        }
        if !start_out {
            trace.start_solid = true;
            trace.contents = contents as u32;
            if !get_out {
                trace.all_solid = true;
                trace.fraction = 0.0;
            }
            return;
        }
        if enter_fraction - (1.0 / 1024.0) <= leave_fraction
            && enter_fraction > -1.0
            && enter_fraction < trace.fraction
        {
            let shader = lead_shader.expect("enter plane always has a leading brush side");
            let shader_ref = &self.shaders[shader];
            trace.fraction = enter_fraction.max(0.0);
            trace.plane = lead_plane.map(|p| TracePlane {
                normal: Vec3::from_array(p.normal),
                dist: p.dist,
            });
            trace.surface_flags = shader_ref.surface_flags as u32;
            trace.contents = contents as u32;
            trace.shader = Some(shader);
        }
    }
}

/// Conservative test of the swept box (start..end grown by mins/maxs) against bounds.
fn sweep_overlaps(
    (start, end, mins, maxs): ([f32; 3], [f32; 3], [f32; 3], [f32; 3]),
    bounds_mins: [f32; 3],
    bounds_maxs: [f32; 3],
) -> bool {
    (0..3).all(|axis| {
        start[axis].min(end[axis]) + mins[axis] <= bounds_maxs[axis]
            && start[axis].max(end[axis]) + maxs[axis] >= bounds_mins[axis]
    })
}

fn support_point(origin: [f32; 3], mins: [f32; 3], maxs: [f32; 3], normal: [f32; 3]) -> [f32; 3] {
    std::array::from_fn(|axis| {
        origin[axis]
            + if normal[axis] < 0.0 {
                maxs[axis]
            } else {
                mins[axis]
            }
    })
}
