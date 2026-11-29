use super::*;

fn trace_all_leaf_brushes(
    bsp: &Bsp,
    start: [f32; 3],
    end: [f32; 3],
    mins: [f32; 3],
    maxs: [f32; 3],
    contents_mask: u32,
) -> Trace {
    let mut trace = Trace {
        fraction: 1.0,
        end_position: Vec3::from_array(end),
        plane: None,
        contents: 0,
        surface_flags: 0,
        shader: None,
        start_solid: false,
        all_solid: false,
    };
    let mut seen = vec![false; bsp.brushes.len()];
    for leaf in &bsp.leafs {
        for &brush_index in
            &bsp.leaf_brushes[leaf.first_leaf_brush..leaf.first_leaf_brush + leaf.num_leaf_brushes]
        {
            if seen[brush_index] {
                continue;
            }
            seen[brush_index] = true;
            let brush = &bsp.brushes[brush_index];
            if brush.contents as u32 & contents_mask != 0 {
                bsp.clip_brush(brush, start, end, mins, maxs, &mut trace);
            }
        }
    }
    if trace.fraction < 1.0 {
        trace.end_position = Vec3::from_array(start).lerp(Vec3::from_array(end), trace.fraction);
    }
    trace
}

#[test]
fn zero_length_trace_flush_against_wall_is_start_solid() {
    let basewsw = std::env::var("WARSOW_BASEWSW")
        .unwrap_or_else(|_| r"C:\Program Files (x86)\Warsow 2.1\basewsw".into());
    let pk3 = std::path::Path::new(&basewsw).join("map_wbomb1.pk3");
    if !pk3.exists() {
        eprintln!("SKIPPED: {} not found", pk3.display());
        return;
    }
    let data = crate::bsp::read_pk3_entry(&pk3, "maps/wbomb1.bsp").unwrap();
    let bsp = Bsp::parse(&data).unwrap();
    // Recorded wbomb1 player box touching the x = -1200 wall: legacy position test is solid.
    let at = [-1200.0, 245.77448, 252.97185];
    let flush = bsp
        .trace(at, at, [-16.0, -16.0, -24.0], [16.0, 16.0, 40.0], 1)
        .unwrap();
    assert!(flush.start_solid && flush.all_solid && flush.fraction == 0.0);
    let clear = [-1199.875, 245.77448, 252.97185];
    let free = bsp
        .trace(clear, clear, [-16.0, -16.0, -24.0], [16.0, 16.0, 40.0], 1)
        .unwrap();
    assert!(!free.start_solid);
}

#[test]
fn real_map_tree_traces_match_legacy_brush_scan() {
    let basewsw = std::env::var("WARSOW_BASEWSW")
        .unwrap_or_else(|_| r"C:\Program Files (x86)\Warsow 2.1\basewsw".into());
    let pk3 = std::path::Path::new(&basewsw).join("map_wbomb1.pk3");
    if !pk3.exists() {
        eprintln!(
            "SKIPPED: {} not found; real collision trace NOT tested",
            pk3.display()
        );
        return;
    }
    let data = crate::bsp::read_pk3_entry(&pk3, "maps/wbomb1.bsp").unwrap();
    let bsp = Bsp::parse(&data).unwrap();
    let model = &bsp.models[0];
    let center: [f32; 3] = std::array::from_fn(|axis| (model.mins[axis] + model.maxs[axis]) * 0.5);
    let traces = [
        (
            [center[0], center[1], model.maxs[2] + 128.0],
            [center[0], center[1], model.mins[2] - 128.0],
            [-16.0, -16.0, -24.0],
            [16.0, 16.0, 40.0],
        ),
        (
            [model.mins[0] - 128.0, center[1], center[2]],
            [model.maxs[0] + 128.0, center[1], center[2]],
            [0.0; 3],
            [0.0; 3],
        ),
        (
            [center[0], model.mins[1] - 128.0, center[2]],
            [center[0], model.maxs[1] + 128.0, center[2]],
            [-8.0; 3],
            [8.0; 3],
        ),
    ];
    for (start, end, mins, maxs) in traces {
        let tree = bsp.trace(start, end, mins, maxs, 1).unwrap();
        let scan = trace_all_leaf_brushes(&bsp, start, end, mins, maxs, 1);
        assert!((tree.fraction - scan.fraction).abs() <= 1e-5);
        assert!(
            tree.end_position
                .to_array()
                .iter()
                .zip(scan.end_position.to_array())
                .all(|(a, b)| (a - b).abs() <= 0.05)
        );
        assert_eq!(
            (tree.start_solid, tree.all_solid),
            (scan.start_solid, scan.all_solid)
        );
        assert_eq!(tree.contents, scan.contents);
    }
}
