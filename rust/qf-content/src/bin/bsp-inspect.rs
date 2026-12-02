//! Command-line inspector for individual BSP files and BSP entries in PK3 archives.
//!
//! Usage:
//! `bsp-inspect <map.bsp | pack.pk3> [--entry maps/example.bsp] [--obj out.obj]`
//!
//! A plain `.bsp` input is read directly. A `.pk3` input requires `--entry` and
//! reads that archive member before parsing it. The command prints BSP header,
//! lump, entity, collision, mesh, and diagnostic summaries. Supplying `--obj`
//! exports model zero's generated world mesh to Wavefront OBJ.

use qf_content::bsp::{Bsp, read_pk3_entry};
use std::path::PathBuf;

use clap::Parser;

const USAGE: &str =
    "usage: bsp-inspect <map.bsp | pack.pk3> [--entry maps/wbomb1.bsp] [--obj out.obj]";

#[derive(Debug, Parser)]
#[command(name = "bsp-inspect")]
struct Cli {
    #[arg(value_name = "MAP")]
    input: PathBuf,
    #[arg(long, value_name = "BSP")]
    entry: Option<String>,
    #[arg(long, value_name = "FILE")]
    obj: Option<PathBuf>,
}

fn main() {
    let cli = Cli::parse();
    if let Err(e) = run(cli) {
        eprintln!("error: {e}\n{USAGE}");
        std::process::exit(1);
    }
}

fn run(cli: Cli) -> Result<(), String> {
    let path = cli.input.as_path();
    let data = if cli
        .input
        .extension()
        .is_some_and(|extension| extension.eq_ignore_ascii_case("pk3"))
    {
        let entry = cli.entry.ok_or("--entry is required for pk3 input")?;
        read_pk3_entry(path, &entry)?
    } else {
        std::fs::read(path).map_err(|e| e.to_string())?
    };
    let bsp = Bsp::parse(&data).map_err(|e| e.to_string())?;
    println!("file bytes: {}", data.len());
    println!(
        "magic: {} version: {} format: {:?}",
        bsp.magic, bsp.version, bsp.format
    );
    println!("lumps:");
    for (i, l) in bsp.lumps.iter().enumerate() {
        println!(
            "  {i:2} {:<12} offset={:<9} len={}",
            qf_content::bsp::LUMP_NAMES[i],
            l.offset,
            l.len
        );
    }
    println!(
        "shaders: {}  planes: {}  models: {}",
        bsp.shaders.len(),
        bsp.planes.len(),
        bsp.models.len()
    );
    println!(
        "vertices: {}  elements: {}  faces: {}",
        bsp.vertices.len(),
        bsp.elements.len(),
        bsp.faces.len()
    );
    println!(
        "entities: {} parsed, {} text bytes",
        bsp.parsed_entities.len(),
        bsp.entities.len()
    );
    println!(
        "collision: {} nodes, {} leafs, {} leaf-brush refs, {} brushes, {} brushsides",
        bsp.nodes.len(),
        bsp.leafs.len(),
        bsp.leaf_brushes.len(),
        bsp.brushes.len(),
        bsp.brush_sides.len()
    );
    if let Some(m) = bsp.models.first() {
        println!("world bounds (model 0): {:?} .. {:?}", m.mins, m.maxs);
    }
    let mesh = bsp.model_mesh(0).map_err(|e| e.to_string())?;
    println!(
        "world mesh: {} vertices, {} triangles, {} faces skipped (patch/flare/foliage)",
        mesh.positions.len(),
        mesh.indices.len() / 3,
        mesh.skipped_faces
    );
    if let Some(b) = mesh.bounds() {
        println!("mesh bounds: {:?} .. {:?}", b.0, b.1);
    }
    println!("diagnostics:");
    for d in &bsp.diagnostics {
        println!("  - {d}");
    }
    if let Some(out) = cli.obj {
        std::fs::write(&out, mesh.to_obj()).map_err(|e| e.to_string())?;
        println!("wrote {}", out.display());
    }
    Ok(())
}
