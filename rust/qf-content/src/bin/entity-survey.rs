//! Lists the classnames of brush entities (inline models) across official maps.
//!
//! Usage: `entity-survey [--dump] [basewsw-dir]` (default `WARSOW_BASEWSW`);
//! `--dump` also prints every `func_*` brush entity with its keys.
//!
//! The optional base directory is a Warsow `basewsw` directory. The executable
//! examines `map_*.pk3` files, reads `maps/<map>.bsp` from each archive, and
//! aggregates non-world (`*1` and higher) brush entities by lowercase classname.
//! Counts are emitted once per entity and once per map for each classname. Input
//! directories and individual archives/maps that cannot be read are skipped.

use std::collections::BTreeMap;
use std::path::PathBuf;

use clap::Parser;
use qf_content::bsp::{Bsp, read_pk3_entry};

#[derive(Debug, Parser)]
#[command(name = "entity-survey")]
struct Cli {
    #[arg(long)]
    dump: bool,
    #[arg(value_name = "BASEWSW")]
    base: Option<PathBuf>,
}

fn main() {
    let cli = Cli::parse();
    let base = cli
        .base
        .or_else(|| std::env::var_os("WARSOW_BASEWSW").map(PathBuf::from))
        .unwrap_or_else(|| PathBuf::from(r"C:\Program Files (x86)\Warsow 2.1\basewsw"));
    let Ok(dir) = std::fs::read_dir(&base) else {
        eprintln!("cannot read {}", base.display());
        return;
    };
    let mut brush: BTreeMap<String, (usize, usize)> = BTreeMap::new();
    let mut maps = 0;
    for file in dir.flatten() {
        let name = file.file_name().to_string_lossy().into_owned();
        let Some(map) = name
            .strip_prefix("map_")
            .and_then(|n| n.strip_suffix(".pk3"))
        else {
            continue;
        };
        let Ok(data) = read_pk3_entry(&file.path(), &format!("maps/{map}.bsp")) else {
            continue;
        };
        let Ok(bsp) = Bsp::parse(&data) else { continue };
        maps += 1;
        let mut seen = std::collections::BTreeSet::new();
        for entity in &bsp.parsed_entities {
            let is_brush = entity
                .get("model")
                .is_some_and(|m| m.starts_with('*') && m != "*0");
            if !is_brush {
                continue;
            }
            let classname = entity.get("classname").unwrap_or("?").to_ascii_lowercase();
            if cli.dump && classname.starts_with("func_") {
                println!("{map}: {:?}", entity.properties);
            }
            let entry = brush.entry(classname.clone()).or_default();
            entry.0 += 1;
            if seen.insert(classname) {
                entry.1 += 1;
            }
        }
    }
    println!("{maps} maps; brush entity classnames (count, maps):");
    for (classname, (count, in_maps)) in brush {
        println!("{classname}\t{count}\t{in_maps}");
    }
}
