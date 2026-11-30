/// Reads one entry (e.g. `maps/wbomb1.bsp`) out of a pk3 (zip) archive in memory.
pub fn read_pk3_entry(pk3: &std::path::Path, entry: &str) -> Result<Vec<u8>, String> {
    use std::io::Read;
    let file = std::fs::File::open(pk3).map_err(|e| e.to_string())?;
    let mut z = zip::ZipArchive::new(file).map_err(|e| e.to_string())?;
    let mut f = z.by_name(entry).map_err(|e| format!("{entry}: {e}"))?;
    let mut buf = Vec::with_capacity(f.size() as usize);
    f.read_to_end(&mut buf).map_err(|e| e.to_string())?;
    Ok(buf)
}

/// Reads a requested BSP entry, or automatically selects the sole `maps/*.bsp`.
pub fn read_pk3_bsp(
    pk3: &std::path::Path,
    entry: Option<&str>,
) -> Result<(String, Vec<u8>), String> {
    use std::io::Read;

    let file = std::fs::File::open(pk3).map_err(|e| e.to_string())?;
    let mut archive = zip::ZipArchive::new(file).map_err(|e| e.to_string())?;
    let entry = match entry {
        Some(entry) => entry.to_owned(),
        None => detect_bsp_entry(archive.file_names())?,
    };
    let mut file = archive
        .by_name(&entry)
        .map_err(|e| format!("{entry}: {e}"))?;
    let mut data = Vec::with_capacity(file.size() as usize);
    file.read_to_end(&mut data).map_err(|e| e.to_string())?;
    Ok((entry, data))
}

fn detect_bsp_entry<'a>(entries: impl Iterator<Item = &'a str>) -> Result<String, String> {
    let candidates: Vec<_> = entries
        .filter(|entry| {
            entry.len() > "maps/.bsp".len()
                && entry
                    .get(..5)
                    .is_some_and(|prefix| prefix.eq_ignore_ascii_case("maps/"))
                && entry
                    .get(entry.len().saturating_sub(4)..)
                    .is_some_and(|suffix| suffix.eq_ignore_ascii_case(".bsp"))
        })
        .map(str::to_owned)
        .collect();

    match candidates.as_slice() {
        [entry] => Ok(entry.clone()),
        [] => Err("pk3 contains no maps/*.bsp entry; specify one with --entry".into()),
        _ => Err(format!(
            "pk3 contains multiple BSP entries ({}); specify one with --entry",
            candidates.join(", ")
        )),
    }
}

#[cfg(test)]
mod tests {
    use super::detect_bsp_entry;

    #[test]
    fn detects_the_only_maps_bsp() {
        let entries = ["maps/", "textures/wall.tga", "maps/cocaine_b2.bsp"];
        assert_eq!(
            detect_bsp_entry(entries.into_iter()).unwrap(),
            "maps/cocaine_b2.bsp"
        );
    }

    #[test]
    fn ignores_non_map_bsp_files() {
        let entries = ["models/test.bsp", "maps/emsummer.bsp"];
        assert_eq!(
            detect_bsp_entry(entries.into_iter()).unwrap(),
            "maps/emsummer.bsp"
        );
    }

    #[test]
    fn reports_ambiguous_bsp_entries() {
        let entries = ["maps/one.bsp", "maps/two.bsp"];
        let error = detect_bsp_entry(entries.into_iter()).unwrap_err();
        assert!(error.contains("maps/one.bsp, maps/two.bsp"));
        assert!(error.contains("--entry"));
    }
}
