//! Bounded parser for legacy Warsow `.skin` mesh/material mappings.

use std::collections::HashMap;
use std::fmt;

const MAX_SKIN_BYTES: usize = 1024 * 1024;
const MAX_SKIN_ENTRIES: usize = 4096;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SkinError {
    TooLarge,
    InvalidUtf8,
    MalformedEntry(usize),
    DuplicateMesh(String),
}

impl fmt::Display for SkinError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::TooLarge => write!(f, "skin file exceeds the size limit"),
            Self::InvalidUtf8 => write!(f, "skin file is not UTF-8"),
            Self::MalformedEntry(line) => write!(f, "malformed skin entry on line {line}"),
            Self::DuplicateMesh(mesh) => write!(f, "duplicate skin mesh entry '{mesh}'"),
        }
    }
}

impl std::error::Error for SkinError {}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SkinMap {
    entries: HashMap<String, String>,
}

impl SkinMap {
    pub fn material(&self, mesh: &str) -> Option<&str> {
        let mesh = mesh.trim().replace('\\', "/").to_ascii_lowercase();
        self.entries.get(&mesh).map(String::as_str)
    }

    pub fn entries(&self) -> impl Iterator<Item = (&str, &str)> {
        self.entries
            .iter()
            .map(|(mesh, material)| (mesh.as_str(), material.as_str()))
    }
}

pub fn parse(data: &[u8]) -> Result<SkinMap, SkinError> {
    if data.len() > MAX_SKIN_BYTES {
        return Err(SkinError::TooLarge);
    }
    let text = std::str::from_utf8(data).map_err(|_| SkinError::InvalidUtf8)?;
    let mut entries = HashMap::new();
    for (line_index, raw_line) in text.lines().enumerate() {
        let line_number = line_index + 1;
        let line = raw_line.trim();
        if line.is_empty() || line.starts_with("//") {
            continue;
        }
        let mut parts = line.split(',');
        let mesh = parts.next().unwrap_or("").trim();
        let material = parts.next().unwrap_or("").trim();
        if mesh.is_empty() || material.is_empty() || parts.next().is_some() {
            return Err(SkinError::MalformedEntry(line_number));
        }
        if entries.len() >= MAX_SKIN_ENTRIES {
            return Err(SkinError::MalformedEntry(line_number));
        }
        let mesh_key = mesh.replace('\\', "/").to_ascii_lowercase();
        if entries.contains_key(&mesh_key) {
            return Err(SkinError::DuplicateMesh(mesh.to_owned()));
        }
        entries.insert(
            mesh_key,
            material
                .replace('\\', "/")
                .trim_start_matches('/')
                .to_owned(),
        );
    }
    Ok(SkinMap { entries })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parses_legacy_comma_entries_and_comments() {
        let skin = parse(
            b"// default player skin\r\n\
              head, models/players/viciious/head.tga\r\n\
              torso, models/players/viciious/torso.tga\r\n",
        )
        .unwrap();
        assert_eq!(
            skin.material("HEAD"),
            Some("models/players/viciious/head.tga")
        );
        assert_eq!(
            skin.material("torso"),
            Some("models/players/viciious/torso.tga")
        );
    }

    #[test]
    fn rejects_malformed_duplicate_and_oversized_skins() {
        assert_eq!(parse(b"head").unwrap_err(), SkinError::MalformedEntry(1));
        assert_eq!(
            parse(b"head, a\nhead, b").unwrap_err(),
            SkinError::DuplicateMesh("head".to_owned())
        );
        assert_eq!(
            parse(&vec![b'a'; MAX_SKIN_BYTES + 1]).unwrap_err(),
            SkinError::TooLarge
        );
    }
}
