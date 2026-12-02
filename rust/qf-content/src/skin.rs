//! Bounded parser for legacy Warsow `.skin` mesh/material mappings.
//!
//! A skin file contains comma-separated `mesh, material` entries. Blank lines
//! and `//`-prefixed comment lines are ignored. Mesh and material names are
//! normalized to forward slashes and mesh lookup is ASCII-case-insensitive.
//! Leading `/` characters are removed from material values.
//!
//! # Example
//! ```rust
//! use qf_content::skin::parse;
//! let skin = parse(b"head, models/players/viciious/head.tga\n").unwrap();
//! assert_eq!(
//!     skin.material("HEAD"),
//!     Some("models/players/viciious/head.tga")
//! );
//! ```

use std::collections::HashMap;
use std::fmt;

const MAX_SKIN_BYTES: usize = 1024 * 1024;
const MAX_SKIN_ENTRIES: usize = 4096;

/// Validation error returned while parsing a legacy skin map.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SkinError {
    /// The complete input exceeds 1 MiB.
    TooLarge,
    /// The input is not valid UTF-8.
    InvalidUtf8,
    /// A non-comment entry is missing one field, has extra fields, or contains
    /// empty mesh/material text. The payload is the 1-based source line.
    MalformedEntry(usize),
    /// Two entries normalize to the same mesh name. The payload preserves the
    /// duplicate mesh text as encountered.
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

/// Immutable parsed mapping from normalized mesh names to material paths.
///
/// The parser stores entries in a `HashMap`; iteration order is not stable,
/// but mesh lookup is normalized and duplicate normalized meshes are rejected.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SkinMap {
    entries: HashMap<String, String>,
}

impl SkinMap {
    /// Returns the material path associated with a mesh name.
    ///
    /// The lookup name is trimmed, backslashes are replaced with `/`, and
    /// ASCII case is ignored. The parsed material value has already had leading
    /// `/` characters removed and backslashes normalized.
    ///
    /// Returns `None` if no matching entry exists.
    pub fn material(&self, mesh: &str) -> Option<&str> {
        let mesh = mesh.trim().replace('\\', "/").to_ascii_lowercase();
        self.entries.get(&mesh).map(String::as_str)
    }

    /// Iterates over normalized mesh and material-name pairs.
    ///
    /// The returned iterator is backed by the parsed `HashMap`, so its iteration
    /// order is unspecified. The yielded names are the normalized storage keys
    /// and values.
    pub fn entries(&self) -> impl Iterator<Item = (&str, &str)> {
        self.entries
            .iter()
            .map(|(mesh, material)| (mesh.as_str(), material.as_str()))
    }
}

/// Parses a bounded legacy `.skin` file into a mesh-to-material map.
///
/// Inputs larger than 1 MiB and more than 4096 accepted entries are rejected.
/// Lines are UTF-8 text; exactly two comma-separated fields are required for
/// each non-empty, non-`//` line. Mesh names and material paths normalize
/// backslashes to `/` and mesh names use ASCII-lowercase keys. Duplicate
/// normalized mesh names and malformed entries return [`SkinError`].
///
/// # Errors
/// - [`SkinError::TooLarge`] for input over 1 MiB.
/// - [`SkinError::InvalidUtf8`] for non-UTF-8 bytes.
/// - [`SkinError::MalformedEntry`] for malformed or excess-entry lines.
/// - [`SkinError::DuplicateMesh`] for duplicate normalized mesh names.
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
