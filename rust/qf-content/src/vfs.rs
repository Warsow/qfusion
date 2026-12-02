//! Minimal virtual filesystem over pk3 (zip) archives and loose directories.
//!
//! Archive lookups use case-normalized names and `/` separators. Sources
//! mounted later override earlier ones, matching the legacy "last pk3 wins"
//! search order. A loose directory mounted after a PK3 source therefore
//! overrides that archive; a loose directory mounted before it does not.
//!
//! Names are normalized by replacing backslashes with `/`, removing leading `/`
//! characters, and applying Unicode lowercase matching. Loose paths are
//! lowercased before filesystem lookup, so mixed-case files may not resolve on a
//! case-sensitive filesystem. Loose paths containing a `..` segment are
//! rejected; PK3 entries are indexed when the archive is mounted.
//!
//! # Example
//! ```rust
//! use qf_content::vfs::Vfs;
//! use qf_content::vfs::VfsError;
//! let vfs = Vfs::new();
//! assert!(!vfs.exists("missing.txt"));
//! assert!(matches!(vfs.read("missing.txt"), Err(VfsError::NotFound(_))));
//! ```

use std::collections::HashMap;
use std::fmt;
use std::fs::File;
use std::io::{BufReader, Read};
use std::path::{Path, PathBuf};
use std::sync::Mutex;

use zip::ZipArchive;

/// Error returned by PK3 and loose-directory virtual filesystem operations.
#[derive(Debug)]
pub enum VfsError {
    /// A loose-file or directory operation failed, or a file could not be read
    /// from an opened archive. The payload includes the relevant path and error.
    Io(String),
    /// A PK3 archive could not be opened or a ZIP member could not be read.
    Zip(String),
    /// A normalized name was not present in any mounted source.
    NotFound(String),
}

impl fmt::Display for VfsError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Io(e) => write!(f, "i/o error: {e}"),
            Self::Zip(e) => write!(f, "archive error: {e}"),
            Self::NotFound(name) => write!(f, "{name}: not found in any mounted source"),
        }
    }
}

impl std::error::Error for VfsError {}

enum Source {
    Pk3(Mutex<ZipArchive<BufReader<File>>>),
    Dir(PathBuf),
}

#[derive(Clone, Copy)]
struct Location {
    source: usize,
    /// Zip entry index; unused for directories.
    entry: usize,
}

/// Append-only virtual filesystem over loose directories and PK3 ZIP archives.
///
/// Mounting order is significant. The latest PK3 mount containing a normalized
/// name supplies that archive entry; later loose-directory mounts win over
/// earlier archive entries. [`Vfs::mount_pk3_dir`] adds matching archives in
/// alphabetical file-name order, reproducing the legacy last-pak-wins layout.
#[derive(Default)]
pub struct Vfs {
    sources: Vec<(String, Source)>,
    index: HashMap<String, Location>,
}

fn normalize(name: &str) -> String {
    name.replace('\\', "/")
        .trim_start_matches('/')
        .to_lowercase()
}

impl Vfs {
    /// Creates an empty VFS with no mounted sources.
    ///
    /// Call [`Vfs::mount_pk3`], [`Vfs::mount_pk3_dir`], or [`Vfs::mount_dir`]
    /// to add content. The returned VFS has no archive or directory cache entries
    /// beyond its empty mount lists.
    pub fn new() -> Self {
        Self::default()
    }

    /// Opens a PK3 archive and indexes its non-directory entries.
    ///
    /// The archive is appended to the mount list. An entry in this archive
    /// replaces the same normalized entry name from an earlier archive. The
    /// returned count is the number of non-directory ZIP entries successfully
    /// inspected by this mount; malformed/raw unreadable entries are skipped.
    ///
    /// # Errors
    /// Returns [`VfsError::Io`] if the file cannot be opened, or
    /// [`VfsError::Zip`] if the ZIP archive cannot be initialized.
    pub fn mount_pk3(&mut self, path: &Path) -> Result<usize, VfsError> {
        profiling::scope!("Vfs::mount_pk3");
        tracing::debug!(path = %path.display(), "mounting PK3");
        let file =
            File::open(path).map_err(|e| VfsError::Io(format!("{}: {e}", path.display())))?;
        let mut zip = ZipArchive::new(BufReader::new(file))
            .map_err(|e| VfsError::Zip(format!("{}: {e}", path.display())))?;
        let source = self.sources.len();
        let mut count = 0;
        for entry in 0..zip.len() {
            let Ok(file) = zip.by_index_raw(entry) else {
                continue;
            };
            if file.is_dir() {
                continue;
            }
            self.index
                .insert(normalize(file.name()), Location { source, entry });
            count += 1;
        }
        self.sources
            .push((path.display().to_string(), Source::Pk3(Mutex::new(zip))));
        tracing::debug!(path = %path.display(), entries = count, "mounted PK3");
        Ok(count)
    }

    /// Mounts every `*.pk3` directly inside `dir` in alphabetical order, as the legacy
    /// filesystem does, and returns the number of archives mounted.
    ///
    /// Matching is case-insensitive for the `.pk3` extension. File names are
    /// sorted by their ASCII-lowercase file name, and each matching path is
    /// mounted in that order. Directory-entry errors and non-PK3 paths are
    /// ignored. The first PK3 mount failure is returned.
    ///
    /// # Errors
    /// Returns [`VfsError::Io`] if `dir` cannot be read, or an error produced
    /// by [`Vfs::mount_pk3`] for a matching archive.
    pub fn mount_pk3_dir(&mut self, dir: &Path) -> Result<usize, VfsError> {
        profiling::scope!("Vfs::mount_pk3_dir");
        tracing::debug!(path = %dir.display(), "mounting PK3 directory");
        let mut paks: Vec<PathBuf> = std::fs::read_dir(dir)
            .map_err(|e| VfsError::Io(format!("{}: {e}", dir.display())))?
            .filter_map(|entry| entry.ok().map(|e| e.path()))
            .filter(|p| {
                p.extension()
                    .is_some_and(|ext| ext.eq_ignore_ascii_case("pk3"))
            })
            .collect();
        paks.sort_by_key(|p| p.file_name().map(|n| n.to_ascii_lowercase()));
        for pak in &paks {
            self.mount_pk3(pak)?;
        }
        tracing::debug!(path = %dir.display(), archives = paks.len(), "mounted PK3 directory");
        Ok(paks.len())
    }

    /// Mounts a loose directory tree; files are resolved on demand.
    ///
    /// The directory is appended to the mount list and is not recursively
    /// indexed. A loose file is visible if it exists under the root at lookup
    /// time. The latest mounted loose directory containing a name wins among
    /// loose sources.
    pub fn mount_dir(&mut self, dir: &Path) {
        self.sources
            .push((dir.display().to_string(), Source::Dir(dir.to_path_buf())));
    }

    /// Reports whether a normalized name has a loose or indexed PK3 entry.
    ///
    /// This method does not open a loose file or ZIP member. A `..` segment
    /// prevents a loose-directory match, although an indexed archive entry can
    /// still match. Directory entries are checked against the latest mounted
    /// loose source that contains them.
    pub fn exists(&self, name: &str) -> bool {
        let key = normalize(name);
        self.loose_hit(&key).is_some() || self.index.contains_key(&key)
    }

    /// Latest-mounted loose file for `key` with its source index.
    fn loose_hit(&self, key: &str) -> Option<(usize, PathBuf)> {
        if key.split('/').any(|part| part == "..") {
            return None;
        }
        self.sources
            .iter()
            .enumerate()
            .rev()
            .find_map(|(i, (_, source))| match source {
                Source::Dir(root) => {
                    let path = root.join(key);
                    path.is_file().then_some((i, path))
                }
                Source::Pk3(_) => None,
            })
    }

    /// Reads the highest-precedence entry with the supplied name.
    ///
    /// Names are normalized as for [`Vfs::exists`]. Among loose directories, the
    /// latest mounted directory wins. Among PK3 archives, the last mount
    /// containing the normalized entry wins. A loose file wins only if its mount
    /// index is later than the winning PK3 mount index.
    ///
    /// # Errors
    /// Returns [`VfsError::NotFound`] if no source contains the name.
    /// [`VfsError::Io`] covers loose-file read failures, and [`VfsError::Zip`]
    /// covers ZIP-member read failures.
    pub fn read(&self, name: &str) -> Result<Vec<u8>, VfsError> {
        let key = normalize(name);
        let pk3 = self.index.get(&key).copied();
        // Later mounts win, so a loose directory mounted after the pk3s overrides them.
        if let Some((source, path)) = self.loose_hit(&key)
            && pk3.is_none_or(|location| source > location.source)
        {
            return std::fs::read(&path)
                .map_err(|e| VfsError::Io(format!("{}: {e}", path.display())));
        }
        let location = pk3.ok_or_else(|| VfsError::NotFound(name.to_string()))?;
        let Source::Pk3(zip) = &self.sources[location.source].1 else {
            return Err(VfsError::NotFound(name.to_string()));
        };
        let mut zip = zip.lock().unwrap_or_else(|e| e.into_inner());
        let mut file = zip
            .by_index(location.entry)
            .map_err(|e| VfsError::Zip(format!("{name}: {e}")))?;
        let mut data = Vec::with_capacity(file.size() as usize);
        file.read_to_end(&mut data)
            .map_err(|e| VfsError::Io(format!("{name}: {e}")))?;
        Ok(data)
    }

    /// Lists normalized entry names below `prefix` across archive and loose mounts.
    ///
    /// The prefix is normalized the same way as lookup names. Archive and loose
    /// names are combined, sorted lexicographically, and deduplicated, so each
    /// returned name represents a lookup target rather than a mount-specific copy.
    /// Loose directories are scanned recursively at call time; unreadable
    /// directories and entries are omitted.
    ///
    /// The result does not encode source precedence: the name appears once even
    /// when several mounts contain it.
    pub fn list(&self, prefix: &str) -> Vec<String> {
        let prefix = normalize(prefix);
        let mut names: Vec<String> = self
            .index
            .keys()
            .filter(|name| name.starts_with(&prefix))
            .cloned()
            .collect();
        for (_, source) in &self.sources {
            if let Source::Dir(root) = source {
                let mut files = Vec::new();
                collect_files(root, root, &mut files);
                names.extend(files.into_iter().filter(|name| name.starts_with(&prefix)));
            }
        }
        names.sort();
        names.dedup();
        names
    }
}

fn collect_files(root: &Path, dir: &Path, out: &mut Vec<String>) {
    let Ok(entries) = std::fs::read_dir(dir) else {
        return;
    };
    for entry in entries.flatten() {
        let path = entry.path();
        let Ok(file_type) = entry.file_type() else {
            continue;
        };
        if file_type.is_dir() {
            collect_files(root, &path, out);
        } else if file_type.is_file()
            && let Ok(relative) = path.strip_prefix(root)
        {
            out.push(normalize(&relative.to_string_lossy()));
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Write;

    fn temp_dir(tag: &str) -> PathBuf {
        let dir = std::env::temp_dir().join(format!("qf-vfs-{tag}-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        dir
    }

    fn write_pk3(path: &Path, files: &[(&str, &[u8])]) {
        let mut zip = zip::ZipWriter::new(File::create(path).unwrap());
        for (name, data) in files {
            zip.start_file(*name, zip::write::SimpleFileOptions::default())
                .unwrap();
            zip.write_all(data).unwrap();
        }
        zip.finish().unwrap();
    }

    #[test]
    fn later_archive_overrides_and_lookup_ignores_case() {
        let dir = temp_dir("override");
        write_pk3(&dir.join("a.pk3"), &[("sounds/x.ogg", b"old")]);
        write_pk3(&dir.join("b.pk3"), &[("Sounds/X.ogg", b"new")]);
        let mut vfs = Vfs::new();
        assert_eq!(vfs.mount_pk3_dir(&dir).unwrap(), 2);
        assert_eq!(vfs.read("SOUNDS/x.OGG").unwrap(), b"new");
        assert!(matches!(
            vfs.read("sounds/y.ogg"),
            Err(VfsError::NotFound(_))
        ));
        assert_eq!(vfs.list("sounds/"), vec!["sounds/x.ogg"]);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn loose_directory_mounted_last_overrides_archive() {
        let dir = temp_dir("loose");
        write_pk3(&dir.join("a.pk3"), &[("sounds/x.ogg", b"pk3")]);
        let loose = dir.join("loose");
        std::fs::create_dir_all(loose.join("sounds")).unwrap();
        std::fs::write(loose.join("sounds/x.ogg"), b"loose").unwrap();
        let mut vfs = Vfs::new();
        vfs.mount_pk3(&dir.join("a.pk3")).unwrap();
        vfs.mount_dir(&loose);
        assert_eq!(vfs.read("sounds/x.ogg").unwrap(), b"loose");
        assert!(vfs.read("../a.pk3").is_err());
        let _ = std::fs::remove_dir_all(&dir);
    }
}
