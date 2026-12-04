//! Minimal virtual filesystem over pk3 (zip) archives and loose directories.
//!
//! Archive lookups use case-normalized names and `/` separators. Sources
//! mounted later override earlier ones, matching the legacy "last pk3 wins"
//! search order. A loose directory mounted after a PK3 source therefore
//! overrides that archive; a loose directory mounted before it does not.
//!
//! In pure mode, map/gameplay content is resolved only from explicitly allowed
//! PK3 archives. Client HUD content remains available from every source. Each
//! indexed name retains its mount history so filtering a later archive never
//! hides an earlier allowed copy.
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

use std::collections::{HashMap, HashSet};
use std::fmt;
use std::fs::File;
use std::io::{BufReader, Read, Seek, SeekFrom};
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
    Pk3 {
        archive: Mutex<ZipArchive<BufReader<File>>>,
        mounted_pak: usize,
    },
    Dir(PathBuf),
}

#[derive(Clone, Copy)]
struct Location {
    source: usize,
    /// Zip entry index; unused for directories.
    entry: usize,
}

/// Metadata for a successfully mounted PK3 archive.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct MountedPak {
    /// Basename of the mounted `.pk3` file (e.g. `"data0_21pure.pk3"`).
    pub pak_name: String,
    /// Full filesystem path of the mounted `.pk3`.
    pub path: PathBuf,
    /// Exact archive size in bytes on disk.
    pub size_bytes: u64,
    /// SHA-256 digest of the `.pk3` archive bytes.
    pub sha256: [u8; 32],
}

/// Append-only virtual filesystem over loose directories and PK3 ZIP archives.
///
/// Mounting order is significant. The latest eligible source containing a
/// normalized name supplies its contents. [`Vfs::mount_pk3_dir`] adds matching
/// archives in alphabetical file-name order. Index values retain every PK3
/// location in mount order, allowing pure-mode lookup to fall back to an older
/// allowed archive.
#[derive(Default)]
pub struct Vfs {
    sources: Vec<(String, Source)>,
    /// Every archive copy of a normalized entry, in source/entry mount order.
    index: HashMap<String, Vec<Location>>,
    mounted_paks: Vec<MountedPak>,
    /// `None` disables pure mode; `Some(empty)` enables it but allows no pak.
    allowed_sha256: Option<Vec<[u8; 32]>>,
}

fn normalize(name: &str) -> String {
    name.replace('\\', "/")
        .trim_start_matches('/')
        .to_lowercase()
}

fn is_pure_restricted(key: &str) -> bool {
    key.starts_with("maps/")
        || key.starts_with("models/")
        || key.starts_with("scripts/")
        || key.starts_with("textures/")
        || key.starts_with("sounds/")
        || key.starts_with("sound/")
        || (key.starts_with("gfx/") && !key.starts_with("gfx/hud/"))
}

impl Vfs {
    /// Creates an empty VFS with no mounted sources.
    ///
    /// Call [`Vfs::mount_pk3`], [`Vfs::mount_pk3_dir`], or [`Vfs::mount_dir`]
    /// to add content. Pure mode is disabled by default.
    pub fn new() -> Self {
        Self::default()
    }

    /// Opens a PK3 archive, hashes its exact on-disk bytes, and indexes every
    /// non-directory entry. The hash is computed with a bounded buffer; the same
    /// file handle is then rewound and used to initialize the ZIP archive.
    ///
    /// Mounting is atomic: source, entry history, and metadata are committed
    /// only after hashing, ZIP initialization, and indexing all succeed. Within
    /// one archive, the last entry with a duplicate normalized name wins.
    ///
    /// # Errors
    /// Returns [`VfsError::Io`] if the file cannot be opened, hashed, rewound,
    /// or resolved to a full path, or [`VfsError::Zip`] if the ZIP archive or
    /// any entry index cannot be read.
    pub fn mount_pk3(&mut self, path: &Path) -> Result<usize, VfsError> {
        profiling::scope!("Vfs::mount_pk3");
        tracing::debug!(path = %path.display(), "mounting PK3");

        let mut file = File::open(path)
            .map_err(|error| VfsError::Io(format!("{}: {error}", path.display())))?;
        let mut hasher = crate::sha256::Sha256::new();
        let mut size_bytes = 0u64;
        let mut buffer = [0u8; 64 * 1024];
        loop {
            let read = file
                .read(&mut buffer)
                .map_err(|error| VfsError::Io(format!("{}: {error}", path.display())))?;
            if read == 0 {
                break;
            }
            size_bytes = size_bytes.checked_add(read as u64).ok_or_else(|| {
                VfsError::Io(format!("{}: archive size exceeds u64", path.display()))
            })?;
            hasher.update(&buffer[..read]);
        }
        let sha256 = hasher.finalize();
        file.seek(SeekFrom::Start(0))
            .map_err(|error| VfsError::Io(format!("{}: {error}", path.display())))?;

        let full_path = path
            .canonicalize()
            .map_err(|error| VfsError::Io(format!("{}: {error}", path.display())))?;
        let pak_name = path
            .file_name()
            .unwrap_or_default()
            .to_string_lossy()
            .into_owned();

        let mut zip = ZipArchive::new(BufReader::new(file))
            .map_err(|error| VfsError::Zip(format!("{}: {error}", path.display())))?;
        let mut entries = Vec::new();
        for entry in 0..zip.len() {
            let indexed = zip
                .by_index_raw(entry)
                .map_err(|error| VfsError::Zip(format!("{}: {error}", path.display())))?;
            if !indexed.is_dir() {
                entries.push((normalize(indexed.name()), entry));
            }
        }

        let source = self.sources.len();
        let mounted_pak = self.mounted_paks.len();
        let count = entries.len();
        self.mounted_paks.push(MountedPak {
            pak_name,
            path: full_path.clone(),
            size_bytes,
            sha256,
        });
        self.sources.push((
            full_path.display().to_string(),
            Source::Pk3 {
                archive: Mutex::new(zip),
                mounted_pak,
            },
        ));
        for (key, entry) in entries {
            self.index
                .entry(key)
                .or_default()
                .push(Location { source, entry });
        }

        tracing::debug!(path = %full_path.display(), entries = count, "mounted PK3");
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
            .map_err(|error| VfsError::Io(format!("{}: {error}", dir.display())))?
            .filter_map(|entry| entry.ok().map(|entry| entry.path()))
            .filter(|path| {
                path.extension()
                    .is_some_and(|extension| extension.eq_ignore_ascii_case("pk3"))
            })
            .collect();
        paks.sort_by_key(|path| path.file_name().map(|name| name.to_ascii_lowercase()));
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

    /// Returns metadata for PK3 archives in mount order.
    pub fn mounted_paks(&self) -> &[MountedPak] {
        &self.mounted_paks
    }

    /// Finds the most recently mounted archive with `sha256`.
    ///
    /// When multiple mounted archives have identical digests, the latest mount
    /// is returned, matching source precedence.
    pub fn pak_by_sha256(&self, sha256: &[u8; 32]) -> Option<&MountedPak> {
        self.mounted_paks
            .iter()
            .rev()
            .find(|pak| &pak.sha256 == sha256)
    }

    /// Enables pure mode with the supplied allowed archive digests, or disables
    /// it when `None` is passed. An empty slice enables pure mode and allows no
    /// PK3 archives for restricted content.
    pub fn set_pure_paks(&mut self, allowed_sha256: Option<&[[u8; 32]]>) {
        self.allowed_sha256 = allowed_sha256.map(<[[u8; 32]]>::to_vec);
    }

    /// Reports whether pure-mode filtering is enabled.
    pub fn is_pure(&self) -> bool {
        self.allowed_sha256.is_some()
    }

    /// Reports whether a normalized name resolves through any eligible source.
    ///
    /// This method does not open a loose file or ZIP member. A `..` segment
    /// prevents a loose-directory match, although an indexed archive entry can
    /// still match. Eligibility and precedence are identical to [`Vfs::read`]
    /// and [`Vfs::list`].
    pub fn exists(&self, name: &str) -> bool {
        self.resolve(&normalize(name)).is_some()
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
            .find_map(|(source, (_, mounted))| match mounted {
                Source::Dir(root) => {
                    let path = root.join(key);
                    path.is_file().then_some((source, path))
                }
                Source::Pk3 { .. } => None,
            })
    }

    fn latest_pk3_hit(&self, key: &str, allowed_sha256: Option<&[[u8; 32]]>) -> Option<Location> {
        let locations = self.index.get(key)?;
        match allowed_sha256 {
            None => locations.iter().rev().copied().next(),
            Some(allowed) => locations
                .iter()
                .copied()
                .filter_map(|location| {
                    let Source::Pk3 { mounted_pak, .. } = &self.sources[location.source].1 else {
                        return None;
                    };
                    let digest = self.mounted_paks[*mounted_pak].sha256;
                    allowed
                        .iter()
                        .rposition(|candidate| candidate == &digest)
                        .map(|precedence| (precedence, location.source, location))
                })
                .max_by_key(|(precedence, source, _)| (*precedence, *source))
                .map(|(_, _, location)| location),
        }
    }
    /// Resolves one normalized name using the shared eligibility and precedence
    /// rules used by `exists`, `read`, and `list`.
    fn resolve(&self, key: &str) -> Option<Resolved> {
        if let Some(allowed) = &self.allowed_sha256
            && is_pure_restricted(key)
        {
            return self.latest_pk3_hit(key, Some(allowed)).map(Resolved::Pk3);
        }

        let pk3 = self.latest_pk3_hit(key, None);
        let loose = self.loose_hit(key);
        match (pk3, loose) {
            (Some(location), Some((source, path))) if source > location.source => {
                Some(Resolved::Dir(path))
            }
            (Some(location), _) => Some(Resolved::Pk3(location)),
            (None, Some((_, path))) => Some(Resolved::Dir(path)),
            (None, None) => None,
        }
    }

    /// Reads the highest-precedence eligible entry with the supplied name.
    ///
    /// # Errors
    /// Returns [`VfsError::NotFound`] if no eligible source contains the name.
    /// [`VfsError::Io`] covers loose-file read failures, and [`VfsError::Zip`]
    /// covers ZIP-member read failures.
    pub fn read(&self, name: &str) -> Result<Vec<u8>, VfsError> {
        let key = normalize(name);
        match self
            .resolve(&key)
            .ok_or_else(|| VfsError::NotFound(name.to_string()))?
        {
            Resolved::Dir(path) => std::fs::read(&path)
                .map_err(|error| VfsError::Io(format!("{}: {error}", path.display()))),
            Resolved::Pk3(location) => {
                let Source::Pk3 { archive, .. } = &self.sources[location.source].1 else {
                    return Err(VfsError::NotFound(name.to_string()));
                };
                let mut archive = archive.lock().unwrap_or_else(|error| error.into_inner());
                let mut file = archive
                    .by_index(location.entry)
                    .map_err(|error| VfsError::Zip(format!("{name}: {error}")))?;
                let mut data = Vec::new();
                file.read_to_end(&mut data)
                    .map_err(|error| VfsError::Io(format!("{name}: {error}")))?;
                Ok(data)
            }
        }
    }

    /// Lists normalized names below `prefix` that resolve through an eligible
    /// source. Names are sorted and deduplicated; each name is checked with the
    /// same per-name eligibility and precedence rules as [`Vfs::exists`].
    /// Loose directories are scanned recursively at call time; unreadable
    /// directories and entries are omitted.
    pub fn list(&self, prefix: &str) -> Vec<String> {
        let prefix = normalize(prefix);
        let mut candidates: HashSet<String> = self
            .index
            .keys()
            .filter(|name| name.starts_with(&prefix))
            .cloned()
            .collect();
        for (_, source) in &self.sources {
            if let Source::Dir(root) = source {
                let mut files = Vec::new();
                collect_files(root, root, &mut files);
                candidates.extend(files.into_iter().filter(|name| name.starts_with(&prefix)));
            }
        }

        let mut names: Vec<String> = candidates
            .into_iter()
            .filter(|name| self.resolve(name).is_some())
            .collect();
        names.sort();
        names
    }
}

enum Resolved {
    Pk3(Location),
    Dir(PathBuf),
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
    use crate::sha256::sha256_bytes;
    use std::io::Write;

    fn temp_dir(tag: &str) -> PathBuf {
        let target = std::env::var_os("CARGO_TARGET_DIR")
            .map(PathBuf::from)
            .unwrap_or_else(|| PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../target"));
        let dir = target
            .join("vfs-test-fixtures")
            .join(format!("{tag}-{}", std::process::id()));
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

    #[test]
    fn mount_metadata_hashes_the_exact_archive_and_lookup_is_deterministic() {
        let dir = temp_dir("metadata");
        let path = dir.join("content.pk3");
        write_pk3(&path, &[("maps/test.bsp", b"map bytes")]);
        let bytes = std::fs::read(&path).unwrap();
        let digest = sha256_bytes(&bytes);
        let mut vfs = Vfs::new();

        assert_eq!(vfs.mount_pk3(&path).unwrap(), 1);
        let pak = &vfs.mounted_paks()[0];
        assert_eq!(pak.pak_name, "content.pk3");
        assert_eq!(pak.path, path.canonicalize().unwrap());
        assert_eq!(pak.size_bytes, bytes.len() as u64);
        assert_eq!(pak.sha256, digest);
        assert_eq!(vfs.pak_by_sha256(&digest), Some(pak));
        assert_eq!(vfs.pak_by_sha256(&[0; 32]), None);

        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn pure_manifest_order_selects_the_active_map_with_duplicate_basenames() {
        let dir = temp_dir("map-manifest-order");
        let earlier_dir = dir.join("earlier");
        let selected_dir = dir.join("selected");
        std::fs::create_dir_all(&earlier_dir).unwrap();
        std::fs::create_dir_all(&selected_dir).unwrap();
        let earlier_path = earlier_dir.join("arena.pk3");
        let selected_path = selected_dir.join("ARENA.PK3");
        write_pk3(&earlier_path, &[("maps/arena.bsp", b"earlier map bytes")]);
        write_pk3(&selected_path, &[("maps/arena.bsp", b"selected map bytes")]);
        let earlier_sha = sha256_bytes(&std::fs::read(&earlier_path).unwrap());
        let selected_sha = sha256_bytes(&std::fs::read(&selected_path).unwrap());

        let mut vfs = Vfs::new();
        vfs.mount_pk3(&earlier_path).unwrap();
        vfs.mount_pk3(&selected_path).unwrap();
        assert_eq!(vfs.read("maps/arena.bsp").unwrap(), b"selected map bytes");

        vfs.set_pure_paks(Some(&[earlier_sha, selected_sha]));
        let active_bytes = vfs.read("maps/arena.bsp").unwrap();
        assert_eq!(active_bytes, b"selected map bytes");
        assert_eq!(
            sha256_bytes(&active_bytes),
            sha256_bytes(b"selected map bytes")
        );

        vfs.set_pure_paks(Some(&[selected_sha, earlier_sha]));
        assert_eq!(vfs.read("maps/arena.bsp").unwrap(), b"earlier map bytes");
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn pure_restriction_falls_back_to_latest_eligible_archive_and_ignores_loose_files() {
        let dir = temp_dir("pure-fallback");
        let allowed_path = dir.join("allowed.pk3");
        let blocked_path = dir.join("blocked.pk3");
        write_pk3(&allowed_path, &[("maps/arena.bsp", b"allowed")]);
        write_pk3(&blocked_path, &[("MAPS\\ARENA.BSP", b"blocked")]);
        let allowed_digest = sha256_bytes(&std::fs::read(&allowed_path).unwrap());
        let blocked_digest = sha256_bytes(&std::fs::read(&blocked_path).unwrap());
        let loose = dir.join("loose");
        std::fs::create_dir_all(loose.join("maps")).unwrap();
        std::fs::write(loose.join("maps/arena.bsp"), b"loose").unwrap();

        let mut vfs = Vfs::new();
        vfs.mount_pk3(&allowed_path).unwrap();
        vfs.mount_dir(&loose);
        vfs.mount_pk3(&blocked_path).unwrap();
        vfs.set_pure_paks(Some(&[allowed_digest]));

        assert!(vfs.is_pure());
        assert!(vfs.exists("\\MAPS\\ARENA.BSP"));
        assert_eq!(vfs.read("/Maps/Arena.bsp").unwrap(), b"allowed");
        assert_eq!(vfs.list("MAPS/"), vec!["maps/arena.bsp"]);

        vfs.set_pure_paks(Some(&[blocked_digest, allowed_digest]));
        assert_eq!(vfs.read("maps/arena.bsp").unwrap(), b"allowed");
        vfs.set_pure_paks(Some(&[allowed_digest, blocked_digest]));
        assert_eq!(vfs.read("maps/arena.bsp").unwrap(), b"blocked");

        vfs.set_pure_paks(Some(&[]));
        assert!(!vfs.exists("maps/arena.bsp"));
        assert!(matches!(
            vfs.read("maps/arena.bsp"),
            Err(VfsError::NotFound(_))
        ));
        assert!(vfs.list("maps/").is_empty());

        vfs.set_pure_paks(None);
        assert!(!vfs.is_pure());
        assert_eq!(vfs.read("maps/arena.bsp").unwrap(), b"blocked");
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn pure_mode_filters_each_restricted_category_but_preserves_client_hud_content() {
        let dir = temp_dir("pure-categories");
        let loose = dir.join("loose");
        let names = [
            "maps/a.bsp",
            "models/a.md3",
            "scripts/a.shader",
            "textures/a.tga",
            "sounds/a.ogg",
            "sound/a.ogg",
            "gfx/a.tga",
            "gfx/hud/a.tga",
            "huds/a.hud",
        ];
        for name in names {
            let path = loose.join(name);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, b"loose").unwrap();
        }
        let mut vfs = Vfs::new();
        vfs.mount_dir(&loose);
        vfs.set_pure_paks(Some(&[]));

        for name in [
            "Maps\\A.BSP",
            "models/a.md3",
            "scripts/a.shader",
            "textures/a.tga",
            "sounds/a.ogg",
            "sound/a.ogg",
            "gfx/a.tga",
        ] {
            assert!(!vfs.exists(name), "{name} must be pure-restricted");
            assert!(matches!(vfs.read(name), Err(VfsError::NotFound(_))));
        }
        for name in ["gfx/hud/a.tga", "huds/a.hud"] {
            assert!(vfs.exists(name));
            assert_eq!(vfs.read(name).unwrap(), b"loose");
        }
        assert_eq!(vfs.list(""), vec!["gfx/hud/a.tga", "huds/a.hud"]);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn failed_archive_mount_does_not_change_sources_or_pak_metadata() {
        let dir = temp_dir("failed-mount");
        let invalid = dir.join("invalid.pk3");
        std::fs::write(&invalid, b"not a zip archive").unwrap();
        let mut vfs = Vfs::new();
        vfs.mount_dir(&dir);

        assert!(matches!(vfs.mount_pk3(&invalid), Err(VfsError::Zip(_))));
        assert!(vfs.mounted_paks().is_empty());
        assert!(!vfs.exists("maps/arena.bsp"));
        let _ = std::fs::remove_dir_all(&dir);
    }
}
