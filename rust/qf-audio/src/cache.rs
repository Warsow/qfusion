//! Content lookup and decoded-sound caching.
//!
//! [`crate::cache::SoundCache`] normalizes names before caching, tries the legacy WAV/OGG candidate
//! names, and decodes the first readable file. Successful decoded buffers are stored
//! as `Arc` values and can be shared by both the cache and the voices that play them.
//! Both successful results and failures are memoized: a missing or undecodable sound
//! remains an error for every later request instead of being retried or silently
//! converted into a fallback.
//!
//! [`crate::cache::SoundSource::read`] is deliberately small: implementers can return bytes from a
//! virtual filesystem, an asset manager, or an in-memory test source. The cache owns
//! all loading policy, including candidate-name construction and decode dispatch.
//! [`crate::cache::candidate_paths`] does not probe the source; [`crate::cache::SoundCache::get`] does.
//!
//! # Failure contracts
//!
//! A missing asset produces [`crate::cache::SoundError::NotFound`] with every path that was tried.
//! If a path exists but its WAV or Ogg data is malformed or unsupported,
//! [`crate::cache::SoundError::Decode`] is returned immediately. The cache does not try a later
//! container after a decode failure, since a readable but bad file is a content
//! problem rather than a missing-file result.

use std::collections::HashMap;
use std::fmt;
use std::sync::Arc;

use qf_content::assets::{AssetManager, paths};
use qf_content::vfs::Vfs;

use crate::decode::{self, DecodeError};
use crate::mixer::Buffer;

/// Where sound files come from.
pub trait SoundSource {
    /// Returns the bytes stored at `path`, or `None` if the path is unavailable.
    ///
    /// Implementations should not perform caching or decoding. Return `None` for
    /// both an absent path and source-level read failure; [`SoundError`] records
    /// the lookup paths tried by the cache rather than implementation-specific I/O
    /// details.
    fn read(&self, path: &str) -> Option<Vec<u8>>;
}

impl SoundSource for Vfs {
    fn read(&self, path: &str) -> Option<Vec<u8>> {
        Vfs::read(self, path).ok()
    }
}

impl SoundSource for Arc<AssetManager> {
    fn read(&self, path: &str) -> Option<Vec<u8>> {
        AssetManager::read(self, path).ok()
    }
}

/// Error encountered while locating or decoding a named sound asset.
///
/// [`Self::NotFound`] means none of the candidate paths returned bytes.
/// [`Self::Decode`] means the first readable candidate could not be decoded,
/// and the cache stops lookup for that request.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum SoundError {
    /// No candidate path returned bytes from the source.
    NotFound {
        /// The name passed to [`SoundCache::get`].
        name: String,
        /// Candidate asset paths attempted from that name.
        tried: Vec<String>,
    },
    /// A candidate path was readable, but its contents could not be decoded.
    Decode {
        /// Candidate path whose bytes failed decoding.
        path: String,
        /// Container-specific decoding failure.
        error: DecodeError,
    },
}

impl fmt::Display for SoundError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::NotFound { name, tried } => {
                write!(f, "sound {name} not found (tried {})", tried.join(", "))
            }
            Self::Decode { path, error } => write!(f, "cannot decode {path}: {error}"),
        }
    }
}

impl std::error::Error for SoundError {}

/// Candidate files for a legacy sound name: an explicit extension is tried first and then
/// the other supported container (maps reference `.wav` names that ship as `.ogg`); a name
/// without extension tries `.ogg` before `.wav`.
///
/// The function only normalizes and constructs paths. It does not access a filesystem
/// or check whether a candidate exists.
///
/// # Device-free example
///
/// ```
/// use qf_audio::cache::candidate_paths;
///
/// assert_eq!(
///     candidate_paths("Sounds/B"),
///     ["sounds/b.ogg", "sounds/b.wav"],
/// );
/// assert_eq!(
///     candidate_paths("sounds/a.wav"),
///     ["sounds/a.wav", "sounds/a.ogg"],
/// );
/// ```
pub fn candidate_paths(name: &str) -> Vec<String> {
    paths::sound_candidates(name)
}

/// An in-memory cache of decoded sounds for a [`SoundSource`].
///
/// Keys are normalized with trim and ASCII lowercase operations before lookup.
/// `len` counts only successful loaded buffers; a `NotFound` or `Decode` entry is
/// retained as a memoized failure but does not increase the length.
///
/// The cache is neither a renderer nor a mixer. It is owned by the game/control
/// side and is intended to be used with one thread; it has no internal lock or
/// synchronization.
pub struct SoundCache<S> {
    source: S,
    loaded: HashMap<String, Result<Arc<Buffer>, SoundError>>,
}

impl<S: SoundSource> SoundCache<S> {
    /// Creates an empty cache that reads through `source`.
    ///
    /// This method does not read or decode anything. Entries are populated lazily
    /// on the first successful or failing call to [`Self::get`].
    pub fn new(source: S) -> Self {
        Self {
            source,
            loaded: HashMap::new(),
        }
    }

    /// Returns the source used for asset reads.
    pub fn source(&self) -> &S {
        &self.source
    }

    /// Loads, decodes, and caches `name`.
    ///
    /// The lookup key is the trimmed, ASCII-lowercased name. An explicit extension
    /// is tried first, followed by the alternate supported container for that
    /// basename. Names without an extension try `.ogg` before `.wav`.
    ///
    /// Successful and failed loads are both memoized. Repeated successful calls
    /// return cloned `Arc`s for the same buffer; repeated failures return cloned
    /// [`SoundError`] values. The cache therefore retains one successful buffer
    /// independently of any mixer voice.
    ///
    /// # Errors
    ///
    /// Returns [`SoundError::NotFound`] if none of the candidate paths are readable,
    /// or [`SoundError::Decode`] if the first readable candidate cannot be decoded.
    /// Decode errors stop lookup; a later candidate is not tried as a substitute.
    ///
    /// # Device-free example
    ///
    /// ```
    /// use qf_audio::cache::{SoundCache, SoundError, SoundSource};
    ///
    /// struct EmptySource;
    ///
    /// impl SoundSource for EmptySource {
    ///     fn read(&self, _path: &str) -> Option<Vec<u8>> {
    ///         None
    ///     }
    /// }
    ///
    /// let mut cache = SoundCache::new(EmptySource);
    /// let error = cache.get("sounds/missing").unwrap_err();
    /// assert!(matches!(error, SoundError::NotFound { .. }));
    /// assert_eq!(cache.len(), 0);
    /// ```
    pub fn get(&mut self, name: &str) -> Result<Arc<Buffer>, SoundError> {
        profiling::scope!("qf_audio::cache_get");
        let key = name.trim().to_ascii_lowercase();
        if let Some(entry) = self.loaded.get(&key) {
            return entry.clone();
        }
        let result = self.load(name);
        self.loaded.insert(key, result.clone());
        result
    }

    fn load(&self, name: &str) -> Result<Arc<Buffer>, SoundError> {
        let tried = candidate_paths(name);
        for path in &tried {
            let Some(data) = self.source.read(path) else {
                continue;
            };
            let pcm = decode::decode(&data).map_err(|error| SoundError::Decode {
                path: path.clone(),
                error,
            })?;
            return Ok(Arc::new(Buffer {
                name: path.clone(),
                sample_rate: pcm.sample_rate,
                channels: pcm.channels,
                samples: pcm.samples.into(),
            }));
        }
        Err(SoundError::NotFound {
            name: name.to_string(),
            tried,
        })
    }

    /// Returns the number of successfully decoded buffers retained by this cache.
    ///
    /// Memoized missing or corrupt entries are not counted.
    pub fn len(&self) -> usize {
        self.loaded.values().filter(|r| r.is_ok()).count()
    }

    /// Reports whether no successful decoded buffer is retained.
    ///
    /// This is equivalent to [`Self::len`] being zero. Memoized failures do not
    /// make the cache non-empty.
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::decode::tests::make_wav;
    use std::cell::Cell;
    use std::collections::HashMap;

    #[derive(Default)]
    pub(crate) struct MemorySource {
        pub files: HashMap<String, Vec<u8>>,
        pub reads: Cell<usize>,
    }

    impl SoundSource for MemorySource {
        fn read(&self, path: &str) -> Option<Vec<u8>> {
            self.reads.set(self.reads.get() + 1);
            self.files.get(path).cloned()
        }
    }

    #[test]
    fn candidates_cover_both_containers() {
        assert_eq!(
            candidate_paths("sounds/a/b.wav"),
            ["sounds/a/b.wav", "sounds/a/b.ogg"]
        );
        assert_eq!(
            candidate_paths("Sounds/B"),
            ["sounds/b.ogg", "sounds/b.wav"]
        );
        assert_eq!(candidate_paths("/x.OGG"), ["x.ogg", "x.wav"]);
    }

    #[test]
    fn caches_loaded_sounds() {
        let mut src = MemorySource::default();
        src.files
            .insert("sounds/a.wav".into(), make_wav(8000, 1, &[1, 2, 3]));
        let mut cache = SoundCache::new(src);
        let a = cache.get("sounds/a").unwrap();
        let b = cache.get("SOUNDS/A").unwrap();
        assert!(Arc::ptr_eq(&a, &b));
        assert_eq!(cache.source().reads.get(), 2, "ogg miss then wav hit, once");
        assert_eq!(
            (a.name.as_str(), a.frames(), cache.len()),
            ("sounds/a.wav", 3, 1)
        );
    }

    #[test]
    fn missing_sound_is_an_error_every_time() {
        let mut cache = SoundCache::new(MemorySource::default());
        for _ in 0..2 {
            let err = cache.get("sounds/none").unwrap_err();
            assert!(matches!(err, SoundError::NotFound { .. }));
            assert!(err.to_string().contains("sounds/none.ogg"));
        }
    }

    #[test]
    fn corrupt_file_is_a_decode_error_not_a_fallback() {
        let mut src = MemorySource::default();
        src.files
            .insert("sounds/bad.ogg".into(), b"garbage!".to_vec());
        src.files
            .insert("sounds/bad.wav".into(), make_wav(8000, 1, &[1]));
        let mut cache = SoundCache::new(src);
        assert!(matches!(
            cache.get("sounds/bad.ogg"),
            Err(SoundError::Decode { .. })
        ));
    }
}
