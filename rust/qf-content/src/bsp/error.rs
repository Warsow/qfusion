//! Errors produced by BSP headers, lump layout, record ranges, and validation.

use std::fmt;

/// A failure returned while decoding or validating a BSP file.
///
/// The enum distinguishes short input and unsupported layouts from corrupt
/// lump sizes and invalid collision indexes.  The variants preserve exact
/// observed offsets, lengths, and limits where they are available.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum BspError {
    /// The file or lump header is shorter than the byte count needed by the parser.
    Truncated {
        /// Byte count required for the requested header or lump structure.
        needed: usize,
        /// Byte count actually present.
        actual: usize,
    },
    /// The first four bytes are not `IBSP`, `FBSP`, or `RBSP`.
    BadMagic([u8; 4]),
    /// The magic is known but its numeric version is outside the supported set.
    UnsupportedVersion {
        /// Decoded four-byte magic string.
        magic: String,
        /// Little-endian version integer.
        version: i32,
    },
    /// A known magic uses a layout that this reader intentionally does not decode.
    UnsupportedLayout(String),
    /// One lump has a negative or out-of-file byte range.
    LumpOutOfBounds {
        /// Stable lump name from [`crate::bsp::LUMP_NAMES`].
        lump: &'static str,
        /// Signed lump offset read from the header.
        offset: i64,
        /// Signed lump byte length read from the header.
        len: i64,
        /// Total byte length of the BSP input.
        file_len: usize,
    },
    /// A lump length is not an exact multiple of its decoded record size.
    BadLumpSize {
        /// Stable lump name from [`crate::bsp::LUMP_NAMES`].
        lump: &'static str,
        /// Lump byte length.
        len: usize,
        /// Required byte size of one decoded record.
        item_size: usize,
    },
    /// A decoded face, model, node, brush, or leaf range indexes outside its table.
    IndexOutOfRange {
        /// Name of the field or range that failed validation.
        what: String,
        /// Observed offending index or end index.
        index: i64,
        /// Exclusive upper limit for the corresponding table.
        limit: usize,
    },
    /// The entity lump is syntactically malformed.
    InvalidEntities(String),
    /// A plane has a non-finite value or an all-zero normal.
    InvalidPlane {
        /// Index into the decoded plane array.
        index: usize,
    },
    /// Collision records exist but the BSP has no collision node root.
    MissingCollisionTree,
    /// The collision node graph contains a cycle reachable from a root.
    NodeCycle {
        /// Node index where the repeated cycle edge was detected.
        index: usize,
    },
}

impl fmt::Display for BspError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{self:?}")
    }
}
impl std::error::Error for BspError {}
