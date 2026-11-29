use std::fmt;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum BspError {
    Truncated {
        needed: usize,
        actual: usize,
    },
    BadMagic([u8; 4]),
    UnsupportedVersion {
        magic: String,
        version: i32,
    },
    UnsupportedLayout(String),
    LumpOutOfBounds {
        lump: &'static str,
        offset: i64,
        len: i64,
        file_len: usize,
    },
    BadLumpSize {
        lump: &'static str,
        len: usize,
        item_size: usize,
    },
    IndexOutOfRange {
        what: String,
        index: i64,
        limit: usize,
    },
    InvalidEntities(String),
    InvalidPlane {
        index: usize,
    },
    MissingCollisionTree,
    NodeCycle {
        index: usize,
    },
}

impl fmt::Display for BspError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{self:?}")
    }
}
impl std::error::Error for BspError {}
