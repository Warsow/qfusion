//! Shared, CPU-side asset discovery and loading.
//!
//! GPU resources intentionally remain owned by renderers. This manager centralizes
//! source precedence, stock paths, parsed content, and cacheable load failures.

mod catalog;
pub mod entity_models;
mod manager;
pub mod paths;

pub use catalog::{AssetKind, AssetReference, EntityModelReference, stock_asset_references};
pub use manager::{AssetError, AssetManager, StaticModel};

#[cfg(test)]
mod tests;
