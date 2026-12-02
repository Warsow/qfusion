//! CPU-side loading and parsing for Warsow/QFusion game content.
//!
//! `qf-content` separates archive and loose-file discovery from GPU ownership.
//! Parsers and CPU model/image representations live here, while renderers keep
//! the resulting GPU resources. The crate covers BSP and entity data, HUD scripts,
//! shaders, images, skins, MD3/IQM models, item definitions, and virtual filesystem
//! access.
//!
//! # Source precedence
//! A [`vfs::Vfs`] is populated by mounting PK3 archives and loose directories.
//! Names are normalized to forward slashes and compared case-insensitively. Mount
//! order defines precedence: later mounts override earlier mounts for the same
//! name. `mount_pk3_dir` adds `*.pk3` files alphabetically, in the legacy last-pak-wins
//! order. Loose directories are searched in reverse mount order, so a loose directory
//! mounted after PK3 sources overrides those archives.
//! Pure VFS lookup can restrict map/gameplay content to PK3 archives selected by
//! their SHA-256 digest while leaving client HUD assets available from any source.
//!
//! # Asset lookup
//! [`assets::AssetManager`] combines the VFS with parsed shader, image, skin, and
//! model caches. Mounting new content invalidates those caches. Image lookup accepts
//! shader-style names with or without extensions and tries `tga`, `jpg`, `png`, then
//! `ktx` for extensionless names. The stock path helpers in [`assets::paths`] provide
//! canonical game asset names; [`assets::stock_asset_references`] describes the
//! built-in asset set.
//!
//! # Examples
//! Resolve a known item and derive an armor tier without loading external files:
//! ```rust
//! use qf_content::items::{armor_tag_for_count, item_by_hud_name};
//!
//! let rocket = item_by_hud_name("ITEM_ROCKET_LAUNCHER").unwrap();
//! assert_eq!(rocket.tag, qf_content::items::WEAP_ROCKETLAUNCHER);
//!
//! assert_eq!(armor_tag_for_count(49.0), qf_content::items::ARMOR_SHARD);
//! assert_eq!(armor_tag_for_count(100.0), qf_content::items::ARMOR_YA);
//! ```
//!
//! Create a CPU image and inspect a generated mip chain:
//! ```rust
//! use qf_content::image::Rgba8Image;
//!
//! let image = Rgba8Image::solid([12, 34, 56, 255]);
//! assert_eq!((image.width, image.height), (1, 1));
//! assert_eq!(image.pixels, [12, 34, 56, 255]);
//! assert_eq!(image.mip_chain().len(), 1);
//! ```

/// Shared CPU-side asset discovery, loading, and stock path definitions.
pub mod assets;
/// BSP format, entity, collision, lightgrid, lightmap, and mesh APIs.
pub mod bsp;
/// HUD source parsing and evaluation.
pub mod hud;
/// GPU-independent image lookup, decoding, and mip generation.
pub mod image;
/// IQM format parsing and CPU baking.
pub mod iqm;
/// Network item tags and the default item catalogue.
pub mod items;
/// Map format flags and maps.
pub mod map;
/// Legacy MD3 model parsing.
pub mod md3;
/// Pure-Rust SHA-256 hashing and hexadecimal digest helpers.
pub mod sha256;
/// Shader source parsing and shader-library resolution.
pub mod shader;
/// Legacy `.skin` mesh/material parsing.
pub mod skin;
/// Virtual filesystem over PK3 archives and loose directories.
pub mod vfs;
