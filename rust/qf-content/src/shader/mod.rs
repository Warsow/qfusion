//! Parsing for Quake 3-style `.shader` scripts in the Warsow/qfusion dialect.
//!
//! [`ShaderLib`](crate::shader::ShaderLib) lexes and expands the commonly implemented shader subset into plain
//! [`Shader`](crate::shader::Shader), [`Stage`](crate::shader::Stage), texture, blend, colour, alpha, and texture-coordinate records.
//! Shader names are normalized by replacing backslashes with `/` and lower-casing ASCII
//! characters.  The first definition of a normalized name wins; later duplicates do not
//! replace the original.
//!
//! The parser treats `//` and `/* ... */` comments as whitespace, supports quoted words,
//! top-level `template` blocks, `$1`-style template arguments, and a small set of shader
//! `if` conditions.  Unknown or unsupported directives are retained as warnings when
//! [`ShaderLib::warnings`](crate::shader::ShaderLib::warnings) is available, rather than being parser errors.  Deliberately
//! ignored directives are listed by [`IGNORED_SHADER_DIRECTIVES`](crate::shader::IGNORED_SHADER_DIRECTIVES),
//! [`IGNORED_SHADER_PREFIXES`](crate::shader::IGNORED_SHADER_PREFIXES), and [`IGNORED_STAGE_DIRECTIVES`](crate::shader::IGNORED_STAGE_DIRECTIVES).
//!
//! Stages describe CPU-side semantics only.  Time is expressed in seconds and is left to
//! the renderer for evaluation.  Values such as [`TcMod::Scroll`](crate::shader::TcMod::Scroll) and
//! [`TcMod::Rotate`](crate::shader::TcMod::Rotate) carry rates, while [`Waveform::eval`](crate::shader::Waveform::eval) evaluates periodic values.
//! This module does not load textures, allocate GPU resources, or convert data to
//! pipelines and bind groups.
//!
//! # Examples
//!
//! Parse a shader and inspect its first texture stage:
//!
//! ```
//! use qf_content::shader::{MapSource, ShaderLib};
//!
//! let mut lib = ShaderLib::new();
//! let script = r#"example/wall
//! {
//!     {
//!         map textures/example/wall.tga
//!         tcmod scroll 0.5 -0.25
//!     }
//! }"#;
//! assert_eq!(lib.parse_script(script, "example.shader"), 1);
//! let shader = lib.get("EXAMPLE/WALL").unwrap();
//! assert_eq!(
//!     shader.stages[0].map,
//!     MapSource::Image("textures/example/wall.tga".into())
//! );
//! ```

mod lexer;
mod library;
mod parse;
#[cfg(test)]
mod tests;
mod types;

pub use library::ShaderLib;
pub use parse::{IGNORED_SHADER_DIRECTIVES, IGNORED_SHADER_PREFIXES, IGNORED_STAGE_DIRECTIVES};
pub use types::{
    AlphaFunc, AlphaGen, Blend, BlendFactor, Cull, MapSource, RgbGen, Shader, SkyParms, Stage,
    SurfaceParms, TcGen, TcMod, WaveFunc, Waveform,
};
