//! `.shader` script parser (Quake 3 / qfusion dialect).
//!
//! Semantics follow the legacy renderer (`source/client/renderer/shader.cpp`). Only the
//! commonly used subset is interpreted; everything else is skipped without error so that
//! stock Warsow scripts load. The module is GPU-free: it produces plain data that the
//! client turns into pipelines and bind groups.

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
