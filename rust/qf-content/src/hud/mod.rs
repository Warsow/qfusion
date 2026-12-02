//! Parsing and evaluation support for Warsow-style HUD scripts.
//!
//! A HUD script is read in several stages:
//!
//! 1. Normal callers use [`crate::hud::parse_hud_script`] or
//!    [`crate::hud::load_hud_script`].  The public
//!    entry points invoke the private lexer, which separates comments, quoted
//!    text, words, commas, operators, and newline boundaries.
//! 2. [`crate::hud::preprocess`] resolves includes and combines the included text before
//!    [`crate::hud::parser`] builds a [`crate::hud::HudProgram`].
//! 3. [`crate::hud::ast`] contains the resulting statements and right-associated numeric
//!    expression tree.
//! 4. [`crate::hud::eval`] resolves the expression nodes at runtime through
//!    [`crate::hud::HudStatProvider`].
//!
//! Parser diagnostics are collected in [`crate::hud::HudProgram::warnings`], not returned
//! as an error.  Unknown commands and references become warnings; expression
//! values that cannot be resolved are commonly represented as zero.  A loader
//! error is only reported when a required root script or an I/O operation fails:
//! [`crate::hud::HudError::NotFound`] and [`crate::hud::HudError::Io`] describe that smaller class of
//! failures.  Include problems are deliberately non-fatal and remain in
//! `warnings`.
//!
//! Source lines start at 1.  Warnings generally use `source:line: message`
//! where `source` is the script name or normalized root path supplied by the
//! loader. Included line coordinates follow the included file's own text;
//! missing-include warnings identify the including file, while cycle and depth
//! warnings identify the path being expanded. The AST itself does not retain
//! per-node source coordinates.
//!
//! # Example
//! Parse a script, evaluate a numeric reference, and inspect an `if` body:
//! ```rust
//! use qf_content::hud::{
//!     HudStat, HudStatProvider, HudStmt, parse_hud_script,
//! };
//!
//! #[derive(Default)]
//! struct Status {
//!     health: f32,
//! }
//!
//! impl HudStatProvider for Status {
//!     fn stat(&self, stat: HudStat) -> f32 {
//!         match stat {
//!             HudStat::Health => self.health,
//!             _ => 0.0,
//!         }
//!     }
//! }
//!
//! let program = parse_hud_script(
//!     "status",
//!     "if %HEALTH >= 50\ndrawString \"healthy\"\nendif\n",
//! );
//! assert!(program.warnings.is_empty());
//! assert_eq!(program.precached_images, Vec::<String>::new());
//! let HudStmt::If { cond, negated, body } = &program.statements[0] else {
//!     panic!("expected an if statement");
//! };
//! assert!(!negated);
//! assert_eq!(cond.eval(&Status { health: 75.0 }), 1.0);
//! assert!(matches!(&body[0], HudStmt::DrawString(text) if text == "healthy"));
//! ```

/// The HUD abstract-syntax-tree types and their numeric expression operators.
pub mod ast;
/// Numeric HUD constants and named runtime-stat lookup.
pub mod constants;
/// Evaluation of parsed numeric expressions.
pub mod eval;
mod lexer;
/// Parsing of lexed HUD tokens into a structured [`crate::hud::HudProgram`].
pub mod parser;
/// Script-name normalization, virtual-filesystem loading, include expansion,
/// lexing entry points, and script listing.
pub mod preprocess;

pub use ast::{BinOp, FontSizeArg, HudProgram, HudStmt, NumExpr, StrOrExpr};
pub use constants::HudStat;
pub use eval::HudStatProvider;
pub use preprocess::{
    HudError, list_hud_scripts, load_hud_script, normalize_hud_name, parse_hud_script,
};
