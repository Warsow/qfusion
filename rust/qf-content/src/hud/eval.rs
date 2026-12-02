//! Evaluation of numeric HUD expressions.
//!
//! A [`crate::hud::NumExpr`] has no provider of its own; it calls
//! [`crate::hud::HudStatProvider::stat`] whenever it encounters
//! [`crate::hud::NumExpr::Stat`].  Literals and constants are returned directly,
//! and binary nodes evaluate their left and right subtrees recursively.
//!
//! The evaluator preserves the language's numeric model: comparisons and
//! logical operations produce `1.0` or `0.0`, division by exactly `0.0`
//! produces `0.0`, and bitwise operations use `i32` conversions.  Both operands
//! are evaluated before a binary operation is selected.
//!
//! # Example
//! ```rust
//! use qf_content::hud::{
//!     BinOp, HudStat, HudStatProvider, NumExpr,
//! };
//!
//! struct MockStats { speed: f32 }
//! impl HudStatProvider for MockStats {
//!     fn stat(&self, stat: HudStat) -> f32 {
//!         match stat {
//!             HudStat::Speed => self.speed,
//!             _ => 0.0,
//!         }
//!     }
//! }
//!
//! let expression = NumExpr::Binary(
//!     BinOp::Mul,
//!     Box::new(NumExpr::Stat(HudStat::Speed)),
//!     Box::new(NumExpr::Literal(2.0)),
//! );
//! assert_eq!(expression.eval(&MockStats { speed: 12.0 }), 24.0);
//!
//! let divide_by_zero = NumExpr::Binary(
//!     BinOp::Div,
//!     Box::new(NumExpr::Literal(10.0)),
//!     Box::new(NumExpr::Literal(0.0)),
//! );
//! assert_eq!(divide_by_zero.eval(&MockStats { speed: 0.0 }), 0.0);
//! ```

use crate::hud::HudStat;
use crate::hud::ast::{BinOp, NumExpr};

/// Supplies runtime values for named [`crate::hud::HudStat`] nodes.
///
/// Implementations return the provider's current value for each requested stat.
/// The evaluator does not specify a default for unknown variants; implementations
/// commonly return `0.0` for variants they do not model.
pub trait HudStatProvider {
    /// Returns the provider's current numeric value for `stat`.
    ///
    /// Values may change between evaluations.  A provider is responsible for
    /// mapping the stat to game state, and may return `0.0` for unsupported
    /// stats.
    fn stat(&self, stat: HudStat) -> f32;
}

impl NumExpr {
    /// Evaluates this expression against `provider`.
    ///
    /// Literal and [`crate::hud::NumExpr::Constant`] nodes ignore `provider`.
    /// [`crate::hud::NumExpr::Stat`] nodes delegate to
    /// [`crate::hud::HudStatProvider::stat`].
    /// Comparison and logical operations return `1.0` for true and `0.0` for
    /// false.  [`crate::hud::BinOp::Div`] returns `0.0` when the right operand is exactly
    /// `0.0`; otherwise it performs ordinary `f32` division.  The bitwise
    /// operators first convert both operands to `i32` and convert the result
    /// back to `f32`.
    pub fn eval(&self, provider: &dyn HudStatProvider) -> f32 {
        match self {
            Self::Literal(value) | Self::Constant(value) => *value,
            Self::Stat(stat) => provider.stat(*stat),
            Self::Binary(op, left, right) => {
                let left = left.eval(provider);
                let right = right.eval(provider);
                match op {
                    BinOp::Add => left + right,
                    BinOp::Sub => left - right,
                    BinOp::Mul => left * right,
                    BinOp::Div => {
                        if right == 0.0 {
                            0.0
                        } else {
                            left / right
                        }
                    }
                    BinOp::BitAnd => ((left as i32) & (right as i32)) as f32,
                    BinOp::BitOr => ((left as i32) | (right as i32)) as f32,
                    BinOp::BitXor => ((left as i32) ^ (right as i32)) as f32,
                    BinOp::Eq => (left == right) as i32 as f32,
                    BinOp::Ne => (left != right) as i32 as f32,
                    BinOp::Gt => (left > right) as i32 as f32,
                    BinOp::Ge => (left >= right) as i32 as f32,
                    BinOp::Lt => (left < right) as i32 as f32,
                    BinOp::Le => (left <= right) as i32 as f32,
                    BinOp::And => (left != 0.0 && right != 0.0) as i32 as f32,
                    BinOp::Or => (left != 0.0 || right != 0.0) as i32 as f32,
                }
            }
        }
    }
}
