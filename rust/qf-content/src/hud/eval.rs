use crate::hud::HudStat;
use crate::hud::ast::{BinOp, NumExpr};

pub trait HudStatProvider {
    fn stat(&self, stat: HudStat) -> f32;
}

impl NumExpr {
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
