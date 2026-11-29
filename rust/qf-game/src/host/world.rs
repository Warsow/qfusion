use std::sync::Arc;

use qf_content::bsp::Bsp;
use qf_math::Vec3;
use qf_sim::entities::BrushModels;
use qf_sim::movement::bsp_world::BspWorld;
use qf_sim::movement::pmove::{PmTrace, PmoveWorld};

pub trait GameWorld: PmoveWorld + Send + Sync {}
impl<T: PmoveWorld + Send + Sync> GameWorld for T {}

/// Brush-model queries shared with the engine's entity world.
pub trait GameModels: BrushModels + Send + Sync {}
impl<T: BrushModels + Send + Sync> GameModels for T {}

/// Inline models known only by their bounds (used when no parsed BSP is available).
pub(super) struct ModelBounds(pub(super) Vec<(Vec3, Vec3)>);

impl BrushModels for ModelBounds {
    fn model_bounds(&self, index: usize) -> Option<(Vec3, Vec3)> {
        self.0.get(index).copied()
    }

    fn box_touches_model(&self, index: usize, origin: Vec3, mins: Vec3, maxs: Vec3) -> bool {
        self.0.get(index).is_some_and(|(lo, hi)| {
            (0..3).all(|axis| {
                maxs[axis] > lo[axis] + origin[axis] && mins[axis] < hi[axis] + origin[axis]
            })
        })
    }
}

/// Owns a parsed BSP so scripts can trace without borrowing it.
pub struct OwnedBspWorld(pub Arc<Bsp>);

impl PmoveWorld for OwnedBspWorld {
    fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3, mask: u32) -> PmTrace {
        BspWorld::new(&self.0).trace(start, mins, maxs, end, mask)
    }

    fn point_contents(&self, point: Vec3) -> u32 {
        BspWorld::new(&self.0).point_contents(point)
    }
}
