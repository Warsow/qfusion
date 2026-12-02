use std::sync::Arc;

use qf_content::bsp::Bsp;
use qf_math::Vec3;
use qf_sim::entities::BrushModels;
use qf_sim::movement::bsp_world::BspWorld;
use qf_sim::movement::pmove::{PmTrace, PmoveWorld};

/// Collision-world interface used by [`crate::host::GameHost`].
///
/// Implementors provide BSP or custom movement traces and point contents and must be
/// safe to share across threads. Traces use engine coordinates; the host adds mover
/// geometry around this base world.
pub trait GameWorld: PmoveWorld + Send + Sync {}
impl<T: PmoveWorld + Send + Sync> GameWorld for T {}

/// Brush-model interface shared with the engine entity world.
///
/// Implementors return bounds and touch tests for brush model indices referenced by
/// map entities and must be safe to share across threads.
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

/// Owns a parsed BSP for use as a collision world.
///
/// [`qf_sim::movement::pmove::PmoveWorld`] traces are delegated to [`qf_sim::movement::bsp_world::BspWorld`] and therefore include static BSP
/// geometry.
pub struct OwnedBspWorld(
    /// Shared parsed BSP used for all traces and point-content queries.
    pub Arc<Bsp>,
);

impl PmoveWorld for OwnedBspWorld {
    fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3, mask: u32) -> PmTrace {
        BspWorld::new(&self.0).trace(start, mins, maxs, end, mask)
    }

    fn point_contents(&self, point: Vec3) -> u32 {
        BspWorld::new(&self.0).point_contents(point)
    }
}
