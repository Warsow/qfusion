use std::fmt;

use rhai::Engine;

use super::event::GameError;

pub(super) fn script_error(error: impl fmt::Display) -> GameError {
    GameError::Script(error.to_string())
}

/// Operation budget for one hook invocation. Counted in script operations, never wall
/// time, so overruns abort at the same point on every machine.
pub const MAX_HOOK_OPERATIONS: u64 = 2_000_000;

/// A raw engine with only deterministic packages: no `timestamp`/`Instant` (wall clock),
/// no `eval`, no module resolution, and hard limits on work and data size.
pub(super) fn sandboxed_engine() -> Engine {
    use rhai::packages::{
        ArithmeticPackage, BasicArrayPackage, BasicFnPackage, BasicIteratorPackage,
        BasicMapPackage, BasicMathPackage, BasicStringPackage, CorePackage, LogicPackage,
        MoreStringPackage, Package,
    };
    let mut engine = Engine::new_raw();
    CorePackage::new().register_into_engine(&mut engine);
    ArithmeticPackage::new().register_into_engine(&mut engine);
    LogicPackage::new().register_into_engine(&mut engine);
    BasicStringPackage::new().register_into_engine(&mut engine);
    MoreStringPackage::new().register_into_engine(&mut engine);
    BasicMathPackage::new().register_into_engine(&mut engine);
    BasicArrayPackage::new().register_into_engine(&mut engine);
    BasicMapPackage::new().register_into_engine(&mut engine);
    BasicIteratorPackage::new().register_into_engine(&mut engine);
    BasicFnPackage::new().register_into_engine(&mut engine);
    engine.disable_symbol("eval");
    engine.set_max_expr_depths(128, 64);
    engine.set_max_call_levels(32);
    engine.set_max_operations(MAX_HOOK_OPERATIONS);
    engine.set_max_string_size(64 * 1024);
    engine.set_max_array_size(16 * 1024);
    engine.set_max_map_size(4 * 1024);
    engine.on_print(|_| {});
    engine.on_debug(|_, _, _| {});
    engine
}
