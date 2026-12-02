//! Player movement: the `pmove` port, the walking and noclip players and their collision adapter.

/// Static collision adapter for the world model of a parsed BSP.
pub mod bsp_world;

/// Legacy 162-direction table and `DirToByte` best-match encoding.
pub mod directions;

/// Fixed-tick noclip players and noclip/walking frame simulation.
pub mod player;

/// Legacy Warsow player movement state, commands, collision, and special movement.
pub mod pmove;

/// Walking/noclip mode switching and fixed-tick mode-aware simulation.
pub mod walk;
