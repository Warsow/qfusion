use std::marker::PhantomData;

use qf_sim::combat::player::Player;

use super::api::{ScriptResult, from_vec3};
use super::core::{BorrowGuard, Core, CoreGuard};
use rhai::{Dynamic, Engine, Map};

/// Stable script-facing index for a player slot.
///
/// Handles become invalid only when a host has no matching slot. The numeric value is
/// the player-slot index and is comparable to integers in Rhai.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct PlayerHandle(
    /// Stable player-slot index held by the script-facing handle.
    pub u8,
);

/// A validated script-facing BSP entity lump index.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct EntHandle(
    /// Lump index in the host entity catalog.
    pub usize,
);

/// Script-facing handle for a validated bomb-site index.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct SiteHandle(
    /// Index of the bomb site in the host simulation.
    pub u8,
);

/// Lightweight Rhai handle that addresses the active [`crate::host::GameHost`].
///
/// The handle contains no target pointer or owned state. While a host hook or lifecycle
/// call is executing, the host installs a thread-local core target so script functions
/// can resolve this handle. The value must not be retained and used from Rust outside
/// an active host hook scope.
#[derive(Clone, Copy, Debug, Default)]
pub struct Game;

impl Game {
    pub(super) fn core(&self) -> CoreGuard<'_> {
        let (borrow, ptr) = BorrowGuard::enter();
        CoreGuard {
            _borrow: borrow,
            ptr,
            marker: PhantomData,
        }
    }
    pub(super) fn with_core<R>(&self, f: impl FnOnce(&Core) -> R) -> R {
        let (_guard, ptr) = BorrowGuard::enter();
        // The active HostScope exclusively owns this pointer. The borrow guard rejects
        // any re-entrant access until this reference's closure returns or unwinds.
        f(unsafe { ptr.as_ref() })
    }

    pub(super) fn with_core_mut<R>(&self, f: impl FnOnce(&mut Core) -> R) -> R {
        let (_guard, mut ptr) = BorrowGuard::enter();
        // The active HostScope exclusively owns this pointer. The borrow guard rejects
        // any re-entrant access until this mutable reference's closure returns or unwinds.
        f(unsafe { ptr.as_mut() })
    }

    pub(super) fn player_mut<R>(
        &self,
        id: i64,
        f: impl FnOnce(&mut Player) -> R,
    ) -> ScriptResult<R> {
        self.player_slot_mut(id, f)
    }

    pub(super) fn player_handle_mut<R>(
        &self,
        handle: PlayerHandle,
        f: impl FnOnce(&mut Player) -> R,
    ) -> ScriptResult<R> {
        self.validated_player_mut(usize::from(handle.0), f)
    }

    pub(super) fn player_slot_mut<R>(
        &self,
        id: i64,
        f: impl FnOnce(&mut Player) -> R,
    ) -> ScriptResult<R> {
        let id = usize::try_from(id).map_err(|_| format!("no such player {id}"))?;
        self.validated_player_mut(id, f)
    }

    fn validated_player_mut<R>(
        &self,
        id: usize,
        f: impl FnOnce(&mut Player) -> R,
    ) -> ScriptResult<R> {
        self.with_core_mut(|core| {
            core.sim
                .map_mut()
                .with_player_mut(id, f)
                .ok_or_else(|| format!("no such player {id}").into())
        })
    }

    pub(super) fn entity_index(&self, handle: EntHandle) -> ScriptResult<usize> {
        self.with_core(|core| {
            if handle.0 < core.catalog.len() {
                Ok(handle.0)
            } else {
                Err(format!("no such entity {}", handle.0).into())
            }
        })
    }
}

pub(super) fn register_handles(engine: &mut Engine) {
    engine.register_type_with_name::<PlayerHandle>("Player");
    engine.register_type_with_name::<EntHandle>("Ent");
    engine.register_get("id", |player: &mut PlayerHandle| -> ScriptResult<i64> {
        Game.with_core(|core| {
            if usize::from(player.0) < core.sim.map().player_count() {
                Ok(i64::from(player.0))
            } else {
                Err(format!("no such player {}", player.0).into())
            }
        })
    });
    engine.register_fn("==", |a: PlayerHandle, b: PlayerHandle| a == b);
    engine.register_fn("!=", |a: PlayerHandle, b: PlayerHandle| a != b);
    engine.register_fn("==", |player: &mut PlayerHandle, id: i64| {
        i64::from(player.0) == id
    });
    engine.register_fn("!=", |player: &mut PlayerHandle, id: i64| {
        i64::from(player.0) != id
    });
    engine.register_fn("==", |id: i64, player: PlayerHandle| {
        id == i64::from(player.0)
    });
    engine.register_fn("!=", |id: i64, player: PlayerHandle| {
        id != i64::from(player.0)
    });
    engine.register_get("index", |entity: &mut EntHandle| -> ScriptResult<i64> {
        Game.with_core(|core| {
            core.catalog
                .get(entity.0)
                .map(|entry| entry.index as i64)
                .ok_or_else(|| format!("no such entity {}", entity.0).into())
        })
    });
    for (getter, key) in [
        ("classname", "classname"),
        ("angle", "angle"),
        ("target", "target"),
        ("targetname", "targetname"),
        ("spawnflags", "spawnflags"),
    ] {
        engine.register_get(
            getter,
            move |entity: &mut EntHandle| -> ScriptResult<Dynamic> {
                Game.with_core(|core| {
                    let entry = core
                        .catalog
                        .get(entity.0)
                        .ok_or_else(|| format!("no such entity {}", entity.0))?;
                    Ok(entry
                        .property(key)
                        .map_or(Dynamic::UNIT, |value| Dynamic::from(value.to_owned())))
                })
            },
        );
    }
    engine.register_get(
        "origin",
        |entity: &mut EntHandle| -> ScriptResult<Dynamic> {
            Game.with_core(|core| {
                let entry = core
                    .catalog
                    .get(entity.0)
                    .ok_or_else(|| format!("no such entity {}", entity.0))?;
                Ok(entry
                    .origin
                    .map_or(Dynamic::UNIT, |value| Dynamic::from(from_vec3(value))))
            })
        },
    );
    engine.register_get(
        "angles",
        |entity: &mut EntHandle| -> ScriptResult<Dynamic> {
            Game.with_core(|core| {
                let entry = core
                    .catalog
                    .get(entity.0)
                    .ok_or_else(|| format!("no such entity {}", entity.0))?;
                Ok(entry
                    .angles
                    .map_or(Dynamic::UNIT, |value| Dynamic::from(from_vec3(value))))
            })
        },
    );
    engine.register_get(
        "bounds",
        |entity: &mut EntHandle| -> ScriptResult<Dynamic> {
            Game.with_core(|core| {
                let entry = core
                    .catalog
                    .get(entity.0)
                    .ok_or_else(|| format!("no such entity {}", entity.0))?;
                let Some(bounds) = entry.bounds else {
                    return Ok(Dynamic::UNIT);
                };
                let mut map = Map::new();
                map.insert("mins".into(), Dynamic::from(from_vec3(bounds.mins)));
                map.insert("maxs".into(), Dynamic::from(from_vec3(bounds.maxs)));
                Ok(Dynamic::from(map))
            })
        },
    );
    engine.register_fn(
        "prop",
        |entity: &mut EntHandle, key: &str| -> ScriptResult<Dynamic> {
            Game.with_core(|core| {
                let entry = core
                    .catalog
                    .get(entity.0)
                    .ok_or_else(|| format!("no such entity {}", entity.0))?;
                Ok(entry.rhai_property(key))
            })
        },
    );
}
