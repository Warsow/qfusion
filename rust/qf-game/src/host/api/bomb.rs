use qf_math::Bounds;
use qf_sim::entities::{BombObjectiveState, BombPhase, BombSiteSpec, SiteExplosionSpec};
use rhai::{Array, Dynamic, Engine, ImmutableString, Map};

use super::{ScriptResult, from_vec3, number, to_vec3};
use crate::host::handles::{Game, SiteHandle};

thread_local! {
    static BOMB_PHASE_NAMES: [ImmutableString; 9] = [
        "idle".into(),
        "carried".into(),
        "dropping".into(),
        "dropped".into(),
        "planting".into(),
        "planted".into(),
        "armed".into(),
        "defused".into(),
        "exploded".into(),
    ];
}

fn bomb_phase_name(phase: BombPhase) -> ImmutableString {
    let index = match phase {
        BombPhase::Idle => 0,
        BombPhase::Carried => 1,
        BombPhase::Dropping => 2,
        BombPhase::Dropped => 3,
        BombPhase::Planting => 4,
        BombPhase::Planted => 5,
        BombPhase::Armed => 6,
        BombPhase::Defused => 7,
        BombPhase::Exploded => 8,
    };
    BOMB_PHASE_NAMES.with(|names| names[index].clone())
}
fn optional_id(value: i64, field: &str) -> ScriptResult<Option<u8>> {
    if value == -1 {
        Ok(None)
    } else {
        u8::try_from(value)
            .map(Some)
            .map_err(|_| format!("{field} must be -1 or a non-negative u8").into())
    }
}

fn finite_f64(value: Dynamic, field: &str) -> ScriptResult<f64> {
    let number = value
        .as_float()
        .or_else(|_| value.as_int().map(|v| v as f64))?;
    if !number.is_finite() {
        return Err(format!("{field} must be finite").into());
    }
    Ok(number)
}

fn bounds(value: &Dynamic) -> ScriptResult<Bounds> {
    let value = value
        .clone()
        .try_cast::<Map>()
        .ok_or("expected bounds map")?;
    let mins = value
        .get("mins")
        .and_then(|value| value.clone().try_cast::<Array>())
        .ok_or("bounds.mins must be a vector")?;
    let maxs = value
        .get("maxs")
        .and_then(|value| value.clone().try_cast::<Array>())
        .ok_or("bounds.maxs must be a vector")?;
    Ok(Bounds::new(to_vec3(&mins)?, to_vec3(&maxs)?))
}

fn optional_lump(value: Option<&Dynamic>) -> ScriptResult<Option<usize>> {
    let Some(value) = value else { return Ok(None) };
    if value.is_unit() {
        return Ok(None);
    }
    let index = value.as_int()?;
    usize::try_from(index)
        .map(Some)
        .map_err(|_| "mover lump must be a non-negative integer".into())
}

fn explosion(value: &Dynamic) -> ScriptResult<SiteExplosionSpec> {
    let value = value
        .clone()
        .try_cast::<Map>()
        .ok_or("expected explosion map")?;
    let origin = value
        .get("origin")
        .and_then(|value| value.clone().try_cast::<Array>())
        .ok_or("explosion.origin must be a vector")?;
    Ok(SiteExplosionSpec {
        origin: to_vec3(&origin)?,
        radius: finite_f64(
            value
                .get("radius")
                .cloned()
                .ok_or("explosion.radius is required")?,
            "explosion.radius",
        )?,
        damage: finite_f64(
            value
                .get("damage")
                .cloned()
                .ok_or("explosion.damage is required")?,
            "explosion.damage",
        )?,
        delay_ms: value
            .get("delay")
            .ok_or("explosion.delay is required")?
            .as_int()?,
        mover_lump: optional_lump(value.get("mover"))?,
    })
}

fn bomb_map(state: &BombObjectiveState) -> Map {
    let mut map = Map::new();
    map.insert("state".into(), state.phase.as_str().into());
    map.insert("origin".into(), from_vec3(state.origin).into());
    map.insert("velocity".into(), from_vec3(state.velocity).into());
    map.insert("carrier".into(), option_i64(state.carrier).into());
    map.insert("site".into(), option_i64(state.site).into());
    map.insert("since".into(), state.since_ms.into());
    map.insert("explode_at".into(), state.explode_at_ms.into());
    map.insert("arm".into(), state.arm_ms.into());
    map.insert("defuse".into(), state.defuse_ms.into());
    map.insert("dropper".into(), option_i64(state.dropper).into());
    map.insert("retake_at".into(), state.retake_at_ms.into());
    map.insert("hurry".into(), state.hurry.into());
    map
}

fn option_i64(value: Option<u8>) -> i64 {
    value.map_or(-1, i64::from)
}

fn with_bomb<R>(g: &mut Game, f: impl FnOnce(&BombObjectiveState) -> R) -> ScriptResult<R> {
    let core = g.core();
    core.sim
        .map()
        .bomb_objective()
        .map(f)
        .ok_or_else(|| "bomb objective is not initialized".into())
}

fn update_bomb<R>(
    g: &mut Game,
    f: impl FnOnce(&mut BombObjectiveState) -> ScriptResult<R>,
) -> ScriptResult<R> {
    let mut error = None;
    let mut output = None;
    let mut core = g.core();
    core.sim
        .map_mut()
        .update_bomb_objective(|bomb| match f(bomb) {
            Ok(value) => output = Some(value),
            Err(reason) => error = Some(reason),
        });
    if let Some(error) = error {
        Err(error)
    } else {
        Ok(output.expect("bomb update closure ran"))
    }
}

fn site_map(site: &BombSiteSpec) -> Map {
    let mut map = Map::new();
    map.insert("letter".into(), site.letter.clone().into());
    map.insert("indicator".into(), from_vec3(site.indicator).into());
    map.insert(
        "triggers".into(),
        site.triggers
            .iter()
            .map(|bounds| {
                let mut value = Map::new();
                value.insert("mins".into(), from_vec3(bounds.mins).into());
                value.insert("maxs".into(), from_vec3(bounds.maxs).into());
                value.into()
            })
            .collect::<Array>()
            .into(),
    );
    map.insert(
        "explosions".into(),
        site.explosions
            .iter()
            .map(|explosion| {
                let mut value = Map::new();
                value.insert("origin".into(), from_vec3(explosion.origin).into());
                value.insert("radius".into(), explosion.radius.into());
                value.insert("damage".into(), explosion.damage.into());
                value.insert("delay".into(), explosion.delay_ms.into());
                if let Some(mover) = explosion.mover_lump {
                    value.insert("mover".into(), (mover as i64).into());
                } else {
                    value.insert("mover".into(), Dynamic::UNIT);
                }
                value.into()
            })
            .collect::<Array>()
            .into(),
    );
    map
}

pub(super) fn register_bomb_api(engine: &mut Engine) {
    engine.register_fn("reset_bomb", |g: &mut Game| {
        g.core().sim.map_mut().reset_bomb();
    });
    engine.register_fn("clear_bomb", |g: &mut Game| {
        g.core().sim.map_mut().clear_bomb_objective();
    });
    engine.register_fn("bomb", |g: &mut Game| -> ScriptResult<Map> {
        with_bomb(g, bomb_map)
    });
    engine.register_fn(
        "bomb_state",
        |g: &mut Game| -> ScriptResult<ImmutableString> {
            with_bomb(g, |state| bomb_phase_name(state.phase))
        },
    );
    engine.register_fn(
        "set_bomb_state",
        |g: &mut Game, name: &str| -> ScriptResult<()> {
            let phase =
                BombPhase::from_name(name).ok_or_else(|| format!("invalid bomb state {name}"))?;
            update_bomb(g, |state| {
                state.phase = phase;
                Ok(())
            })
        },
    );
    engine.register_fn("bomb_origin", |g: &mut Game| -> ScriptResult<Array> {
        with_bomb(g, |state| from_vec3(state.origin))
    });
    engine.register_fn(
        "set_bomb_origin",
        |g: &mut Game, value: Array| -> ScriptResult<()> {
            let origin = to_vec3(&value)?;
            update_bomb(g, |state| {
                state.origin = origin;
                Ok(())
            })
        },
    );
    engine.register_fn("bomb_velocity", |g: &mut Game| -> ScriptResult<Array> {
        with_bomb(g, |state| from_vec3(state.velocity))
    });
    engine.register_fn(
        "set_bomb_velocity",
        |g: &mut Game, value: Array| -> ScriptResult<()> {
            let velocity = to_vec3(&value)?;
            update_bomb(g, |state| {
                state.velocity = velocity;
                Ok(())
            })
        },
    );
    engine.register_fn("bomb_carrier", |g: &mut Game| -> ScriptResult<i64> {
        with_bomb(g, |state| option_i64(state.carrier))
    });
    engine.register_fn(
        "set_bomb_carrier",
        |g: &mut Game, id: i64| -> ScriptResult<()> {
            let id = optional_id(id, "carrier")?;
            update_bomb(g, |state| {
                state.carrier = id;
                Ok(())
            })
        },
    );
    engine.register_fn("bomb_site", |g: &mut Game| -> ScriptResult<i64> {
        with_bomb(g, |state| option_i64(state.site))
    });
    engine.register_fn(
        "set_bomb_site",
        |g: &mut Game, id: i64| -> ScriptResult<()> {
            let id = optional_id(id, "site")?;
            update_bomb(g, |state| {
                state.site = id;
                Ok(())
            })
        },
    );
    macro_rules! int_field {
        ($get:literal, $set:literal, $field:ident) => {
            engine.register_fn($get, |g: &mut Game| -> ScriptResult<i64> {
                with_bomb(g, |state| state.$field)
            });
            engine.register_fn($set, |g: &mut Game, value: i64| -> ScriptResult<()> {
                update_bomb(g, |state| {
                    state.$field = value;
                    Ok(())
                })
            });
        };
    }
    int_field!("bomb_since", "set_bomb_since", since_ms);
    int_field!("bomb_explode_at", "set_bomb_explode_at", explode_at_ms);
    int_field!("bomb_arm", "set_bomb_arm", arm_ms);
    int_field!("bomb_defuse", "set_bomb_defuse", defuse_ms);
    int_field!("bomb_retake_at", "set_bomb_retake_at", retake_at_ms);
    engine.register_fn("bomb_dropper", |g: &mut Game| -> ScriptResult<i64> {
        with_bomb(g, |state| option_i64(state.dropper))
    });
    engine.register_fn(
        "set_bomb_dropper",
        |g: &mut Game, id: i64| -> ScriptResult<()> {
            let id = optional_id(id, "dropper")?;
            update_bomb(g, |state| {
                state.dropper = id;
                Ok(())
            })
        },
    );
    engine.register_fn("bomb_hurry", |g: &mut Game| -> ScriptResult<bool> {
        with_bomb(g, |state| state.hurry)
    });
    engine.register_fn(
        "set_bomb_hurry",
        |g: &mut Game, value: bool| -> ScriptResult<()> {
            update_bomb(g, |state| {
                state.hurry = value;
                Ok(())
            })
        },
    );

    engine.register_fn("clear_bomb_sites", |g: &mut Game| {
        g.core().sim.map_mut().clear_bomb_sites();
    });
    engine.register_fn(
        "add_bomb_site",
        |g: &mut Game,
         letter: &str,
         indicator: Array,
         triggers: Array,
         explosions: Array|
         -> ScriptResult<i64> {
            let spec = BombSiteSpec {
                letter: letter.to_owned(),
                indicator: to_vec3(&indicator)?,
                triggers: triggers.iter().map(bounds).collect::<ScriptResult<_>>()?,
                explosions: explosions
                    .iter()
                    .map(explosion)
                    .collect::<ScriptResult<_>>()?,
            };
            g.core()
                .sim
                .map_mut()
                .add_bomb_site(spec)
                .map(i64::from)
                .ok_or_else(|| "too many bomb sites".into())
        },
    );
    engine.register_fn(
        "find_plant_site",
        |g: &mut Game, origin: Array| -> ScriptResult<i64> {
            let origin = to_vec3(&origin)?;
            let core = g.core();
            let collision = core.world.clone();
            let models = core.models.clone();
            Ok(core
                .sim
                .find_plant_site(&*collision, &*models, origin)
                .map_or(-1, |index| index as i64))
        },
    );
    engine.register_fn(
        "bomb_site_letter",
        |g: &mut Game, site: i64| -> ScriptResult<ImmutableString> {
            let site = u8::try_from(site).map_err(|_| format!("no such bomb site {site}"))?;
            let core = g.core();
            let letter = core
                .sim
                .map()
                .bomb_site_letter(site)
                .ok_or_else(|| format!("no such bomb site {site}"))?;
            Ok(letter.into())
        },
    );
    engine.register_fn(
        "players_near_bomb",
        |g: &mut Game, team: i64, radius: Dynamic| -> ScriptResult<Array> {
            let radius = number(&radius)?;
            let core = g.core();
            let collision = core.world.clone();
            let models = core.models.clone();
            Ok(core
                .sim
                .players_near_bomb(&*collision, &*models, team, radius)
                .into_iter()
                .map(|slot| Dynamic::from(i64::from(slot)))
                .collect())
        },
    );
    engine.register_fn("bomb_site_count", |g: &mut Game| {
        g.core().sim.map().bomb_site_count() as i64
    });
    engine.register_fn("bomb_sites", |g: &mut Game| {
        (0..g.core().sim.map().bomb_sites().len())
            .map(|index| Dynamic::from(SiteHandle(index as u8)))
            .collect::<Array>()
    });
    engine.register_type_with_name::<SiteHandle>("BombSite");
    engine.register_get("index", |site: &mut SiteHandle| -> ScriptResult<i64> {
        if Game
            .with_core(|core| core.sim.map().bomb_site(site.0))
            .is_none()
        {
            return Err(format!("no such bomb site {}", site.0).into());
        }
        Ok(i64::from(site.0))
    });
    engine.register_get("letter", |site: &mut SiteHandle| -> ScriptResult<String> {
        let site = Game
            .with_core(|core| core.sim.map().bomb_site(site.0))
            .ok_or_else(|| format!("no such bomb site {}", site.0))?;
        Ok(site.letter)
    });
    for (name, field) in [("indicator", 0), ("triggers", 1), ("explosions", 2)] {
        engine.register_get(
            name,
            move |site: &mut SiteHandle| -> ScriptResult<Dynamic> {
                let spec = Game
                    .with_core(|core| core.sim.map().bomb_site(site.0))
                    .ok_or_else(|| format!("no such bomb site {}", site.0))?;
                let map = site_map(&spec);
                Ok(match field {
                    0 => map.get("indicator").cloned().unwrap_or(Dynamic::UNIT),
                    1 => map.get("triggers").cloned().unwrap_or(Dynamic::UNIT),
                    _ => map.get("explosions").cloned().unwrap_or(Dynamic::UNIT),
                })
            },
        );
    }

    engine.register_fn("clear_timers", |g: &mut Game| {
        g.core().sim.map_mut().clear_timers();
    });
    engine.register_fn(
        "schedule_explosion_timer",
        |g: &mut Game,
         due_ms: i64,
         origin: Array,
         radius: f64,
         damage: f64,
         mover: Dynamic|
         -> ScriptResult<i64> {
            if !radius.is_finite() || !damage.is_finite() {
                return Err("timer radius and damage must be finite".into());
            }
            Ok(g.core().sim.map_mut().schedule_explosion_timer(
                due_ms,
                to_vec3(&origin)?,
                radius,
                damage,
                optional_lump((!mover.is_unit()).then_some(&mover))?,
            ) as i64)
        },
    );
    engine.register_fn("take_due_timers", |g: &mut Game| -> Array {
        g.core()
            .sim
            .map_mut()
            .take_due_timers()
            .into_iter()
            .map(|timer| {
                let mut map = Map::new();
                map.insert("id".into(), (timer.id as i64).into());
                map.insert("at".into(), timer.due_ms.into());
                map.insert("kind".into(), timer.kind.into());
                map.insert("origin".into(), from_vec3(timer.origin).into());
                map.insert("radius".into(), timer.radius.into());
                map.insert("damage".into(), timer.damage.into());
                map.insert(
                    "mover".into(),
                    timer
                        .mover_lump
                        .map_or(Dynamic::UNIT, |id| (id as i64).into()),
                );
                Dynamic::from(map)
            })
            .collect()
    });
}
