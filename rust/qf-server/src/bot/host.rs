use std::{cell::Cell, collections::BTreeSet, marker::PhantomData};

use rhai::{
    AST, Array, CallFnOptions, Dynamic, Engine, EvalAltResult, FuncArgs, Map, Position, Scope,
    packages::{
        ArithmeticPackage, BasicArrayPackage, BasicIteratorPackage, BasicMapPackage,
        BasicMathPackage, BasicStringPackage, CorePackage, LogicPackage, MoreStringPackage,
        Package,
    },
};

use super::{BotContext, BotDecision, BotProgram, MAX_BOT_OPERATIONS, perception};
use crate::{ServerError, ServerResult, gametype::ScriptValue};

const MAX_SCRIPT_BYTES: usize = 128 * 1024;
const MAX_HOOKS: usize = 128;
const MAX_API_CALLS_PER_HOOK: u16 = 4096;
const MAX_COMMANDS_PER_HOOK: u8 = 8;
const MAX_RAND_LIMIT: i64 = 1_000_000;
const MAX_ABS_NUMBER: f64 = 1_000_000.0;
const MAX_ANGLE: f64 = 36_000.0;

thread_local! {
    static ACTIVE_CALL: Cell<*mut ()> = const { Cell::new(std::ptr::null_mut()) };
}

/// Empty script handle: the active BotContext is attached only for the duration of a hook.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
struct BotApi;

struct ActiveCall {
    context: *mut (),
    api_calls: u16,
    commands: u8,
}

struct ActiveCallGuard<'a> {
    previous: *mut (),
    active: Box<ActiveCall>,
    _borrow: PhantomData<&'a mut ()>,
}

impl<'a> ActiveCallGuard<'a> {
    fn enter(context: &'a mut BotContext<'_>) -> Self {
        let mut guard = Self {
            previous: std::ptr::null_mut(),
            active: Box::new(ActiveCall {
                context: (context as *mut BotContext<'_>).cast(),
                api_calls: 0,
                commands: 0,
            }),
            _borrow: PhantomData,
        };
        let active = (&mut *guard.active as *mut ActiveCall).cast();
        guard.previous = ACTIVE_CALL.with(|current| current.replace(active));
        guard
    }
}

impl Drop for ActiveCallGuard<'_> {
    fn drop(&mut self) {
        ACTIVE_CALL.with(|current| current.set(self.previous));
    }
}

type ScriptResult<T> = Result<T, Box<EvalAltResult>>;

fn script_error(message: impl Into<String>) -> Box<EvalAltResult> {
    Box::new(EvalAltResult::ErrorRuntime(
        Dynamic::from(message.into()),
        Position::NONE,
    ))
}

fn call_access(name: &str, args: &[ScriptValue]) -> ScriptResult<ScriptValue> {
    let pointer = ACTIVE_CALL.with(Cell::get);
    if pointer.is_null() {
        return Err(script_error("bot API called outside a bot hook"));
    }
    let context_pointer = {
        // SAFETY: ActiveCallGuard installs a pointer to a boxed ActiveCall on this
        // thread and keeps it alive until the synchronous Rhai call has returned.
        let active = unsafe { &mut *pointer.cast::<ActiveCall>() };
        if active.api_calls >= MAX_API_CALLS_PER_HOOK {
            return Err(script_error("bot API call limit exceeded"));
        }
        active.api_calls += 1;
        if name == "command" && active.commands >= MAX_COMMANDS_PER_HOOK {
            return Err(script_error("bot command limit exceeded"));
        }
        if name == "command" {
            active.commands += 1;
        }
        active.context
    };
    // SAFETY: the context pointer is installed by ActiveCallGuard from the
    // exclusively borrowed BotContext and is used only during the same hook call.
    let context = unsafe { &mut *context_pointer.cast::<BotContext<'_>>() };
    let value = context
        .call(name, args)
        .map_err(|error| script_error(error.to_string()))?;
    perception::sanitize_result(name, args, value).map_err(script_error)
}

fn dynamic_from_script(value: ScriptValue) -> Dynamic {
    match value {
        ScriptValue::Unit => Dynamic::UNIT,
        ScriptValue::Bool(value) => Dynamic::from(value),
        ScriptValue::Int(value) => Dynamic::from(value),
        ScriptValue::Float(value) => Dynamic::from_float(value),
        ScriptValue::String(value) => Dynamic::from(value),
        ScriptValue::Array(values) => Dynamic::from(
            values
                .into_iter()
                .map(dynamic_from_script)
                .collect::<Array>(),
        ),
        ScriptValue::Map(values) => {
            let mut map = Map::new();
            for (key, value) in values {
                map.insert(key.into(), dynamic_from_script(value));
            }
            Dynamic::from(map)
        }
    }
}

fn call_api(name: &str, args: &[ScriptValue]) -> ScriptResult<ScriptValue> {
    call_access(name, args)
}

fn expect_int(value: ScriptValue, name: &str) -> ScriptResult<rhai::INT> {
    match value {
        ScriptValue::Int(value) => Ok(value),
        _ => Err(script_error(format!("{name} must return an integer"))),
    }
}

fn expect_bool(value: ScriptValue, name: &str) -> ScriptResult<bool> {
    match value {
        ScriptValue::Bool(value) => Ok(value),
        _ => Err(script_error(format!("{name} must return a boolean"))),
    }
}

fn expect_float(value: ScriptValue, name: &str) -> ScriptResult<rhai::FLOAT> {
    match value {
        ScriptValue::Float(value) if value.is_finite() => Ok(value),
        _ => Err(script_error(format!("{name} must return a finite number"))),
    }
}

fn expect_array(value: ScriptValue, name: &str) -> ScriptResult<Array> {
    match value {
        ScriptValue::Array(values) => Ok(values.into_iter().map(dynamic_from_script).collect()),
        _ => Err(script_error(format!("{name} must return an array"))),
    }
}

fn expect_map(value: ScriptValue, name: &str) -> ScriptResult<Map> {
    match value {
        ScriptValue::Map(values) => {
            let mut map = Map::new();
            for (key, value) in values {
                map.insert(key.into(), dynamic_from_script(value));
            }
            Ok(map)
        }
        _ => Err(script_error(format!("{name} must return a map"))),
    }
}

fn call_unit(name: &str, args: &[ScriptValue]) -> ScriptResult<()> {
    match call_api(name, args)? {
        ScriptValue::Unit => Ok(()),
        _ => Err(script_error(format!("{name} must return unit"))),
    }
}

fn number_arg(value: &Dynamic, name: &str) -> ScriptResult<f64> {
    let value = value
        .as_float()
        .or_else(|_| value.as_int().map(|value| value as f64))
        .map_err(|_| script_error(format!("{name} must be numeric")))?;
    if !value.is_finite() || value.abs() > MAX_ABS_NUMBER {
        return Err(script_error(format!("{name} must be finite and bounded")));
    }
    Ok(value)
}

fn vector_arg(value: Array, name: &str) -> ScriptResult<ScriptValue> {
    if value.len() != 3 {
        return Err(script_error(format!("{name} must have three components")));
    }
    value
        .iter()
        .map(|value| number_arg(value, name).map(ScriptValue::Float))
        .collect::<ScriptResult<Vec<_>>>()
        .map(ScriptValue::Array)
}

fn weapon_name(value: &str) -> ScriptResult<String> {
    if value.is_empty() || value.len() > 24 || !value.is_ascii() {
        return Err(script_error("invalid weapon name"));
    }
    let name = value.to_ascii_lowercase();
    let short = match name.as_str() {
        "gb" | "gunblade" => "gb",
        "mg" | "machinegun" => "mg",
        "rg" | "riotgun" => "rg",
        "gl" | "grenadelauncher" => "gl",
        "rl" | "rocketlauncher" => "rl",
        "pg" | "plasmagun" => "pg",
        "lg" | "lasergun" => "lg",
        "eb" | "electrobolt" => "eb",
        "sw" | "shockwave" => "sw",
        "ig" | "instagun" => "ig",
        _ => return Err(script_error("unknown weapon name")),
    };
    Ok(short.to_owned())
}

fn command_args(name: &str, args: &str) -> ScriptResult<(String, String)> {
    if name.is_empty()
        || name.len() > 24
        || !name.is_ascii()
        || !name
            .bytes()
            .all(|byte| byte.is_ascii_lowercase() || byte.is_ascii_digit() || byte == b'_')
        || args.len() > 128
        || !args.is_ascii()
        || args
            .bytes()
            .any(|byte| byte.is_ascii_control() || matches!(byte, b';' | b'\\' | b'"' | b'\''))
    {
        return Err(script_error("invalid bot command or arguments"));
    }
    let accepted = match name {
        "ready" | "notready" | "toggleready" | "spectate" | "spec" | "suicide" | "drop" => {
            args.trim().is_empty()
        }
        "join" => matches!(args.trim(), "alpha" | "beta" | "any" | "spec" | "spectator"),
        "carrier" => matches!(args.trim(), "on" | "off" | "0" | "1"),
        "primary" | "secondary" => {
            let mut words = args.split_ascii_whitespace();
            match (words.next(), words.next(), words.next()) {
                (Some(first), None, None) => weapon_name(first).is_ok(),
                (Some(first), Some(second), None) => {
                    weapon_name(first).is_ok() && weapon_name(second).is_ok()
                }
                _ => false,
            }
        }
        _ => false,
    };
    if !accepted {
        return Err(script_error(
            "bot command is not allowed or has invalid arguments",
        ));
    }
    Ok((name.to_owned(), args.trim().to_owned()))
}

fn register_api(engine: &mut Engine) {
    engine.register_type_with_name::<BotApi>("BotContext");
    macro_rules! int_method {
        ($name:literal) => {
            engine.register_fn($name, |_: &mut BotApi| -> ScriptResult<rhai::INT> {
                expect_int(call_api($name, &[])?, $name)
            });
        };
    }
    macro_rules! bool_method {
        ($name:literal) => {
            engine.register_fn($name, |_: &mut BotApi| -> ScriptResult<bool> {
                expect_bool(call_api($name, &[])?, $name)
            });
        };
    }
    macro_rules! float_method {
        ($name:literal) => {
            engine.register_fn($name, |_: &mut BotApi| -> ScriptResult<rhai::FLOAT> {
                expect_float(call_api($name, &[])?, $name)
            });
        };
    }
    macro_rules! array_method {
        ($name:literal) => {
            engine.register_fn($name, |_: &mut BotApi| -> ScriptResult<Array> {
                expect_array(call_api($name, &[])?, $name)
            });
        };
    }
    macro_rules! map_method {
        ($name:literal) => {
            engine.register_fn($name, |_: &mut BotApi| -> ScriptResult<Map> {
                expect_map(call_api($name, &[])?, $name)
            });
        };
    }
    int_method!("slot");
    int_method!("team");
    int_method!("now");
    bool_method!("alive");
    bool_method!("can_shoot");
    bool_method!("is_ready");
    bool_method!("can_ready");
    float_method!("health");
    float_method!("armor");
    array_method!("origin");
    array_method!("velocity");
    array_method!("view_angles");
    array_method!("inventory");
    array_method!("teammates");
    array_method!("visible_enemies");
    array_method!("visible_pickups");
    array_method!("visible_projectiles");
    array_method!("objectives");
    map_method!("team_counts");
    map_method!("hud");

    engine.register_fn(
        "rand",
        |_: &mut BotApi, limit: rhai::INT| -> ScriptResult<rhai::INT> {
            if !(1..=MAX_RAND_LIMIT).contains(&limit) {
                return Err(script_error("rand limit must be in 1..=1000000"));
            }
            expect_int(call_api("rand", &[ScriptValue::Int(limit)])?, "rand")
        },
    );
    engine.register_fn(
        "trace",
        |_: &mut BotApi, start: Array, end: Array, mins: Array, maxs: Array| -> ScriptResult<Map> {
            let args = [
                vector_arg(start, "trace start")?,
                vector_arg(end, "trace end")?,
                vector_arg(mins, "trace mins")?,
                vector_arg(maxs, "trace maxs")?,
            ];
            let ScriptValue::Array(mins) = &args[2] else {
                unreachable!()
            };
            let ScriptValue::Array(maxs) = &args[3] else {
                unreachable!()
            };
            for (min, max) in mins.iter().zip(maxs) {
                let (ScriptValue::Float(min), ScriptValue::Float(max)) = (min, max) else {
                    unreachable!();
                };
                if *min > *max || *max - *min > 4096.0 {
                    return Err(script_error("trace bounds are invalid or too large"));
                }
            }
            expect_map(call_api("trace", &args)?, "trace")
        },
    );
    engine.register_fn(
        "los",
        |_: &mut BotApi, start: Array, end: Array| -> ScriptResult<bool> {
            let args = [vector_arg(start, "los start")?, vector_arg(end, "los end")?];
            expect_bool(call_api("los", &args)?, "los")
        },
    );
    engine.register_fn(
        "set_move",
        |_: &mut BotApi,
         forward: Dynamic,
         right: Dynamic,
         up: Dynamic,
         special: bool,
         zoom: bool|
         -> ScriptResult<()> {
            let values = [
                number_arg(&forward, "forward")?,
                number_arg(&right, "right")?,
                number_arg(&up, "up")?,
            ];
            if values.iter().any(|value| !(-1.0..=1.0).contains(value)) {
                return Err(script_error("movement axes must be in [-1, 1]"));
            }
            let args = [
                ScriptValue::Float(values[0]),
                ScriptValue::Float(values[1]),
                ScriptValue::Float(values[2]),
                ScriptValue::Bool(special),
                ScriptValue::Bool(zoom),
            ];
            call_unit("set_move", &args)
        },
    );
    engine.register_fn(
        "set_angles",
        |_: &mut BotApi, pitch: Dynamic, yaw: Dynamic| -> ScriptResult<()> {
            let pitch = number_arg(&pitch, "pitch")?;
            let yaw = number_arg(&yaw, "yaw")?;
            if !(-90.0..=90.0).contains(&pitch) || yaw.abs() > MAX_ANGLE {
                return Err(script_error("view angles are out of range"));
            }
            call_unit(
                "set_angles",
                &[ScriptValue::Float(pitch), ScriptValue::Float(yaw)],
            )
        },
    );
    engine.register_fn(
        "set_fire",
        |_: &mut BotApi, fire: bool| -> ScriptResult<()> {
            call_unit("set_fire", &[ScriptValue::Bool(fire)])
        },
    );
    engine.register_fn(
        "select_weapon",
        |_: &mut BotApi, name: &str| -> ScriptResult<()> {
            let name = weapon_name(name)?;
            call_unit("select_weapon", &[ScriptValue::String(name)])
        },
    );
    engine.register_fn(
        "command",
        |_: &mut BotApi, name: &str, args: &str| -> ScriptResult<()> {
            let (name, args) = command_args(name, args)?;
            call_unit(
                "command",
                &[ScriptValue::String(name), ScriptValue::String(args)],
            )
        },
    );
}

fn sandboxed_engine() -> Engine {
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
    engine.disable_symbol("eval");
    engine.set_max_expr_depths(64, 32);
    engine.set_max_call_levels(32);
    engine.set_max_operations(MAX_BOT_OPERATIONS);
    engine.set_max_string_size(4096);
    engine.set_max_array_size(256);
    engine.set_max_map_size(128);
    engine.on_print(|_| {});
    engine.on_debug(|_, _, _| {});
    engine
}

pub(super) struct Impl {
    engine: Engine,
    ast: AST,
    hooks: BTreeSet<(String, usize)>,
    state: Dynamic,
    scope: Scope<'static>,
    source: String,
    pending_reload: Option<u32>,
}

impl Impl {
    pub(super) fn compile(source: &str) -> ServerResult<Self> {
        if source.len() > MAX_SCRIPT_BYTES {
            return Err(ServerError::new("bot script exceeds the source size limit"));
        }
        let mut engine = sandboxed_engine();
        register_api(&mut engine);
        let ast = engine
            .compile(source)
            .map_err(|error| ServerError::new(error.to_string()))?;
        let hooks = hooks(&ast)?;
        require_hooks(&hooks)?;
        Ok(Self {
            engine,
            ast,
            hooks,
            state: Dynamic::from(Map::new()),
            scope: Scope::new(),
            source: source.to_owned(),
            pending_reload: None,
        })
    }

    fn has_hook(&self, name: &str, arity: usize) -> bool {
        self.hooks.contains(&(name.to_owned(), arity))
    }

    fn call_hook<A: FuncArgs>(
        &mut self,
        context: &mut BotContext<'_>,
        name: &str,
        args: A,
    ) -> ScriptResult<Dynamic> {
        let _active = ActiveCallGuard::enter(context);
        self.scope.clear();
        let options = CallFnOptions::new()
            .eval_ast(false)
            .bind_this_ptr(&mut self.state);
        self.engine
            .call_fn_with_options::<Dynamic>(options, &mut self.scope, &self.ast, name, args)
    }

    fn dispatch_reload(&mut self, context: &mut BotContext<'_>) -> ScriptResult<()> {
        let Some(old_version) = self.pending_reload.take() else {
            return Ok(());
        };
        if self.has_hook("on_reload", 2) {
            let _ = self.call_hook(context, "on_reload", (BotApi, i64::from(old_version)))?;
        }
        context.access.discard_decision();
        Ok(())
    }

    fn init_bot(&mut self, context: &mut BotContext<'_>) -> ServerResult<()> {
        context.access.discard_decision();
        if let Err(error) = self.call_hook(context, "init_bot", (BotApi,)) {
            warn_hook("init_bot", &error);
        }
        context.access.discard_decision();
        Ok(())
    }

    fn tick_bot(&mut self, context: &mut BotContext<'_>) -> ServerResult<BotDecision> {
        context.access.discard_decision();
        if let Err(error) = self.dispatch_reload(context) {
            context.access.discard_decision();
            warn_hook("on_reload", &error);
            return Ok(BotDecision::neutral());
        }
        if let Err(error) = self.call_hook(context, "tick_bot", (BotApi,)) {
            context.access.discard_decision();
            warn_hook("tick_bot", &error);
            return Ok(BotDecision::neutral());
        }
        let decision = context.access.take_decision();
        if valid_decision(&decision) {
            Ok(decision)
        } else {
            context.access.discard_decision();
            tracing::warn!("bot produced an invalid decision; discarded staged input");
            Ok(BotDecision::neutral())
        }
    }

    fn on_bot_event(
        &mut self,
        context: &mut BotContext<'_>,
        event: &qf_protocol::NetGameEvent,
    ) -> ServerResult<()> {
        context.access.discard_decision();
        if let Err(error) = self.dispatch_reload(context) {
            context.access.discard_decision();
            warn_hook("on_reload", &error);
            return Ok(());
        }
        let cue = if matches!(event, qf_protocol::NetGameEvent::Sound(_)) {
            context
                .call("origin", &[])
                .ok()
                .and_then(perception::listener_origin)
                .and_then(|listener| perception::audible_cue(event, listener))
        } else {
            None
        };
        if let Some(cue) = cue
            && self.has_hook("on_bot_event", 2)
        {
            let cue = dynamic_from_script(cue);
            if let Err(error) = self.call_hook(context, "on_bot_event", (BotApi, cue)) {
                warn_hook("on_bot_event", &error);
            }
        }
        context.access.discard_decision();
        Ok(())
    }

    fn reload(&mut self, source: &str, old_version: u32) -> ServerResult<()> {
        if source.len() > MAX_SCRIPT_BYTES {
            return Err(ServerError::new("bot script exceeds the source size limit"));
        }
        let ast = self
            .engine
            .compile(source)
            .map_err(|error| ServerError::new(error.to_string()))?;
        let hooks = hooks(&ast)?;
        require_hooks(&hooks)?;
        self.ast = ast;
        self.hooks = hooks;
        self.source = source.to_owned();
        self.pending_reload = Some(old_version);
        Ok(())
    }

    fn state_hash(&self) -> u64 {
        let mut hash = StateHasher::new();
        hash.str(&self.source);
        hash_dynamic(&mut hash, &self.state, 0);
        if let Some(version) = self.pending_reload {
            hash.u8(1);
            hash.u32(version);
        } else {
            hash.u8(0);
        }
        hash.finish()
    }
}

fn hooks(ast: &AST) -> ServerResult<BTreeSet<(String, usize)>> {
    let mut hooks = BTreeSet::new();
    for function in ast.iter_functions() {
        if function.name.len() > 64 {
            return Err(ServerError::new("bot hook name exceeds the size limit"));
        }
        hooks.insert((function.name.to_string(), function.params.len()));
        if hooks.len() > MAX_HOOKS {
            return Err(ServerError::new("bot script defines too many hooks"));
        }
    }
    Ok(hooks)
}

fn require_hooks(hooks: &BTreeSet<(String, usize)>) -> ServerResult<()> {
    for (name, arity) in [("init_bot", 1), ("tick_bot", 1)] {
        if !hooks.contains(&(name.to_owned(), arity)) {
            return Err(ServerError::new(format!(
                "bot script lacks `{name}` with {arity} argument"
            )));
        }
    }
    Ok(())
}

fn warn_hook(name: &str, error: &dyn std::fmt::Display) {
    tracing::warn!(hook = name, error = %error, "bot hook failed; discarded staged decision");
}

fn valid_decision(decision: &BotDecision) -> bool {
    let walk = &decision.walk;
    [walk.forward, walk.right, walk.up]
        .into_iter()
        .all(|value| value.is_finite() && (-1.0..=1.0).contains(&value))
        && walk.view_angles.pitch.is_finite()
        && (-90.0..=90.0).contains(&walk.view_angles.pitch)
        && walk.view_angles.yaw.is_finite()
        && f64::from(walk.view_angles.yaw).abs() <= MAX_ANGLE
        && walk.view_angles.roll.is_finite()
        && walk.view_angles.roll.abs() <= 360.0
        && decision.weapon.cycle.unsigned_abs() <= 10
        && decision.commands.len() <= usize::from(MAX_COMMANDS_PER_HOOK)
        && decision
            .commands
            .iter()
            .all(|(name, args)| command_args(name, args).is_ok())
}

struct StateHasher(u64);

impl StateHasher {
    fn new() -> Self {
        Self(0xCBF2_9CE4_8422_2325)
    }

    fn bytes(&mut self, bytes: &[u8]) {
        for byte in bytes {
            self.0 = (self.0 ^ u64::from(*byte)).wrapping_mul(0x0000_0100_0000_01B3);
        }
    }

    fn u8(&mut self, value: u8) {
        self.bytes(&[value]);
    }

    fn u32(&mut self, value: u32) {
        self.bytes(&value.to_le_bytes());
    }

    fn u64(&mut self, value: u64) {
        self.bytes(&value.to_le_bytes());
    }

    fn str(&mut self, value: &str) {
        self.u64(value.len() as u64);
        self.bytes(value.as_bytes());
    }

    fn finish(self) -> u64 {
        self.0
    }
}

fn hash_dynamic(hash: &mut StateHasher, value: &Dynamic, depth: usize) {
    if depth > 32 {
        hash.u8(255);
    } else if value.is_unit() {
        hash.u8(0);
    } else if let Ok(value) = value.as_bool() {
        hash.u8(1);
        hash.u8(u8::from(value));
    } else if let Ok(value) = value.as_int() {
        hash.u8(2);
        hash.bytes(&value.to_le_bytes());
    } else if let Ok(value) = value.as_float() {
        hash.u8(3);
        hash.u64(if value == 0.0 { 0 } else { value.to_bits() });
    } else if let Some(value) = value.read_lock::<rhai::ImmutableString>() {
        hash.u8(4);
        hash.str(value.as_str());
    } else if let Some(value) = value.read_lock::<String>() {
        hash.u8(5);
        hash.str(value.as_str());
    } else if let Some(values) = value.read_lock::<Array>() {
        hash.u8(6);
        hash.u64(values.len() as u64);
        for value in values.iter() {
            hash_dynamic(hash, value, depth + 1);
        }
    } else if let Some(values) = value.read_lock::<Map>() {
        hash.u8(7);
        hash.u64(values.len() as u64);
        for (key, value) in values.iter() {
            hash.str(key.as_str());
            hash_dynamic(hash, value, depth + 1);
        }
    } else {
        hash.u8(254);
        hash.str(value.type_name());
    }
}

impl BotProgram for super::RhaiBotHost {
    fn init_bot(&mut self, context: &mut BotContext<'_>) -> ServerResult<()> {
        self.inner.init_bot(context)
    }

    fn tick_bot(&mut self, context: &mut BotContext<'_>) -> ServerResult<BotDecision> {
        self.inner.tick_bot(context)
    }

    fn on_bot_event(
        &mut self,
        context: &mut BotContext<'_>,
        event: &qf_protocol::NetGameEvent,
    ) -> ServerResult<()> {
        self.inner.on_bot_event(context, event)
    }

    fn reload(&mut self, source: &str, old_version: u32) -> ServerResult<()> {
        self.inner.reload(source, old_version)
    }

    fn state_hash(&self) -> u64 {
        self.inner.state_hash()
    }
}
