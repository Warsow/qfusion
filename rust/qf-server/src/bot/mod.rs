mod host;
mod perception;

use crate::{ServerResult, gametype::ScriptValue};
use qf_protocol::NetGameEvent;
use qf_sim::{combat::PlayerInput, movement::walk::WalkCommand};

pub const MAX_BOT_OPERATIONS: u64 = 100_000;
pub const PRACTICE_BOT_SCRIPT: &str = include_str!("../../scripts/bots/practice.rhai");

#[derive(Clone, Debug)]
pub struct BotDecision {
    pub walk: WalkCommand,
    pub weapon: PlayerInput,
    pub commands: Vec<(String, String)>,
}

impl BotDecision {
    pub fn neutral() -> Self {
        Self {
            walk: WalkCommand::default(),
            weapon: PlayerInput::default(),
            commands: Vec::new(),
        }
    }
}

/// Fixed required hooks are `init_bot(b)` and `tick_bot(b)`; optional hooks are
/// `on_bot_event(b,event)` and `on_reload(b,old_version)`. The exact `b` ABI is
/// `slot()->int`, `team()->int`, `alive()->bool`, `origin()->vec`,
/// `velocity()->vec`, `view_angles()->[pitch,yaw,roll]`, `health()->float`,
/// `armor()->float`, `can_shoot()->bool`, `is_ready()->bool`, `can_ready()->bool`,
/// `inventory()->array`, `now()->int`, `rand(n:int)->int`, `team_counts()->map`,
/// `teammates()->array`, `visible_enemies()->array`, `visible_pickups()->array`,
/// `visible_projectiles()->array`, `hud()->map`, `objectives()->array`,
/// `trace(start,end,mins,maxs)->map`, `los(start,end)->bool`,
/// `set_move(forward,right,up,special,zoom)`, `set_angles(pitch,yaw)`,
/// `set_fire(bool)`, `select_weapon(name)`, and `command(name,args)`. Observed
/// player maps expose only `{id,team,origin,velocity,alive}`; objectives use
/// `{kind,label,origin}`. Enemy positions are LOS-filtered with mover geometry; an
/// audible cue is a separate limited event. All decisions and commands are staged;
/// no mutable simulation or gametype state is exposed. Host errors or operation-budget
/// exhaustion discard the entire staged decision and queued commands and return neutral
/// idle input; init and reload are also bounded.
pub struct BotContext<'a> {
    pub(crate) access: &'a mut dyn BotAccess,
}

pub trait BotProgram {
    fn init_bot(&mut self, b: &mut BotContext<'_>) -> ServerResult<()>;
    fn tick_bot(&mut self, b: &mut BotContext<'_>) -> ServerResult<BotDecision>;

    fn on_bot_event(&mut self, _b: &mut BotContext<'_>, _event: &NetGameEvent) -> ServerResult<()> {
        Ok(())
    }

    fn reload(&mut self, _source: &str, _old_version: u32) -> ServerResult<()> {
        Err(crate::ServerError::new("bot reload is unsupported"))
    }

    fn state_hash(&self) -> u64;
}

pub struct RhaiBotHost {
    inner: host::Impl,
}

impl RhaiBotHost {
    pub fn compile(source: &str) -> ServerResult<Self> {
        host::Impl::compile(source).map(|inner| Self { inner })
    }
}

pub(crate) trait BotAccess {
    fn call(&mut self, name: &str, args: &[ScriptValue]) -> ServerResult<ScriptValue>;
    fn take_decision(&mut self) -> BotDecision;
    fn discard_decision(&mut self);
}

impl<'a> BotContext<'a> {
    pub(crate) fn new(access: &'a mut dyn BotAccess) -> Self {
        Self { access }
    }

    pub fn call(&mut self, name: &str, args: &[ScriptValue]) -> ServerResult<ScriptValue> {
        self.access.call(name, args)
    }
}
