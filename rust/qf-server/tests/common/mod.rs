#![allow(dead_code)]

use std::sync::Arc;

use qf_content::bsp::{Model, entities::Entity};
use qf_math::{Vec3, ViewAngles};
use qf_protocol::{GametypeHudWire, NetGameEvent, ServerFlags, SlotId};
use qf_server::gametype::RhaiGametypeHost;
use qf_server::{
    GameModels, GameWorld, MatchCommand, MatchInput, ServerConfig, ServerMatch, bot::BotProgram,
};
use qf_sim::{
    combat::{PlayerInput, Team},
    entities::BrushModels,
    movement::{
        pmove::{CONTENTS_SOLID, PmTrace, PmoveWorld},
        walk::WalkCommand,
    },
};

#[derive(Clone, Copy, Debug)]
pub struct Box3 {
    pub mins: Vec3,
    pub maxs: Vec3,
}

#[derive(Clone, Debug, Default)]
pub struct SyntheticWorld {
    pub walls: Vec<Box3>,
}

impl SyntheticWorld {
    pub fn with_wall(mins: Vec3, maxs: Vec3) -> Self {
        Self {
            walls: vec![Box3 { mins, maxs }],
        }
    }
}

impl PmoveWorld for SyntheticWorld {
    fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3, _mask: u32) -> PmTrace {
        let mut best = PmTrace::miss(end);

        let floor_from = start[2] + mins[2];
        let floor_to = end[2] + mins[2];
        if floor_from < 0.0 {
            best.fraction = 0.0;
            best.end_position = start;
            best.plane_normal = Vec3::Z;
            best.contents = CONTENTS_SOLID;
            best.start_solid = true;
            best.all_solid = floor_to < 0.0;
        } else if floor_to < 0.0 {
            let fraction = floor_from / (floor_from - floor_to);
            best.fraction = fraction;
            best.end_position = start.lerp(end, fraction);
            best.plane_normal = Vec3::Z;
            best.contents = CONTENTS_SOLID;
            best.entity = 0;
        }

        for wall in &self.walls {
            let lo = wall.mins - maxs;
            let hi = wall.maxs - mins;
            if let Some((fraction, normal, start_solid, all_solid)) =
                segment_box(start, end, lo, hi)
                && fraction <= best.fraction
            {
                best.fraction = fraction;
                best.end_position = start.lerp(end, fraction);
                best.plane_normal = normal;
                best.contents = CONTENTS_SOLID;
                best.entity = 0;
                best.start_solid = start_solid;
                best.all_solid = all_solid;
            }
        }
        best
    }

    fn point_contents(&self, point: Vec3) -> u32 {
        if point[2] < 0.0
            || self.walls.iter().any(|wall| {
                (0..3).all(|axis| point[axis] >= wall.mins[axis] && point[axis] <= wall.maxs[axis])
            })
        {
            CONTENTS_SOLID
        } else {
            0
        }
    }
}

fn segment_box(start: Vec3, end: Vec3, lo: Vec3, hi: Vec3) -> Option<(f32, Vec3, bool, bool)> {
    let inside =
        |point: Vec3| (0..3).all(|axis| point[axis] >= lo[axis] && point[axis] <= hi[axis]);
    if inside(start) {
        return Some((0.0, Vec3::ZERO, true, inside(end)));
    }

    let delta = end - start;
    let mut enter = 0.0_f32;
    let mut leave = 1.0_f32;
    let mut normal = Vec3::ZERO;
    for axis in 0..3 {
        if delta[axis] == 0.0 {
            if start[axis] < lo[axis] || start[axis] > hi[axis] {
                return None;
            }
            continue;
        }
        let (near, far, sign) = if delta[axis] > 0.0 {
            (lo[axis], hi[axis], -1.0)
        } else {
            (hi[axis], lo[axis], 1.0)
        };
        let near_t = (near - start[axis]) / delta[axis];
        let far_t = (far - start[axis]) / delta[axis];
        if near_t > enter {
            enter = near_t;
            normal = Vec3::ZERO;
            normal[axis] = sign;
        }
        leave = leave.min(far_t);
        if enter > leave {
            return None;
        }
    }
    (0.0..=1.0)
        .contains(&enter)
        .then_some((enter, normal, false, false))
}

#[derive(Clone, Debug)]
pub struct SyntheticModels {
    bounds: Vec<(Vec3, Vec3)>,
}

impl SyntheticModels {
    pub fn from_models(models: &[Model]) -> Self {
        Self {
            bounds: models
                .iter()
                .map(|model| (Vec3::from_array(model.mins), Vec3::from_array(model.maxs)))
                .collect(),
        }
    }
}

impl BrushModels for SyntheticModels {
    fn model_bounds(&self, index: usize) -> Option<(Vec3, Vec3)> {
        self.bounds.get(index).copied()
    }

    fn box_touches_model(&self, index: usize, origin: Vec3, mins: Vec3, maxs: Vec3) -> bool {
        let Some((model_mins, model_maxs)) = self.model_bounds(index) else {
            return false;
        };
        (0..3).all(|axis| {
            mins[axis] <= model_maxs[axis] + origin[axis]
                && maxs[axis] >= model_mins[axis] + origin[axis]
        })
    }
}

pub fn model(mins: Vec3, maxs: Vec3) -> Model {
    Model {
        mins: mins.to_array(),
        maxs: maxs.to_array(),
        first_face: 0,
        num_faces: 0,
        first_brush: 0,
        num_brushes: 0,
    }
}

pub fn world_models(with_explosive: bool) -> Vec<Model> {
    let mut models = vec![model(
        Vec3::new(-2048.0, -2048.0, -1024.0),
        Vec3::new(2048.0, 2048.0, 2048.0),
    )];
    if with_explosive {
        models.push(model(
            Vec3::new(180.0, -24.0, 0.0),
            Vec3::new(220.0, 24.0, 64.0),
        ));
    }
    models
}

pub fn entity(properties: &[(&str, &str)]) -> Entity {
    Entity {
        properties: properties
            .iter()
            .map(|(key, value)| ((*key).to_owned(), (*value).to_owned()))
            .collect(),
    }
}

pub fn origin_entity(classname: &str, origin: Vec3) -> Entity {
    Entity {
        properties: vec![
            ("classname".to_owned(), classname.to_owned()),
            (
                "origin".to_owned(),
                format!("{} {} {}", origin[0], origin[1], origin[2]),
            ),
        ],
    }
}

pub fn bomb_map(
    attack_spawns: &[Vec3],
    defend_spawns: &[Vec3],
    site: Vec3,
    linked_mover: bool,
) -> Vec<Entity> {
    let mut entities = vec![entity(&[("classname", "worldspawn"), ("gravity", "850")])];
    entities.extend(
        defend_spawns
            .iter()
            .map(|origin| origin_entity("team_ctf_alphaspawn", *origin)),
    );
    entities.extend(
        attack_spawns
            .iter()
            .map(|origin| origin_entity("team_ctf_betaspawn", *origin)),
    );
    entities.push(Entity {
        properties: vec![
            (
                "classname".to_owned(),
                "misc_capture_area_indicator".to_owned(),
            ),
            (
                "origin".to_owned(),
                format!("{} {} {}", site[0], site[1], site[2]),
            ),
            ("target".to_owned(), "synthetic_blast".to_owned()),
        ],
    });
    entities.push(Entity {
        properties: vec![
            ("classname".to_owned(), "target_explosion".to_owned()),
            ("targetname".to_owned(), "synthetic_blast".to_owned()),
            ("origin".to_owned(), "200 0 32".to_owned()),
            ("radius".to_owned(), "300".to_owned()),
            ("dmg".to_owned(), "150".to_owned()),
            ("delay".to_owned(), "0.016".to_owned()),
        ],
    });
    if linked_mover {
        entities.push(Entity {
            properties: vec![
                ("classname".to_owned(), "func_explosive".to_owned()),
                ("model".to_owned(), "*1".to_owned()),
                ("targetname".to_owned(), "synthetic_blast".to_owned()),
                ("origin".to_owned(), "0 0 0".to_owned()),
            ],
        });
    }
    entities
}

pub fn test_match(
    script: &str,
    entities: &[Entity],
    models: &[Model],
    world: SyntheticWorld,
    seed: u64,
) -> ServerMatch {
    let game_type = RhaiGametypeHost::compile(script).expect("valid synthetic gametype script");
    let config = ServerConfig {
        seed,
        max_clients: 8,
        flags: ServerFlags {
            pure: false,
            cheats: false,
            instagib: false,
        },
    };
    let collision_world: Arc<dyn GameWorld> = Arc::new(world);
    let brush_models: Arc<dyn GameModels> = Arc::new(SyntheticModels::from_models(models));
    ServerMatch::with_world(
        config,
        collision_world,
        brush_models,
        entities,
        models,
        Box::new(game_type),
    )
    .expect("synthetic map and gametype should initialize")
}

pub struct Harness {
    pub game: ServerMatch,
    pub events: Vec<NetGameEvent>,
    next_cmd_seq: u32,
}

impl Harness {
    pub fn new(game: ServerMatch) -> Self {
        Self {
            game,
            events: Vec::new(),
            next_cmd_seq: 1,
        }
    }

    pub fn add_human(&mut self, slot: u8, name: &str, team: Team) {
        self.game
            .add_human(slot_id(slot), name.to_owned(), team)
            .expect("queue human join");
    }

    pub fn add_bot(&mut self, slot: u8, name: &str, bot: Box<dyn BotProgram>) {
        self.game
            .add_bot(slot_id(slot), name.to_owned(), bot)
            .expect("queue bot join");
    }

    pub fn command(&mut self, slot: u8, name: &str, args: &str) -> bool {
        self.game
            .command(MatchCommand {
                slot: slot_id(slot),
                name: name.to_owned(),
                args: args.to_owned(),
            })
            .expect("queue game command")
    }

    pub fn start_match(&mut self) {
        self.game.start_match().expect("queue start_match");
    }

    pub fn tick(&mut self) {
        self.tick_with(&[]);
    }

    pub fn tick_with(&mut self, commands: &[(u8, WalkCommand, PlayerInput)]) {
        let inputs = commands
            .iter()
            .map(|(slot, walk, weapon)| {
                let cmd_seq = self.next_cmd_seq;
                self.next_cmd_seq = self.next_cmd_seq.wrapping_add(1);
                MatchInput {
                    slot: slot_id(*slot),
                    walk: *walk,
                    weapon: *weapon,
                    cmd_seq,
                }
            })
            .collect::<Vec<_>>();
        self.game.tick(&inputs).expect("server tick");
        self.events.extend(self.game.drain_events());
    }

    pub fn ticks(&mut self, count: usize) {
        for _ in 0..count {
            self.tick();
        }
    }

    pub fn run_until(&mut self, max_ticks: usize, mut ready: impl FnMut(&mut Self) -> bool) {
        for _ in 0..max_ticks {
            if ready(self) {
                return;
            }
            self.tick();
        }
        assert!(
            ready(self),
            "condition not reached by tick {}; recent events: {:?}",
            self.game.published_tick(),
            self.events.last().map(|_| self.events.len())
        );
    }

    pub fn frame(&self) -> qf_server::PublishedFrame {
        self.game.frame(None).expect("published frame")
    }

    pub fn hud(&self, slot: u8) -> GametypeHudWire {
        self.frame()
            .hud
            .into_iter()
            .find_map(|(id, hud)| (id.as_u8() == slot).then_some(hud))
            .expect("player HUD")
    }

    pub fn bomb_hud(&self, slot: u8) -> qf_protocol::BombHudWire {
        match self.hud(slot) {
            GametypeHudWire::Bomb(hud) => hud,
            other => panic!("expected bomb HUD, got {other:?}"),
        }
    }

    pub fn local(&self, slot: u8) -> qf_protocol::LocalPlayerSnap {
        self.frame()
            .locals
            .into_iter()
            .find_map(|(id, local)| (id.as_u8() == slot).then_some(local))
            .expect("local player snapshot")
    }

    pub fn roster(&self, slot: u8) -> qf_protocol::PlayerRosterEntry {
        self.frame()
            .roster
            .into_iter()
            .find(|player| player.slot.as_u8() == slot)
            .expect("roster entry")
    }

    pub fn hash(&self) -> u64 {
        self.game.state_hash()
    }
}

pub fn slot_id(slot: u8) -> SlotId {
    SlotId::new(slot).expect("test slot in range")
}

pub fn walk(yaw: f32, forward: f32) -> WalkCommand {
    WalkCommand {
        forward,
        view_angles: ViewAngles::new(0.0, yaw, 0.0),
        ..WalkCommand::default()
    }
}

pub fn announcement_text(event: &NetGameEvent) -> Option<&str> {
    match event {
        NetGameEvent::Announcement { text } => Some(text),
        _ => None,
    }
}
pub fn simple_map() -> Vec<Entity> {
    vec![
        entity(&[("classname", "worldspawn"), ("gravity", "850")]),
        entity(&[
            ("classname", "info_player_deathmatch"),
            ("origin", "0 0 24"),
        ]),
        entity(&[
            ("classname", "info_player_deathmatch"),
            ("origin", "128 0 24"),
        ]),
    ]
}
