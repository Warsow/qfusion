use std::collections::BTreeMap;
use std::sync::Arc;

use qf_content::assets::{AssetManager, AssetReference};
use qf_math::Vec3;
use qf_sim::combat::firing::{PlayerInput, Projectile, WeaponEvent};
use qf_sim::combat::player::{DamageCause, DamageRequest};
use qf_sim::combat::weapons::WeaponId;
use qf_sim::entities::MoverPose;

use qf_sim::movement::pmove::PmTrace;
use qf_sim::movement::walk::{WalkCommand, WalkPlayer};
use qf_sim::sim::SimView;

use rhai::Map;

use super::GameHost;
use super::api::to_vec3;
use super::event::GameError;
use super::handles::Game;
use super::sandbox::script_error;

const MAX_DAMAGE_DISPATCHES: usize = 4096;

pub(super) enum DamageDispatch {
    Player(DamageRequest),
    Enemy {
        enemy_id: u32,
        attacker: i64,
        amount: f32,
        remaining_health: f32,
    },
}

impl GameHost {
    pub(super) fn dispatch_player_damage(
        &mut self,
        request: DamageRequest,
    ) -> Result<(), GameError> {
        let previous = self.core.active_damage.replace(request);
        let result = self.call_raw(
            "on_damage",
            (
                Game,
                request.victim as i64,
                request.attacker.map_or(-1, |attacker| attacker as i64),
                f64::from(request.amount),
            ),
        );
        self.core.active_damage = previous;
        self.sync_bomb_world_model();
        result.map(drop)
    }

    pub(super) fn flush_pending_dispatches(&mut self) -> Result<(), GameError> {
        let mut dispatched = 0;
        loop {
            let (players, enemies) = {
                let core = &mut self.core;
                (
                    std::mem::take(&mut core.pending_damage),
                    std::mem::take(&mut core.pending_enemy_damage),
                )
            };
            if players.is_empty() && enemies.is_empty() {
                return Ok(());
            }
            for request in players {
                dispatched += 1;
                if dispatched > MAX_DAMAGE_DISPATCHES {
                    let core = &mut self.core;
                    core.pending_damage.clear();
                    core.pending_enemy_damage.clear();
                    return Err(script_error(
                        "damage callbacks exceeded the per-call dispatch limit",
                    ));
                }
                if let Err(error) = self.dispatch_player_damage(request) {
                    let core = &mut self.core;
                    core.pending_damage.clear();
                    core.pending_enemy_damage.clear();
                    return Err(error);
                }
            }
            for (enemy_id, attacker, amount, remaining_health) in enemies {
                dispatched += 1;
                if dispatched > MAX_DAMAGE_DISPATCHES {
                    let core = &mut self.core;
                    core.pending_damage.clear();
                    core.pending_enemy_damage.clear();
                    return Err(script_error(
                        "damage callbacks exceeded the per-call dispatch limit",
                    ));
                }
                if let Err(error) = self.call_raw(
                    "on_enemy_damage",
                    (
                        Game,
                        enemy_id as i64,
                        attacker,
                        f64::from(amount),
                        f64::from(remaining_health),
                    ),
                ) {
                    let core = &mut self.core;
                    core.pending_damage.clear();
                    core.pending_enemy_damage.clear();
                    return Err(error);
                }
                self.sync_bomb_world_model();
            }
        }
    }
    pub(super) fn sync_bomb_world_model(&mut self) {
        let has_bomb = match self.state.read_lock::<Map>() {
            Some(state) => state.contains_key("bomb"),
            None => false,
        };
        if !has_bomb {
            return;
        }
        let spec = (|| {
            let state = self.state.read_lock::<Map>()?;
            let bomb = state.get("bomb")?.read_lock::<Map>()?;
            let bomb_state = bomb.get("state")?.clone().into_string().ok()?;
            let origin = bomb
                .get("origin")?
                .clone()
                .into_array()
                .ok()
                .and_then(|origin| to_vec3(&origin).ok())?;
            let model = match bomb_state.as_str() {
                "dropping" | "dropped" | "planting" | "planted" | "defused" => {
                    qf_content::assets::paths::models::BOMB
                }
                "armed" => qf_content::assets::paths::models::BOMB_ACTIVE,
                _ => return None,
            };
            Some((
                origin,
                0.0,
                vec![qf_content::assets::EntityModelReference {
                    model: model.to_owned(),
                    attach_to_tag: None,
                    animated: false,
                }],
            ))
        })();
        self.core.sim.set_dynamic_model(0, spec);
    }

    /// Number of hook invocations that errored or overran their budget. A hook fault
    /// aborts only that invocation; earlier writes stand and a `script_fault` event is
    /// queued. What to do after repeated faults (disable the gametype on a server) is
    pub(super) fn enemy_damage_hook(
        &mut self,
        enemy_id: u32,
        attacker: i64,
        amount: f32,
        remaining_health: f32,
    ) -> Result<(), GameError> {
        let result = self
            .call(
                "on_enemy_damage",
                (
                    Game,
                    enemy_id as i64,
                    attacker,
                    f64::from(amount),
                    f64::from(remaining_health),
                ),
            )
            .map(drop);
        self.sync_bomb_world_model();
        result
    }

    /// Spawns or replaces an enemy with the default Viciious model and skin.
    pub fn set_enemy_at(
        &mut self,
        id: u32,
        origin: Vec3,
        yaw: f32,
        health: f32,
    ) -> Result<(), GameError> {
        if !origin.to_array().iter().copied().all(f32::is_finite) {
            return Err(script_error("enemy origin must be finite"));
        }
        if !yaw.is_finite() {
            return Err(script_error("enemy yaw must be finite"));
        }
        if !health.is_finite() || health <= 0.0 {
            return Err(script_error("enemy health must be finite and positive"));
        }
        if !self
            .core
            .sim
            .map_mut()
            .set_enemy_at(id, origin, yaw, health)
        {
            return Err(script_error("invalid static enemy specification"));
        }
        Ok(())
    }

    /// Script-facing spawn or replace for Rust callers and tests.
    pub fn set_enemy(
        &mut self,
        id: u32,
        origin: Vec3,
        yaw: f32,
        health: f32,
        model: String,
        skin: Option<String>,
    ) -> Result<(), GameError> {
        if !origin.to_array().iter().copied().all(f32::is_finite) {
            return Err(script_error("enemy origin must be finite"));
        }
        if !yaw.is_finite() {
            return Err(script_error("enemy yaw must be finite"));
        }
        if !health.is_finite() || health <= 0.0 {
            return Err(script_error("enemy health must be finite and positive"));
        }
        if model.trim().is_empty() {
            return Err(script_error("enemy model path must not be empty"));
        }
        let skin = skin.filter(|skin| !skin.trim().is_empty());
        if !self.core.sim.map_mut().set_enemy_with_model(
            id,
            origin,
            yaw,
            health,
            qf_content::assets::EntityModelReference {
                model,
                attach_to_tag: None,
                animated: false,
            },
            skin,
        ) {
            return Err(script_error("invalid static enemy specification"));
        }
        Ok(())
    }

    pub fn clear_enemy(&mut self, id: u32) -> Result<(), GameError> {
        if !self.enemy_exists(id) {
            return Err(script_error(format!("no such enemy {id}")));
        }
        self.core.sim.map_mut().clear_enemy(id);
        Ok(())
    }

    pub fn set_enemy_visible(&mut self, id: u32, visible: bool) -> Result<(), GameError> {
        if !self.enemy_exists(id) {
            return Err(script_error(format!("no such enemy {id}")));
        }
        self.core.sim.map_mut().set_enemy_visible(id, visible);
        Ok(())
    }

    pub fn enemy_health(&self, id: u32) -> Option<f32> {
        self.core.sim.map().enemy_health(id)
    }

    pub fn enemy_alive(&self, id: u32) -> bool {
        self.core.sim.map().enemy_alive(id)
    }

    pub fn enemies(&self) -> Vec<qf_sim::entities::EnemyView> {
        self.core.sim.map().enemies()
    }

    pub fn enemy_views(&self) -> Vec<qf_sim::entities::EnemyView> {
        self.enemies()
    }

    fn enemy_exists(&self, id: u32) -> bool {
        self.enemies().iter().any(|enemy| enemy.id == id)
    }

    /// Applies script-originated damage once in the simulation, then invokes
    /// `on_enemy_damage(g, id, -1, amount, remaining_health)` if it is defined.
    pub fn apply_enemy_damage(&mut self, id: u32, amount: f32) -> Result<bool, GameError> {
        if !amount.is_finite() || amount <= 0.0 {
            return Err(script_error("enemy damage must be finite and positive"));
        }
        if !self.enemy_exists(id) {
            return Err(script_error(format!("no such enemy {id}")));
        }
        if !self.enemy_alive(id) {
            return Ok(false);
        }
        let remaining = match self.core.sim.map_mut().apply_enemy_damage(id, amount) {
            Some(remaining) => remaining,
            None => return Ok(false),
        };
        self.enemy_damage_hook(id, -1, amount, remaining)?;
        Ok(true)
    }

    /// Routes the damage of the simulation's weapon events through the script's
    /// player `on_damage` or enemy `on_enemy_damage` rule; other event kinds are
    /// for rendering and audio.
    pub fn apply_weapon_events(&mut self, events: &[WeaponEvent]) -> Result<(), GameError> {
        let mut enemy_health: BTreeMap<u32, f32> = BTreeMap::new();
        {
            let core = &mut self.core;
            for enemy in core.sim.map_mut().enemies() {
                if let Some(health) = core.sim.map_mut().enemy_health(enemy.id) {
                    enemy_health.insert(enemy.id, health);
                }
            }
        }
        for event in events {
            match event {
                WeaponEvent::Damage {
                    victim,
                    attacker,
                    amount,
                    ..
                } => {
                    self.dispatch_player_damage(DamageRequest {
                        victim: *victim,
                        attacker: Some(*attacker),
                        amount: *amount,
                        cause: DamageCause::Weapon,
                    })?;
                    self.flush_pending_dispatches()?;
                }
                WeaponEvent::EnemyDamage {
                    victim,
                    attacker,
                    amount,
                    ..
                } => {
                    let remaining = enemy_health
                        .entry(*victim)
                        .and_modify(|health| {
                            *health = (*health - *amount).max(0.0);
                        })
                        .or_insert(0.0);
                    self.enemy_damage_hook(*victim, *attacker as i64, *amount, *remaining)?;
                }
                _ => {}
            }
        }
        Ok(())
    }

    pub fn set_player_motion(
        &mut self,
        id: usize,
        origin: Vec3,
        velocity: Vec3,
        yaw: f32,
        pitch: f32,
    ) {
        let core = &mut self.core;
        assert!(
            core.sim.map_mut().get_player(id).is_some(),
            "no such player"
        );
        if let Ok(slot) = u8::try_from(id) {
            core.sim
                .map_mut()
                .set_player_motion(slot, origin, velocity, yaw, pitch);
        }
    }

    pub fn push_input(&mut self, id: usize, command: WalkCommand) {
        if let Ok(slot) = u8::try_from(id) {
            self.core.sim.push_input(slot, command);
        }
    }

    pub fn push_weapon_input(&mut self, id: usize, input: PlayerInput) {
        if let Ok(slot) = u8::try_from(id) {
            self.core.sim.push_weapon_input(slot, input);
        }
    }

    pub fn set_alive(&mut self, id: usize, alive: bool) {
        if let Ok(slot) = u8::try_from(id) {
            self.core.sim.set_alive(slot, alive);
        }
    }

    pub fn set_noclip(&mut self, id: usize, noclip: bool) {
        if let Ok(slot) = u8::try_from(id) {
            self.core.sim.set_noclip(slot, noclip);
        }
    }

    pub fn noclip(&self, id: usize) -> bool {
        if let Ok(slot) = u8::try_from(id) {
            let core = &self.core;
            core.sim.noclip(slot)
        } else {
            false
        }
    }

    pub fn last_outcome(&self, id: usize) -> Option<qf_sim::movement::walk::TickOutcome> {
        let slot = u8::try_from(id).ok()?;
        let core = &self.core;
        core.sim.map().last_outcome(slot).cloned()
    }

    pub fn walk(&self, id: usize) -> Option<WalkPlayer> {
        let slot = u8::try_from(id).ok()?;
        let core = &self.core;
        core.sim.map().player(slot).cloned()
    }

    pub fn select_weapon(&mut self, id: usize, name: &str) -> Result<bool, GameError> {
        let weapon = WeaponId::from_name(name)
            .ok_or_else(|| script_error(format!("no such weapon {name}")))?;
        let core = &mut self.core;
        Ok(core
            .sim
            .map_mut()
            .with_player_mut(id, |player| player.inventory.request_select(weapon))
            .unwrap_or(false))
    }
    pub fn inventory(&self, id: usize) -> Option<qf_sim::combat::inventory::Inventory> {
        let slot = u8::try_from(id).ok()?;
        let core = &self.core;
        core.sim.inventory(slot).cloned()
    }

    pub fn projectiles(&self) -> Vec<Projectile> {
        self.core.sim.map().projectiles()
    }

    pub fn movers(&self) -> Vec<MoverPose> {
        self.core.sim.map().mover_poses()
    }

    pub fn set_asset_manager(&mut self, assets: Arc<AssetManager>) {
        self.core.sim.set_asset_manager(assets);
    }

    pub fn asset_manager(&self) -> Option<Arc<AssetManager>> {
        self.core.sim.asset_manager()
    }

    pub fn static_asset_references(&self) -> Option<Arc<[AssetReference]>> {
        self.core.sim.static_asset_references()
    }

    pub fn entity_asset_requirements(&self) -> Vec<qf_sim::entities::EntityAssetRequirements> {
        self.core.sim.entity_asset_requirements()
    }

    pub fn entity_visibility(&self) -> Vec<(usize, bool)> {
        self.core.sim.entity_visibility()
    }

    pub fn dynamic_models(&self) -> Vec<qf_sim::entities::DynamicModelView> {
        self.core.sim.dynamic_models()
    }

    pub fn speaker_sounds(&self) -> Vec<String> {
        self.core.sim.speaker_sounds()
    }

    pub fn initial_speaker_events(&self) -> Vec<qf_sim::sound::SoundEvent> {
        self.core.sim.initial_speaker_events()
    }

    pub fn speaker_warnings(&self) -> Vec<qf_sim::sound::SpeakerWarning> {
        self.core.sim.speaker_warnings().to_vec()
    }

    pub fn mover_sound_specs(&self) -> Vec<qf_sim::sound::MoverSound> {
        self.core.sim.mover_sound_specs()
    }

    pub fn trace_solid(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3) -> PmTrace {
        self.core.trace(start, mins, maxs, end)
    }

    pub fn view(&self) -> SimView {
        self.core.sim.view()
    }

    pub fn edit_walk(&mut self, id: usize, edit: impl FnOnce(&mut WalkPlayer) -> bool) {
        let Ok(slot) = u8::try_from(id) else {
            return;
        };
        let core = &mut self.core;
        if let Some(mut walk) = core.sim.map().player(slot).cloned()
            && edit(&mut walk)
        {
            core.sim.add_player(slot, walk);
        }
    }
}
