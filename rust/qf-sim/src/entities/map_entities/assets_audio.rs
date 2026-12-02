use std::sync::Arc;

use qf_content::assets::{
    AssetManager, AssetReference, EntityModelReference, stock_asset_references,
};
use qf_math::Vec3;

use super::MapEntities;
use crate::entities::SpawnWarning;
use crate::entities::components::{
    self, DynamicModelId, EntityAssets, EntitySkin, EntityVisible, LumpIndex, MoverSoundComp,
    Placement, Registry, SpeakerComp,
};

impl MapEntities {
    /// Mounts a client asset manager and resets static presentation references
    /// to the stock set.
    ///
    /// Asset lookup is presentation-only; mounting it does not change ECS
    /// simulation state or deterministic state hashes.
    pub fn set_asset_manager(&mut self, assets: Arc<AssetManager>) {
        self.world.insert_resource(components::AssetRegistry {
            manager: Some(assets),
            references: Arc::from(stock_asset_references()),
        });
    }

    /// Returns the mounted asset manager, if presentation assets were configured.
    pub fn asset_manager(&self) -> Option<Arc<AssetManager>> {
        self.world
            .get_resource::<components::AssetRegistry>()
            .and_then(|registry| registry.manager.clone())
    }

    /// Returns stock static asset references mounted in this entity world.
    pub fn static_asset_references(&self) -> Option<Arc<[AssetReference]>> {
        self.world
            .get_resource::<components::AssetRegistry>()
            .map(|registry| registry.references.clone())
    }

    /// Lists presentation model requirements for live lump entities.
    ///
    /// Entries include lump index, optional origin, angles, model references
    /// and current visibility. Dynamic presentation models are reported
    /// separately by [`crate::entities::MapEntities::dynamic_models`].
    pub fn entity_asset_requirements(&self) -> Vec<crate::entities::EntityAssetRequirements> {
        self.world
            .resource::<Registry>()
            .by_lump
            .iter()
            .filter_map(|entity| entity.as_ref())
            .filter_map(|&entity| {
                let lump = self.world.get::<LumpIndex>(entity)?;
                let placement = self.world.get::<Placement>(entity)?;
                let assets = self.world.get::<EntityAssets>(entity)?;
                Some(crate::entities::EntityAssetRequirements {
                    lump_index: lump.0,
                    origin: assets.has_origin.then_some(placement.origin),
                    angles: placement.angles,
                    models: assets.models.clone(),
                    visible: self.world.get::<EntityVisible>(entity).is_none_or(|v| v.0),
                })
            })
            .collect()
    }

    /// Returns nonfatal diagnostics for supported entities whose behavior could
    /// not be instantiated, such as missing targets or invalid mover setup.
    pub fn warnings(&self) -> &[SpawnWarning] {
        &self.warnings
    }

    /// Returns asset-loading warnings produced for speaker entities.
    pub fn speaker_warnings(&self) -> &[crate::sound::SpeakerWarning] {
        &self.speaker_warnings
    }

    /// Lists lump entity IDs together with their current presentation visibility.
    ///
    /// Entities without an asset component are omitted.
    pub fn entity_visibility(&self) -> Vec<(usize, bool)> {
        self.world
            .resource::<Registry>()
            .by_lump
            .iter()
            .filter_map(|slot| slot.as_ref().copied())
            .filter_map(|entity| {
                let lump = self.world.get::<LumpIndex>(entity)?.0;
                self.world.get::<EntityAssets>(entity)?;
                Some((
                    lump,
                    self.world
                        .get::<EntityVisible>(entity)
                        .is_none_or(|visible| visible.0),
                ))
            })
            .collect()
    }

    /// Returns the noise asset paths configured by instantiated speakers.
    pub fn speaker_sounds(&self) -> Vec<String> {
        self.world
            .resource::<Registry>()
            .by_lump
            .iter()
            .filter_map(|slot| slot.as_ref().copied())
            .filter_map(|entity| self.world.get::<SpeakerComp>(entity))
            .map(|speaker| speaker.0.noise.clone())
            .collect()
    }

    /// Returns loop-start sound events for speakers that are active at spawn.
    pub fn initial_speaker_events(&self) -> Vec<crate::sound::SoundEvent> {
        self.world
            .resource::<Registry>()
            .by_lump
            .iter()
            .filter_map(|slot| slot.as_ref().copied())
            .filter_map(|entity| self.world.get::<SpeakerComp>(entity))
            .filter(|speaker| speaker.0.looping_on)
            .map(|speaker| speaker.0.loop_start())
            .collect()
    }

    /// Returns presentation sound specifications for instantiated movers.
    pub fn mover_sound_specs(&self) -> Vec<crate::sound::MoverSound> {
        self.world
            .resource::<Registry>()
            .by_lump
            .iter()
            .filter_map(|slot| slot.as_ref().copied())
            .filter_map(|entity| self.world.get::<MoverSoundComp>(entity))
            .map(|sound| sound.0.clone())
            .collect()
    }

    /// Creates or replaces a caller-managed dynamic model by `id`.
    pub fn set_dynamic_model(
        &mut self,
        id: u32,
        spec: Option<(Vec3, f32, Vec<EntityModelReference>)>,
    ) {
        let Some((origin, yaw, models)) = spec.filter(|(_, _, models)| !models.is_empty()) else {
            self.clear_dynamic_model(id);
            return;
        };
        self.set_dynamic_model_parts(id, origin, yaw, models, None);
    }

    /// Creates or replaces a dynamic model using an explicit model path and optional skin.
    pub fn set_dynamic_model_with_skin(
        &mut self,
        id: u32,
        model: &str,
        skin: Option<&str>,
        origin: Vec3,
        yaw_degrees: f32,
    ) {
        if model.is_empty() {
            self.clear_dynamic_model(id);
            return;
        }
        self.set_dynamic_model_parts(
            id,
            origin,
            yaw_degrees,
            vec![EntityModelReference {
                model: model.to_owned(),
                attach_to_tag: None,
                animated: false,
            }],
            skin.map(str::to_owned),
        );
    }

    fn set_dynamic_model_parts(
        &mut self,
        id: u32,
        origin: Vec3,
        yaw: f32,
        models: Vec<EntityModelReference>,
        skin: Option<String>,
    ) {
        let existing = self
            .world
            .query::<(bevy_ecs::entity::Entity, &DynamicModelId)>()
            .iter(&self.world)
            .find_map(|(entity, value)| (value.0 == id).then_some(entity));
        let placement = Placement {
            origin,
            angles: Vec3::new(0.0, yaw, 0.0),
        };
        let assets = EntityAssets {
            models,
            has_origin: true,
        };
        let entity_skin = EntitySkin(skin);
        if let Some(entity) = existing {
            let unchanged = self.world.get::<Placement>(entity) == Some(&placement)
                && self.world.get::<EntityAssets>(entity) == Some(&assets)
                && self.world.get::<EntitySkin>(entity) == Some(&entity_skin)
                && self
                    .world
                    .get::<EntityVisible>(entity)
                    .is_some_and(|visible| visible.0);
            if unchanged {
                return;
            }
            self.world.entity_mut(entity).insert((
                placement,
                assets,
                EntityVisible(true),
                entity_skin,
            ));
            if !self
                .world
                .entity(entity)
                .contains::<super::super::replication::NetEntity>()
            {
                self.world.entity_mut(entity).insert((
                    super::super::replication::NetEntity {
                        key: super::super::replication::NetKey::DynamicModel(id),
                        scope: super::super::replication::NetScope::Global,
                    },
                    super::super::replication::NetDirty::default(),
                ));
            }
        } else {
            self.world.spawn((
                DynamicModelId(id),
                placement,
                assets,
                EntityVisible(true),
                entity_skin,
                super::super::replication::NetEntity {
                    key: super::super::replication::NetKey::DynamicModel(id),
                    scope: super::super::replication::NetScope::Global,
                },
                super::super::replication::NetDirty::default(),
            ));
        }
    }

    /// Removes a caller-managed dynamic model, recording a replication tombstone.
    pub fn clear_dynamic_model(&mut self, id: u32) {
        let entity = self
            .world
            .query::<(bevy_ecs::entity::Entity, &DynamicModelId)>()
            .iter(&self.world)
            .find_map(|(entity, value)| (value.0 == id).then_some(entity));
        if let Some(entity) = entity {
            super::super::replication::record_despawn(
                &mut self.world,
                super::super::replication::NetKey::DynamicModel(id),
            );
            self.world.despawn(entity);
        }
    }
    /// Returns visible caller-managed dynamic models in ascending ID order.
    pub fn dynamic_models(&self) -> Vec<crate::entities::DynamicModelView> {
        let Some(mut query) = self.world.try_query::<(
            &DynamicModelId,
            &Placement,
            &EntityAssets,
            &EntityVisible,
            Option<&EntitySkin>,
        )>() else {
            return Vec::new();
        };
        let mut models: Vec<_> = query
            .iter(&self.world)
            .filter(|(_, _, _, visible, _)| visible.0)
            .map(
                |(id, placement, assets, _, skin)| crate::entities::DynamicModelView {
                    id: id.0,
                    origin: placement.origin,
                    yaw_degrees: placement.angles[1],
                    models: assets.models.clone(),
                    skin: skin.and_then(|skin| skin.0.clone()),
                },
            )
            .collect();
        models.sort_unstable_by_key(|model| model.id);
        models
    }
}
