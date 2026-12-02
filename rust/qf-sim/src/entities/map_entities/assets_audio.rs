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
    ///
    /// A `None` specification or an empty model list removes the existing
    /// dynamic entity for that ID. A nonempty list updates origin, yaw and
    /// model references; `yaw` is stored in degrees.
    pub fn set_dynamic_model(
        &mut self,
        id: u32,
        spec: Option<(Vec3, f32, Vec<EntityModelReference>)>,
    ) {
        let existing = self
            .world
            .query::<(bevy_ecs::entity::Entity, &DynamicModelId)>()
            .iter(&self.world)
            .find_map(|(entity, dynamic)| (dynamic.0 == id).then_some(entity));
        let Some((origin, yaw, models)) = spec.filter(|(_, _, models)| !models.is_empty()) else {
            if let Some(entity) = existing {
                self.world.despawn(entity);
            }
            return;
        };
        let bundle = (
            DynamicModelId(id),
            Placement {
                origin,
                angles: Vec3::new(0.0, yaw, 0.0),
            },
            EntityAssets {
                models,
                has_origin: true,
            },
            EntityVisible(true),
            EntitySkin(None),
        );
        match existing {
            Some(entity) => {
                self.world.entity_mut(entity).insert(bundle);
            }
            None => {
                self.world.spawn(bundle);
            }
        }
    }

    /// Returns visible caller-managed dynamic models in ascending ID order.
    ///
    /// The bomb objective's internal dynamic model is also included when
    /// `DynamicModelId(0)` is active and visible.
    pub fn dynamic_models(&self) -> Vec<crate::entities::DynamicModelView> {
        let Some(mut query) =
            self.world
                .try_query::<(&DynamicModelId, &Placement, &EntityAssets, &EntityVisible)>()
        else {
            return Vec::new();
        };
        let mut models: Vec<_> = query
            .iter(&self.world)
            .filter(|(_, _, _, visible)| visible.0)
            .map(
                |(id, placement, assets, _)| crate::entities::DynamicModelView {
                    id: id.0,
                    origin: placement.origin,
                    yaw_degrees: placement.angles[1],
                    models: assets.models.clone(),
                },
            )
            .collect();
        models.sort_unstable_by_key(|model| model.id);
        models
    }
}
