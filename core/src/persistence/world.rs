use std::any::TypeId;

use hecs::{
    BuiltEntityClone, Entity, EntityBuilder, EntityBuilderClone, EntityRef, World,
    serialize::row::{self, DeserializeContext, SerializeContext, try_serialize},
};
use serde::{
    Deserializer, Serializer,
    de::{IgnoredAny, MapAccess},
    ser::SerializeMap,
};
use tracing::warn;

use crate::{
    components::{
        ability::AbilityScoreMap,
        actions::{
            action::{ActionCooldownMap, ActionMap},
            execution::{ActionExecution, ExecutionMailbox},
        },
        activity::ActivityState,
        ai::{ControlledBy, PlayerControlledTag},
        damage::DamageResistances,
        effects::effect_manager::EffectManager,
        faction::FactionSet,
        health::{
            hit_points::HitPoints,
            life_state::{DeathPolicy, LifeState},
        },
        id::{
            AIControllerId, BackgroundId, EntityIdentifier, EntityUid, FeatId, Name, SpeciesId,
            SubspeciesId,
        },
        items::{
            equipment::{armor::ArmorTrainingMap, loadout::Loadout, weapon::WeaponProficiencyMap},
            inventory::Inventory,
        },
        level::{ChallengeRating, CharacterLevels, ExperienceAwarded},
        resource::ResourceMap,
        saving_throw::SavingThrowSet,
        scratchpad::Scratchpad,
        skill::SkillSet,
        species::{CreatureSize, CreatureType},
        speed::Speed,
        spells::spellbook::Spellbook,
        time::EntityClock,
    },
    entities::{item::WorldItem, projectile::ProjectileData},
    registry::registry_reference,
    systems::{combat::CombatState, entities::EntityKind, geometry::Pose, time::RestKind},
};

struct WorldSaveContext;

/// Generate both the serialization and deserialization implementations at the same
/// time so we don't forget one of them
macro_rules! saved_components {
    ($($key:literal => $ty:ty,)*) => {
        impl SerializeContext for WorldSaveContext {
            fn serialize_entity<S>(
                &mut self,
                entity: EntityRef<'_>,
                mut map: S,
            ) -> Result<S::Ok, S::Error>
            where
                S: SerializeMap,
            {
                $(try_serialize::<$ty, _, _>(&entity, $key, &mut map)?;)*
                map.end()
            }
        }

        impl DeserializeContext for WorldSaveContext {
            fn deserialize_entity<'de, M>(
                &mut self,
                mut map: M,
                entity: &mut EntityBuilder,
            ) -> Result<(), M::Error>
            where
                M: MapAccess<'de>,
            {
                let (result, references) = registry_reference::record_references_scoped(|| {
                    while let Some(key) = map.next_key::<String>()? {
                        match key.as_str() {
                            $($key => {
                                entity.add::<$ty>(
                                    registry_reference::with_label($key, || {
                                        map.next_value()
                                    })?
                                );
                            })*
                            other => {
                                warn!("Entity has unknown field: {}", other);
                                let _: IgnoredAny = map.next_value()?;
                            }
                        }
                    }
                    Ok(())
                });

                let name = entity
                    .get::<&Name>()
                    .map_or_else(|| "<unnamed>".to_string(), |name| name.to_string());
                registry_reference::merge_references(name.as_str(), references);

                result?;

                if let Some(transient) = transient_components(entity.get::<&EntityKind>()) {
                    entity.add_bundle(transient);
                }

                Ok(())
            }
        }

        /// Clone what a save would carry for `entity`, as a bundle that can be spawned
        /// any number of times (`&snapshot` is the `DynamicBundle`)
        pub fn snapshot(world: &World, entity: Entity) -> BuiltEntityClone {
            let entity_ref = world
                .entity(entity)
                .unwrap_or_else(|_| panic!("Can't snapshot {entity:?}, it doesn't exist"));
            let mut builder = EntityBuilderClone::new();
            $(
                if let Some(component) = entity_ref.get::<&$ty>() {
                    builder.add::<$ty>((*component).clone());
                }
            )*
            if let Some(transient) = transient_components(builder.get::<&EntityKind>()) {
                builder.add_bundle(transient);
            }
            builder.build()
        }

        /// Keep track of which components are saved by this macro
        fn is_saved(type_id: TypeId) -> bool {
            [$(TypeId::of::<$ty>()),*].contains(&type_id)
        }
    };
}

saved_components! {
    "uid" => EntityUid,
    "entity_kind" => EntityKind,
    "player_controlled" => PlayerControlledTag,
    "controlled_by" => ControlledBy,
    "brain" => AIControllerId,
    "pose" => Pose,
    "time" => EntityClock,
    "activity_state" => ActivityState,
    "combat_state" => CombatState,
    "name" => Name,
    "species" => SpeciesId,
    "subspecies" => Option<SubspeciesId>,
    "challenge_rating" => ChallengeRating,
    "experience_awarded" => ExperienceAwarded,
    "size" => CreatureSize,
    "creature_type" => CreatureType,
    "speed" => Speed,
    "background" => BackgroundId,
    "levels" => CharacterLevels,
    "hit_points" => HitPoints,
    "life_state" => LifeState,
    "death_policy" => DeathPolicy,
    "ability_scores" => AbilityScoreMap,
    "skills" => SkillSet,
    "saving_throws" => SavingThrowSet,
    "resistances" => DamageResistances,
    "weapon_proficiencies" => WeaponProficiencyMap,
    "armor_training" => ArmorTrainingMap,
    "inventory" => Inventory,
    "loadout" => Loadout,
    "spellbook" => Spellbook,
    "resources" => ResourceMap,
    "effects" => EffectManager,
    "feats" => Vec<FeatId>,
    "actions" => ActionMap,
    "execution_mailbox" => ExecutionMailbox,
    "cooldowns" => ActionCooldownMap,
    "factions" => FactionSet,
    "scratchpad" => Scratchpad,
    "resting" => Option<RestKind>,
    "projectile_data" => ProjectileData,
    "world_item" => WorldItem,
}

/// Components that are always empty at a save point, so they're rebuilt rather than saved
fn transient_components(entity_kind: Option<&EntityKind>) -> Option<(Option<ActionExecution>,)> {
    entity_kind
        .is_some_and(|kind| kind.is_creature())
        .then_some((None,))
}

/// Whether a component of the given type is expected to be saved
pub fn should_save(type_id: TypeId) -> bool {
    is_saved(type_id) || type_id == TypeId::of::<Option<ActionExecution>>()
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum WorldSaveBlocker {
    ActionExecutionInProgress { actor: EntityIdentifier },
}

pub fn can_save(world: &World) -> Result<(), WorldSaveBlocker> {
    for (_, action_execution) in world.query::<&Option<ActionExecution>>().iter() {
        if let Some(action_execution) = action_execution {
            return Err(WorldSaveBlocker::ActionExecutionInProgress {
                actor: action_execution.action.actor.clone(),
            });
        }
    }

    Ok(())
}

/// These two are shaped for `#[serde(with = "world")]`

pub(crate) fn serialize<S: Serializer>(world: &World, serializer: S) -> Result<S::Ok, S::Error> {
    row::serialize(world, &mut WorldSaveContext, serializer)
}

pub(crate) fn deserialize<'de, D: Deserializer<'de>>(deserializer: D) -> Result<World, D::Error> {
    row::deserialize(&mut WorldSaveContext, deserializer)
}
