use std::any::TypeId;

use hecs::{
    BuiltEntityClone, Entity, EntityBuilder, EntityBuilderClone, EntityRef, NoSuchEntity, World,
    serialize::row::{self, DeserializeContext, SerializeContext, try_serialize},
};
use serde::{
    Deserialize, Deserializer, Serialize, Serializer,
    de::{Error, MapAccess},
    ser::SerializeMap,
};

use crate::{
    components::{
        ability::AbilityScoreMap,
        actions::{
            action::{ActionCooldownMap, ActionMap},
            execution::{ActionExecutor, Executing},
        },
        activity::ActivityState,
        conjured::Conjured,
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
            equipment::{
                armor::{ArmorTrainingMap, UnarmoredArmorClass},
                loadout::Loadout,
                weapon::WeaponProficiencyMap,
            },
            inventory::Inventory,
        },
        level::{ChallengeRating, CharacterLevels, ExperienceAwarded},
        ownership::OwnedBy,
        resource::ResourceMap,
        saving_throw::SavingThrowSet,
        scratchpad::Scratchpad,
        skill::SkillSet,
        species::{CreatureSize, CreatureType},
        speed::Speed,
        spells::spellbook::Spellbook,
        time::EntityClock,
    },
    engine::engine_state::EngineState,
    entities::{
        item::WorldItem,
        projectile::ProjectileData,
        zone::{ZoneInstance, ZoneOccupants, ZoneTriggers},
    },
    registry::registry_reference,
    systems::{self, combat::CombatState, entities::EntityKind, geometry::Pose, time::RestKind},
};

struct WorldSaveContext;

/// Generate everything that has to know all the components at the same time, so we
/// don't forget one of them somewhere
macro_rules! saved_components {
    ($($key:literal => $variant:ident($ty:ty),)*) => {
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
                                return Err(M::Error::custom(format!(
                                    "unknown component `{other}`"
                                )));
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

        /// Clone what a save would carry for `entity`. Only `EntitySnapshot` should need
        /// this, since spawning the bundle by itself loses the effects' listeners.
        fn clone_components(world: &World, entity: Entity) -> BuiltEntityClone {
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

        /// Any one of the saved components, for when they're handled individually
        /// rather than as a whole entity
        #[derive(Debug, Clone, Serialize, Deserialize)]
        pub enum SavedComponent {
            $(#[serde(rename = $key)] $variant($ty),)*
        }

        impl SavedComponent {
            pub fn insert(self, world: &mut World, entity: Entity) -> Result<(), NoSuchEntity> {
                match self {
                    $(SavedComponent::$variant(component) => world.insert_one(entity, component),)*
                }
            }

            pub fn add_to(self, builder: &mut EntityBuilder) {
                match self {
                    $(SavedComponent::$variant(component) => {
                        builder.add(component);
                    })*
                }
            }
        }

        #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
        pub enum SavedComponentKey {
            $(#[serde(rename = $key)] $variant,)*
        }

        impl SavedComponentKey {
            pub const ALL: &[SavedComponentKey] = &[$(SavedComponentKey::$variant,)*];

            pub fn get(self, entity: EntityRef<'_>) -> Option<SavedComponent> {
                match self {
                    $(SavedComponentKey::$variant => entity
                        .get::<&$ty>()
                        .map(|component| SavedComponent::$variant((*component).clone())),)*
                }
            }

            /// Only the component itself, without its key
            pub fn serialize_from<S: Serializer>(
                self,
                entity: EntityRef<'_>,
                serializer: S,
            ) -> Option<Result<S::Ok, S::Error>> {
                match self {
                    $(SavedComponentKey::$variant => entity
                        .get::<&$ty>()
                        .map(|component| component.serialize(serializer)),)*
                }
            }

            /// Does nothing if the entity doesn't have the component
            pub fn remove(self, world: &mut World, entity: Entity) {
                match self {
                    $(SavedComponentKey::$variant => {
                        world.remove_one::<$ty>(entity).ok();
                    })*
                }
            }
        }

        /// Keep track of which components are saved by this macro
        fn is_saved(type_id: TypeId) -> bool {
            [$(TypeId::of::<$ty>()),*].contains(&type_id)
        }
    };
}

saved_components! {
    "uid" => Uid(EntityUid),
    "entity_kind" => EntityKind(EntityKind),
    "owned_by" => OwnedBy(OwnedBy),
    "brain" => Brain(AIControllerId),
    "pose" => Pose(Pose),
    "time" => Time(EntityClock),
    "activity_state" => ActivityState(ActivityState),
    "combat_state" => CombatState(CombatState),
    "name" => Name(Name),
    "species" => Species(SpeciesId),
    "subspecies" => Subspecies(Option<SubspeciesId>),
    "challenge_rating" => ChallengeRating(ChallengeRating),
    "experience_awarded" => ExperienceAwarded(ExperienceAwarded),
    "size" => Size(CreatureSize),
    "creature_type" => CreatureType(CreatureType),
    "speed" => Speed(Speed),
    "background" => Background(BackgroundId),
    "levels" => Levels(CharacterLevels),
    "hit_points" => HitPoints(HitPoints),
    "life_state" => LifeState(LifeState),
    "death_policy" => DeathPolicy(DeathPolicy),
    "ability_scores" => AbilityScores(AbilityScoreMap),
    "skills" => Skills(SkillSet),
    "saving_throws" => SavingThrows(SavingThrowSet),
    "resistances" => Resistances(DamageResistances),
    "weapon_proficiencies" => WeaponProficiencies(WeaponProficiencyMap),
    "armor_training" => ArmorTraining(ArmorTrainingMap),
    "unarmored_armor_class" => UnarmoredArmorClass(UnarmoredArmorClass),
    "inventory" => Inventory(Inventory),
    "loadout" => Loadout(Loadout),
    "spellbook" => Spellbook(Spellbook),
    "resources" => Resources(ResourceMap),
    "effects" => Effects(EffectManager),
    "feats" => Feats(Vec<FeatId>),
    "actions" => Actions(ActionMap),
    "cooldowns" => Cooldowns(ActionCooldownMap),
    "factions" => Factions(FactionSet),
    "scratchpad" => Scratchpad(Scratchpad),
    "resting" => Resting(Option<RestKind>),
    "projectile_data" => ProjectileData(ProjectileData),
    "world_item" => WorldItem(WorldItem),
    "conjured" => Conjured(Conjured),
    "zone" => Zone(ZoneInstance),
    "zone_occupants" => ZoneOccupants(ZoneOccupants),
    "zone_triggers" => ZoneTriggers(ZoneTriggers),
    // Never in a save, but replicas need it
    "executing" => Executing(Executing),
}

/// Only used while executing an action, so it's always empty at a save point and
/// rebuilt rather than saved
type TransientComponents = (ActionExecutor,);

pub(crate) fn transient_components(
    entity_kind: Option<&EntityKind>,
) -> Option<TransientComponents> {
    entity_kind
        .is_some_and(|kind| kind.is_creature() || *kind == EntityKind::Zone)
        .then(Default::default)
}

/// Whether a component of the given type is expected to be saved
pub fn should_save(type_id: TypeId) -> bool {
    is_saved(type_id) || type_id == TypeId::of::<ActionExecutor>()
}

/// A copy of everything a save would carry for one entity. It can only be put back
/// under the id it was taken from, since its effects can refer to that id.
pub struct EntitySnapshot {
    entity: Entity,
    components: BuiltEntityClone,
}

impl EntitySnapshot {
    pub fn take(world: &World, entity: Entity) -> Self {
        Self {
            entity,
            components: clone_components(world, entity),
        }
    }

    /// Puts the entity back as it was, replacing whatever it has become since. The
    /// listeners of its effects are closures, so they can't be in the snapshot.
    pub fn restore(&self, engine_state: &mut EngineState) {
        systems::entities::unregister_listeners(engine_state, self.entity);
        engine_state.world.spawn_at(self.entity, &self.components);
        systems::entities::register_listeners(engine_state, self.entity);
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum WorldSaveBlocker {
    ActionExecutionInProgress { actor: EntityIdentifier },
}

pub fn can_save(world: &World) -> Result<(), WorldSaveBlocker> {
    // Clients save from their replica, which has neither the execution itself nor
    // anything else that isn't replicated
    for (entity, (executing, activity)) in world
        .query::<(Option<&Executing>, Option<&ActivityState>)>()
        .iter()
    {
        if executing.is_some() || activity.is_some_and(ActivityState::is_acting) {
            return Err(WorldSaveBlocker::ActionExecutionInProgress {
                actor: EntityIdentifier::from_world(world, entity),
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
