use crate::registry::registry_reference;
use hecs::Entity;
use serde::{Deserialize, Serialize};
use std::{fmt, fmt::Debug, hash::Hash, path::PathBuf, str::FromStr};
use strum::Display;

pub const DEFAULT_NAMESPACE: &str = "nat20_core";
pub const NAMESPACE_SEPARATOR: &str = "::";

#[derive(Debug, Clone, PartialEq, Eq, Hash, Display, Serialize, Deserialize)]
pub enum IdError {
    InvalidPrefix { expected: String, found: String },
    EmptyId,
}

pub trait RegistryId {
    /// The file the entry with this id has to be in, relative to its registry's
    /// folder. Every `.` after the prefix is a folder, so `effect.spell.hex.charisma`
    /// is in `spell/hex/charisma.json`.
    fn registry_path(&self) -> PathBuf;
}

macro_rules! id_newtypes {
    ($($name:ident => $prefix:literal),+) => {
        $(
            #[derive(Debug, Clone, PartialEq, Eq, Hash, PartialOrd, Ord, Serialize, Deserialize)]
            #[serde(try_from = "String", into = "String")]
            pub struct $name {
                pub(crate) namespace: String,
                pub(crate) id: String,
            }

            impl $name {
                 /// The required id prefix for this type, e.g. `ClassId` -> "class".
                pub const PREFIX: &'static str = $prefix;

                pub fn new(namespace: impl Into<String>, id: impl Into<String>) -> Self {
                    Self {
                        namespace: namespace.into(),
                        id: id.into(),
                    }
                }

                pub fn namespace(&self) -> &str {
                    &self.namespace
                }

                pub fn id(&self) -> &str {
                    &self.id
                }
            }

            impl FromStr for $name {
                type Err = IdError;

                fn from_str(s: &str) -> Result<Self, IdError> {
                    let parts: Vec<&str> = s.splitn(2, NAMESPACE_SEPARATOR).collect();
                    let (namespace, id) = if parts.len() != 2 {
                        (DEFAULT_NAMESPACE, parts[0])
                    } else {
                        (parts[0], parts[1])
                    };
                    if !id.starts_with(Self::PREFIX) {
                        return Err(IdError::InvalidPrefix {
                            expected: Self::PREFIX.into(),
                            found: id.to_string(),
                        });
                    }
                    if id.trim().is_empty() {
                        return Err(IdError::EmptyId);
                    }

                    let parsed = Self::new(namespace.to_string(), id.to_string());

                    // Record the parsed ID (usually through deserializing a file)
                    // in the global `ReferenceRecorder`, so we can check later if it
                    // exists in the registry.
                    // This seems a little bit illegal, but also a little bit clever
                    // at the same time?
                    registry_reference::record_id(|| Id::$name(parsed.clone()));

                    Ok(parsed)
                }
            }

            impl RegistryId for $name {
                fn registry_path(&self) -> PathBuf {
                    self.id
                        .strip_prefix(Self::PREFIX)
                        .and_then(|name| name.strip_prefix('.'))
                        .unwrap_or(&self.id)
                        .split('.')
                        .collect::<PathBuf>()
                        .with_extension("json")
                }
            }

            impl From<&str> for $name {
                fn from(value: &str) -> Self {
                    value.parse().unwrap_or_else(|err| panic!("Failed to parse {} from string '{}': {:?}", stringify!($name), value, err))
                }
            }

            impl fmt::Display for $name {
                fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
                    write!(f, "{}{}{}", self.namespace, NAMESPACE_SEPARATOR, self.id)
                }
            }

            impl TryFrom<String> for $name {
                type Error = IdError;

                fn try_from(value: String) -> Result<Self, Self::Error> {
                    value.parse()
                }
            }

            impl From<$name> for String {
                fn from(value: $name) -> Self {
                    value.to_string()
                }
            }

            impl schemars::JsonSchema for $name {
                fn schema_name() -> std::borrow::Cow<'static, str> {
                    std::borrow::Cow::Borrowed(stringify!($name))
                }

                fn json_schema(_: &mut schemars::SchemaGenerator) -> schemars::Schema {
                    schemars::json_schema!({
                        "type": "string",
                        "description": concat!(
                            "Registry id `[namespace::]", $prefix, ".<name>`, e.g. `",
                            "nat20_core::", $prefix, ".example`. The namespace defaults to `nat20_core`."),
                        "pattern": concat!("^([A-Za-z0-9_]+::)?", $prefix, "[A-Za-z0-9_.]*$")
                    })
                }
            }
        )+

        #[derive(Debug, Clone, PartialEq, Eq, Hash)]
        pub enum Id {
            $($name($name),)+
        }

        impl FromStr for Id {
            type Err = IdError;

            fn from_str(s: &str) -> Result<Self, Self::Err> {
                $(
                    if let Ok(id) = s.parse::<$name>() {
                        return Ok(Id::$name(id));
                    }
                )+
                Err(IdError::InvalidPrefix {
                    expected: format!("one of: {}", vec![$($name::PREFIX),+].join(", ")),
                    found: s.to_string(),
                })
            }
        }

        impl fmt::Display for Id {
            fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
                match self {
                    $(Id::$name(id) => write!(f, "{}", id),)+
                }
            }
        }
    };
}

id_newtypes!(
    ClassId => "class",
    SubclassId => "subclass",
    ItemId => "item",
    EffectId => "effect",
    ResourceId => "resource",
    ActionId => "action",
    ActionVariantId => "variant",
    SpellId => "spell",
    FeatId => "feat",
    BackgroundId => "background",
    SpeciesId => "species",
    SubspeciesId => "subspecies",
    AIControllerId => "ai_controller",
    FactionId => "faction",
    MonsterId => "monster",
    ScriptId => "script",
    ZoneId => "zone"
);

impl From<SpellId> for ActionId {
    fn from(val: SpellId) -> Self {
        let id = val.id.replacen("spell", "action", 1);
        ActionId::new(val.namespace, id)
    }
}

impl From<&SpellId> for ActionId {
    fn from(val: &SpellId) -> Self {
        let id = val.id.replacen("spell", "action", 1);
        ActionId::new(val.namespace.clone(), id)
    }
}

impl From<ActionId> for SpellId {
    fn from(val: ActionId) -> Self {
        let id = val.id.replacen("action", "spell", 1);
        SpellId::new(val.namespace, id)
    }
}

impl From<&ActionId> for SpellId {
    fn from(val: &ActionId) -> Self {
        let id = val.id.replacen("action", "spell", 1);
        SpellId::new(val.namespace.clone(), id)
    }
}

pub trait IdProvider {
    type Id: Eq + Hash + Clone + Debug;

    fn id(&self) -> &Self::Id;
}

/// Name is a simple wrapper around a String to provide a type-safe way to
/// handle names when querying entities in the game world. The alternative is to
/// use a String directly, but a String can be ambiguous in terms of what it
/// represents
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct Name(String);

impl Name {
    pub fn new(name: impl Into<String>) -> Self {
        Self(name.into())
    }

    pub fn as_str(&self) -> &str {
        &self.0
    }

    pub fn to_string(&self) -> String {
        self.0.clone()
    }

    pub fn to_string_mut(&mut self) -> &mut String {
        &mut self.0
    }
}

/// An entity's lasting identity. Unlike a hecs `Entity`, which names a slot in
/// the current `World` and can be handed out again after a load, a uid is never
/// reused (see `EntityCensus`).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, Serialize, Deserialize)]
pub struct EntityUid(pub(crate) u64);

impl fmt::Display for EntityUid {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "#{}", self.0)
    }
}

/// A reference to an entity that can outlive it, e.g. in an event. Identity is
/// the `uid`: the `Entity` is only valid while the entity is alive, and after a
/// load an old event's `Entity` may name a different entity. Resolve names with
/// `EngineState::entity_name`.
#[derive(Debug, Clone, Copy, Serialize, Deserialize)]
pub struct EntityIdentifier {
    entity: Entity,
    uid: EntityUid,
}

impl PartialEq for EntityIdentifier {
    fn eq(&self, other: &Self) -> bool {
        self.uid == other.uid
    }
}

impl Eq for EntityIdentifier {}

impl Hash for EntityIdentifier {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.uid.hash(state);
    }
}

impl EntityIdentifier {
    pub fn id(&self) -> Entity {
        self.entity
    }

    pub fn uid(&self) -> EntityUid {
        self.uid
    }

    /// The entity, if it's still in the world. A stored identifier can outlive its
    /// entity, and after a load its slot may belong to someone else.
    pub fn live_entity(&self, world: &hecs::World) -> Option<Entity> {
        world
            .get::<&EntityUid>(self.entity)
            .is_ok_and(|uid| *uid == self.uid)
            .then_some(self.entity)
    }

    #[track_caller]
    pub fn from_world(world: &hecs::World, entity: Entity) -> Self {
        let uid = *world.get::<&EntityUid>(entity).unwrap_or_else(|_| {
            panic!("{entity:?} has no EntityUid; spawn it through spawn_bundle")
        });
        Self { entity, uid }
    }
}
