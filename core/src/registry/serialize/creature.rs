use std::collections::HashMap;

use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

use crate::{
    components::{
        ability::{Ability, AbilityScoreMap},
        faction::FactionSet,
        health::hit_points::HitPoints,
        id::{AIControllerId, ActionId, EffectId, IdProvider, ItemId, MonsterId, Name},
        level::ChallengeRating,
        skill::Skill,
        species::{CreatureSize, CreatureType},
        speed::Speed,
    },
    entities::creature::Monster,
    registry::serialize::quantity::LengthExpressionDefinition,
};

/// Defines the ability scores for a creature.
/// Each ability is defined as an explicit field, so you're forced to fill it out
/// in the JSON file.
#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
pub struct AbilityScoreDefinition {
    pub strength: u8,
    pub dexterity: u8,
    pub constitution: u8,
    pub intelligence: u8,
    pub wisdom: u8,
    pub charisma: u8,
}

impl From<AbilityScoreDefinition> for AbilityScoreMap {
    fn from(def: AbilityScoreDefinition) -> Self {
        AbilityScoreMap::from(HashMap::from([
            (Ability::Strength, def.strength),
            (Ability::Dexterity, def.dexterity),
            (Ability::Constitution, def.constitution),
            (Ability::Intelligence, def.intelligence),
            (Ability::Wisdom, def.wisdom),
            (Ability::Charisma, def.charisma),
        ]))
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
pub struct MonsterDefinition {
    pub id: MonsterId,
    // TODO: Should the name actually be derived from the ID?
    pub name: String,
    pub brain: AIControllerId,
    pub challenge_rating: ChallengeRating,
    pub hit_points: u32,
    pub size: CreatureSize,
    pub creature_type: CreatureType,
    pub speed: LengthExpressionDefinition,
    pub abilities: AbilityScoreDefinition,
    pub factions: FactionSet,
    /// How hard it is to wound without armor: the Armor Class from its stat block, which
    /// already includes Dexterity. Any armor in its `gear` is used instead. If left out
    /// it's 10 + Dexterity.
    #[serde(default)]
    pub unarmored_armor_class: Option<i32>,
    /// Leave it out for creatures that can't use items at all, like a wolf. They also
    /// can't make weapon attacks or unarmed strikes.
    #[serde(default)]
    pub gear: Option<Vec<ItemId>>,
    #[serde(default)]
    pub actions: Vec<ActionId>,
    #[serde(default)]
    pub skills: HashMap<Skill, i32>,
    #[serde(default)]
    pub effects: Vec<EffectId>,
}

impl IdProvider for MonsterDefinition {
    type Id = MonsterId;

    fn id(&self) -> &Self::Id {
        &self.id
    }
}

impl From<MonsterDefinition> for Monster {
    fn from(def: MonsterDefinition) -> Self {
        Self::new(
            Name::new(def.name),
            def.brain,
            def.challenge_rating,
            HitPoints::new(def.hit_points),
            def.size,
            def.creature_type,
            Speed::new(def.speed.evaluate_constant().expect(&format!(
                "Failed to evaluate speed expression for monster {}",
                def.id
            ))),
            def.abilities.into(),
            def.factions,
        )
    }
}
