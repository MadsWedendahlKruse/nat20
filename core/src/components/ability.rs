use std::{
    collections::{HashMap, HashSet},
    hash::Hash,
    str::FromStr,
};

use crate::{
    components::modifier::{FlatModifiable, FlatModifierMap, KeyedFlatModifiable},
    registry::serialize::schema::impl_string_schema,
};

use super::modifier::ModifierSource;

use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use strum::{Display, EnumIter, IntoEnumIterator};

#[derive(
    EnumIter,
    Hash,
    Eq,
    PartialEq,
    Debug,
    Clone,
    Copy,
    Display,
    PartialOrd,
    Ord,
    Serialize,
    Deserialize,
)]
#[serde(try_from = "String", into = "String")]
pub enum Ability {
    Strength = 0,
    Dexterity = 1,
    Constitution = 2,
    Intelligence = 3,
    Wisdom = 4,
    Charisma = 5,
}

impl Ability {
    pub fn acronym(&self) -> &'static str {
        match self {
            Ability::Strength => "STR",
            Ability::Dexterity => "DEX",
            Ability::Constitution => "CON",
            Ability::Intelligence => "INT",
            Ability::Wisdom => "WIS",
            Ability::Charisma => "CHA",
        }
    }

    pub fn set() -> HashSet<Ability> {
        Ability::iter().collect()
    }
}

impl FromStr for Ability {
    type Err = String;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        match s.to_lowercase().as_str() {
            "strength" | "str" => Ok(Ability::Strength),
            "dexterity" | "dex" => Ok(Ability::Dexterity),
            "constitution" | "con" => Ok(Ability::Constitution),
            "intelligence" | "int" => Ok(Ability::Intelligence),
            "wisdom" | "wis" => Ok(Ability::Wisdom),
            "charisma" | "cha" => Ok(Ability::Charisma),
            _ => Err(format!("Unknown ability: {}", s)),
        }
    }
}

impl TryFrom<String> for Ability {
    type Error = String;

    fn try_from(value: String) -> Result<Self, Self::Error> {
        Ability::from_str(&value)
    }
}

impl From<Ability> for String {
    fn from(ability: Ability) -> Self {
        ability.to_string().to_lowercase()
    }
}

impl_string_schema!(
    Ability,
    "Ability",
    "description": "An ability, by full name or acronym (`str`, `dex`, ...), case-insensitive.",
    "examples": ["strength", "dexterity", "constitution", "intelligence", "wisdom", "charisma"]
);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct AbilityScore {
    pub ability: Ability,
    pub base: i32,
    modifiers: FlatModifierMap,
}

impl AbilityScore {
    pub fn default(ability: Ability) -> Self {
        Self {
            ability,
            base: 10,
            modifiers: FlatModifierMap::default(),
        }
    }

    pub fn new(ability: Ability, base: i32) -> Self {
        Self {
            ability,
            base,
            modifiers: FlatModifierMap::default(),
        }
    }

    /// The total is what the rules say: (score - 10) / 2, rounded down. Each source is
    /// listed with the difference it makes, since halving them one by one would lose the
    /// +1 from e.g. a feat that brings a 15 up to 16.
    pub fn ability_modifier(&self) -> FlatModifierMap {
        // Plain division rounds towards zero, i.e. up for scores below 10
        let modifier_for = |score: i32| (score - 10).div_euclid(2);

        let mut ability_modifiers = FlatModifierMap::default();
        ability_modifiers.add_modifier(
            ModifierSource::Ability(self.ability),
            modifier_for(self.base),
        );

        let mut score = self.base;
        for (source, value) in self.modifiers.iter() {
            let previous = modifier_for(score);
            score += value;
            ability_modifiers.add_modifier(source.clone(), modifier_for(score) - previous);
        }
        ability_modifiers
    }
}

impl FlatModifiable for AbilityScore {
    fn modifiers(&self) -> &FlatModifierMap {
        &self.modifiers
    }

    fn modifiers_mut(&mut self) -> &mut FlatModifierMap {
        &mut self.modifiers
    }

    fn total(&self) -> i32 {
        self.base + self.modifiers.total()
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, JsonSchema)]
pub struct AbilityScoreDistribution {
    pub scores: HashMap<Ability, u8>,
    pub plus_2_bonus: Ability,
    pub plus_1_bonus: Ability,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct AbilityScoreMap {
    pub scores: HashMap<Ability, AbilityScore>,
}

impl Default for AbilityScoreMap {
    fn default() -> Self {
        Self::new()
    }
}

impl AbilityScoreMap {
    pub fn new() -> Self {
        let mut scores = HashMap::new();
        for ability in Ability::iter() {
            scores.insert(ability, AbilityScore::default(ability));
        }
        Self { scores }
    }

    pub fn get(&self, ability: &Ability) -> &AbilityScore {
        self.scores.get(ability).unwrap()
    }

    fn get_mut(&mut self, ability: &Ability) -> &mut AbilityScore {
        self.scores.get_mut(ability).unwrap()
    }

    pub fn set(&mut self, ability: Ability, score: AbilityScore) {
        self.scores.insert(ability, score);
    }

    pub fn ability_modifier(&self, ability: &Ability) -> FlatModifierMap {
        self.get(ability).ability_modifier()
    }

    pub fn get_max_score(&self, abilities: &[Ability]) -> (Ability, i32) {
        let mut max_ability = abilities[0];
        let mut max_score = self.get(&max_ability).base;
        for &ability in abilities.iter().skip(1) {
            let score = self.get(&ability).base;
            if score > max_score {
                max_score = score;
                max_ability = ability;
            }
        }
        (max_ability, max_score)
    }
}

impl KeyedFlatModifiable<Ability> for AbilityScoreMap {
    type Entry = AbilityScore;

    fn entry(&self, key: &Ability) -> &AbilityScore {
        self.get(key)
    }

    fn entry_mut(&mut self, key: &Ability) -> &mut AbilityScore {
        self.get_mut(key)
    }
}

impl From<AbilityScoreDistribution> for AbilityScoreMap {
    fn from(distribution: AbilityScoreDistribution) -> Self {
        let mut scores = HashMap::new();
        for (ability, score) in distribution.scores {
            let mut base = score;
            if ability == distribution.plus_2_bonus {
                base += 2;
            } else if ability == distribution.plus_1_bonus {
                base += 1;
            }
            scores.insert(ability, AbilityScore::new(ability, base as i32));
        }
        Self { scores }
    }
}

impl From<HashMap<Ability, u8>> for AbilityScoreMap {
    fn from(scores: HashMap<Ability, u8>) -> Self {
        let mut map = AbilityScoreMap::new();
        for (ability, score) in scores {
            map.set(ability, AbilityScore::new(ability, score as i32));
        }
        map
    }
}

#[cfg(test)]
mod tests {
    use rstest::rstest;

    use crate::components::id::ItemId;

    use super::*;

    #[rstest]
    #[case::lowest(1, &[], -5)]
    #[case::odd_below_ten(9, &[], -1)]
    #[case::even_below_ten(8, &[], -1)]
    #[case::ten(10, &[], 0)]
    #[case::odd_above_ten(15, &[], 2)]
    #[case::bonus_completes_a_pair(15, &[1], 3)]
    #[case::bonus_is_not_enough(16, &[1], 3)]
    #[case::bonuses_add_up(14, &[1, 1], 3)]
    #[case::penalty(16, &[-1], 2)]
    fn ability_modifier_rounds_down(
        #[case] base: i32,
        #[case] bonuses: &[i32],
        #[case] expected: i32,
    ) {
        let mut ability_score = AbilityScore::new(Ability::Strength, base);
        for (i, bonus) in bonuses.iter().enumerate() {
            let item = ItemId::new("nat20_core", format!("item.ring_{i}"));
            ability_score.add_modifier(ModifierSource::Item(item), *bonus);
        }
        assert_eq!(ability_score.ability_modifier().total(), expected);
    }

    #[test]
    fn ability_modifier() {
        let ability_score = AbilityScore::new(Ability::Strength, 16);
        let modifier = ability_score.ability_modifier();
        assert_eq!(modifier.total(), 3); // (16 - 10) / 2 = 3
        println!("{:?}", modifier);
    }

    #[test]
    fn ability_total() {
        let mut ability_score = AbilityScore::new(Ability::Dexterity, 14);
        ability_score.modifiers.add_modifier(
            ModifierSource::Item(ItemId::new("nat20_core", "item.ring_of_dexterity")),
            2,
        );
        assert_eq!(ability_score.total(), 16); // 14 + 2 = 16
        assert_eq!(ability_score.ability_modifier().total(), 3); // (16 - 10) / 2 = 3
    }

    #[test]
    fn ability_score_set() {
        let mut ability_scores = AbilityScoreMap::new();
        ability_scores.set(
            Ability::Dexterity,
            AbilityScore::new(Ability::Dexterity, 15),
        );
        ability_scores.add_modifier(
            &Ability::Dexterity,
            ModifierSource::Item(ItemId::new("nat20_core", "item.ring_of_dexterity")),
            2,
        );

        assert_eq!(ability_scores.total(&Ability::Dexterity), 17);
        assert_eq!(
            ability_scores.ability_modifier(&Ability::Dexterity).total(),
            3
        );
    }

    #[test]
    fn ability_score_set_modifier() {
        let mut ability_scores = AbilityScoreMap::new();
        ability_scores.set(Ability::Strength, AbilityScore::new(Ability::Strength, 17));
        ability_scores.add_modifier(
            &Ability::Strength,
            ModifierSource::Item(ItemId::new("nat20_core", "item.ring_of_strength")),
            2,
        );

        assert_eq!(ability_scores.total(&Ability::Strength), 19);
        assert_eq!(
            ability_scores.ability_modifier(&Ability::Strength).total(),
            4
        );
    }

    #[test]
    fn ability_score_set_multiple_abilities() {
        let mut ability_scores = AbilityScoreMap::new();
        ability_scores.set(
            Ability::Dexterity,
            AbilityScore::new(Ability::Dexterity, 15),
        );
        ability_scores.set(Ability::Strength, AbilityScore::new(Ability::Strength, 17));
        ability_scores.set(Ability::Charisma, AbilityScore::new(Ability::Charisma, 8));

        assert_eq!(ability_scores.total(&Ability::Dexterity), 15);
        assert_eq!(ability_scores.total(&Ability::Strength), 17);
        assert_eq!(ability_scores.total(&Ability::Charisma), 8);
    }

    #[test]
    fn ability_score_set_remove_modifier() {
        let mut ability_scores = AbilityScoreMap::new();
        ability_scores.set(
            Ability::Dexterity,
            AbilityScore::new(Ability::Dexterity, 15),
        );
        ability_scores.add_modifier(
            &Ability::Dexterity,
            ModifierSource::Item(ItemId::new("nat20_core", "item.ring_of_dexterity")),
            2,
        );

        assert_eq!(ability_scores.total(&Ability::Dexterity), 17);
        ability_scores.remove_modifier(
            &Ability::Dexterity,
            &ModifierSource::Item(ItemId::new("nat20_core", "item.ring_of_dexterity")),
        );
        assert_eq!(ability_scores.total(&Ability::Dexterity), 15);
    }
}
