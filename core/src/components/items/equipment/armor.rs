use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use strum::{Display, EnumIter};

use crate::{
    components::{
        ability::{Ability, AbilityScoreMap},
        id::EffectId,
        items::{
            equipment::slots::{EquipmentSlot, SlotProvider},
            item::Item,
        },
        modifier::{FlatModifiable, FlatModifierMap, ModifierSource},
        proficiency::BinaryProficiencyMap,
    },
    registry::serialize::{
        item::{ArmorDefinition, ShieldDefinition},
        schema::impl_schema_via,
    },
};

pub const DEFAULT_ARMOR_CLASS: i32 = 10;

/// How hard a creature is to wound without armor, before its Dexterity. Only creatures
/// that are tougher (or softer) than `DEFAULT_ARMOR_CLASS` have it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub struct UnarmoredArmorClass(i32);

impl UnarmoredArmorClass {
    /// Stat blocks only have the total, which already includes Dexterity
    pub fn from_total(total: i32, ability_scores: &AbilityScoreMap) -> Self {
        Self(total - ability_scores.ability_modifier(&Ability::Dexterity).total())
    }
}

impl Default for UnarmoredArmorClass {
    fn default() -> Self {
        Self(DEFAULT_ARMOR_CLASS)
    }
}

#[derive(
    Debug, Clone, PartialEq, Eq, Hash, Display, EnumIter, Serialize, Deserialize, JsonSchema,
)]
#[serde(rename_all = "snake_case")]
pub enum ArmorType {
    Clothing,
    Light,
    Medium,
    Heavy,
    /// Only a training key: a shield is its own item type, never an `Armor`
    Shield,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum ArmorDexterityBonus {
    #[default]
    Unlimited, // No limit on Dexterity bonus
    Limited(u8), // Maximum Dexterity bonus allowed
}

impl ArmorDexterityBonus {
    pub fn max_bonus(&self) -> u8 {
        match self {
            ArmorDexterityBonus::Unlimited => u8::MAX,
            ArmorDexterityBonus::Limited(max) => *max,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct ArmorClass {
    value: FlatModifierMap,
    pub dexterity_bonus: ArmorDexterityBonus,
}

impl ArmorClass {
    pub fn new(
        base_value: i32,
        base_source: ModifierSource,
        dexterity_bonus: ArmorDexterityBonus,
    ) -> Self {
        Self {
            value: FlatModifierMap::from(base_source, base_value),
            dexterity_bonus,
        }
    }

    pub fn unarmored(base: UnarmoredArmorClass, ability_scores: &AbilityScoreMap) -> Self {
        Self::new(base.0, ModifierSource::Base, ArmorDexterityBonus::Unlimited)
            .with_dexterity(ability_scores)
    }

    fn with_dexterity(mut self, ability_scores: &AbilityScoreMap) -> Self {
        self.add_modifier(
            ModifierSource::Ability(Ability::Dexterity),
            ability_scores.ability_modifier(&Ability::Dexterity).total(),
        );
        self
    }
}

impl FlatModifiable for ArmorClass {
    fn modifiers(&self) -> &FlatModifierMap {
        &self.value
    }

    fn modifiers_mut(&mut self) -> &mut FlatModifierMap {
        &mut self.value
    }

    fn add_modifier<T>(&mut self, source: ModifierSource, value: T)
    where
        T: Into<i32>,
    {
        let mut value = value.into();
        if source == ModifierSource::Ability(Ability::Dexterity) {
            // Ensure that Dexterity bonus does not exceed max dexterity bonus
            let max_dexterity_bonus = self.dexterity_bonus.max_bonus() as i32;
            if value > max_dexterity_bonus {
                value = max_dexterity_bonus;
            }
        }
        self.value.add_modifier(source, value);
    }
}

impl_schema_via!(Armor, ArmorDefinition);

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(try_from = "ArmorDefinition")]
pub struct Armor {
    pub item: Item,
    pub armor_type: ArmorType,
    pub armor_class: i32,
    pub dexterity_bonus: ArmorDexterityBonus,
    pub effects: Vec<EffectId>,
}

impl Armor {
    fn new(
        item: Item,
        armor_type: ArmorType,
        armor_class: i32,
        dexterity_bonus: ArmorDexterityBonus,
        stealth_disadvantage: bool,
        mut effects: Vec<EffectId>,
    ) -> Armor {
        if stealth_disadvantage {
            effects.push(EffectId::new(
                "nat20_core",
                "effect.item.armor_stealth_disadvantage",
            ));
        }

        Armor {
            item,
            armor_type,
            armor_class,
            dexterity_bonus,
            effects,
        }
    }

    pub fn clothing(item: Item, effects: Vec<EffectId>) -> Armor {
        Armor::new(
            item,
            ArmorType::Clothing,
            DEFAULT_ARMOR_CLASS,
            ArmorDexterityBonus::Unlimited,
            false,
            effects,
        )
    }

    pub fn light(item: Item, armor_class: i32, effects: Vec<EffectId>) -> Armor {
        Armor::new(
            item,
            ArmorType::Light,
            armor_class,
            ArmorDexterityBonus::Unlimited,
            false,
            effects,
        )
    }

    pub fn medium(
        item: Item,
        armor_class: i32,
        stealth_disadvantage: bool,
        effects: Vec<EffectId>,
    ) -> Armor {
        Armor::new(
            item,
            ArmorType::Medium,
            armor_class,
            ArmorDexterityBonus::Limited(2),
            stealth_disadvantage,
            effects,
        )
    }

    pub fn heavy(item: Item, armor_class: i32, effects: Vec<EffectId>) -> Armor {
        Armor::new(
            item,
            ArmorType::Heavy,
            armor_class,
            ArmorDexterityBonus::Limited(0),
            true,
            effects,
        )
    }

    pub fn armor_class(&self, ability_scores: &AbilityScoreMap) -> ArmorClass {
        ArmorClass::new(
            self.armor_class,
            ModifierSource::Item(self.item.id.clone()),
            self.dexterity_bonus,
        )
        .with_dexterity(ability_scores)
    }

    pub fn effects(&self) -> &Vec<EffectId> {
        &self.effects
    }
}

impl SlotProvider for Armor {
    fn valid_slots(&self) -> &'static [EquipmentSlot] {
        &[EquipmentSlot::Armor]
    }
}

impl_schema_via!(Shield, ShieldDefinition);

#[derive(Debug, Clone, PartialEq, Deserialize)]
#[serde(from = "ShieldDefinition")]
pub struct Shield {
    pub item: Item,
    pub armor_class_bonus: i32,
    pub effects: Vec<EffectId>,
}

impl SlotProvider for Shield {
    fn valid_slots(&self) -> &'static [EquipmentSlot] {
        &[EquipmentSlot::MeleeOffHand]
    }
}

pub type ArmorTrainingMap = BinaryProficiencyMap<ArmorType>;

#[cfg(test)]
mod tests {
    use crate::components::ability::AbilityScore;

    use super::*;

    #[test]
    fn armor_class_add_and_remove_modifier() {
        let mut armor_class =
            ArmorClass::new(10, ModifierSource::Base, ArmorDexterityBonus::Limited(2));
        assert_eq!(armor_class.total(), 10);

        armor_class.add_modifier(ModifierSource::Custom("Test".to_string()), 3);
        assert_eq!(armor_class.total(), 13);

        armor_class.remove_modifier(&ModifierSource::Custom("Test".to_string()));
        assert_eq!(armor_class.total(), 10);
    }

    #[test]
    fn armor_rejects_shield_armor_type() {
        let json = r#"{
            "item": {
                "id": "nat20_core::item.test_shield",
                "name": "Test Shield",
                "description": "",
                "weight": "6 lb",
                "value": "10 GP",
                "rarity": "common"
            },
            "armor_type": "shield",
            "armor_class": 2,
            "dexterity_bonus": "unlimited"
        }"#;
        let error = serde_json::from_str::<Armor>(json).unwrap_err();
        assert!(
            error
                .to_string()
                .contains("shields are their own item type")
        );
    }

    #[test]
    fn armor_effects_are_set_correctly() {
        let effects = vec![EffectId::new("nat20_core", "nat20_core::effect.test")];
        let armor = Armor::clothing(Item::default(), effects.clone());
        assert_eq!(armor.effects(), &effects);
    }

    #[test]
    fn armor_class_with_dexterity_bonus() {
        let mut ability_scores = AbilityScoreMap::new();
        ability_scores.set(
            Ability::Dexterity,
            AbilityScore::new(Ability::Dexterity, 16),
        ); // Modifier should be +3

        let armor = Armor::light(Item::default(), 11, vec![]);
        let armor_class = armor.armor_class(&ability_scores);

        // Should be base (11) + dex mod (3)
        assert_eq!(armor_class.total(), 14);
    }

    #[test]
    fn medium_armor_limits_dexterity_bonus() {
        let mut ability_scores = AbilityScoreMap::new();
        ability_scores.set(
            Ability::Dexterity,
            AbilityScore::new(Ability::Dexterity, 20),
        ); // Modifier should be +5

        let armor = Armor::medium(Item::default(), 14, false, vec![]);
        let armor_class = armor.armor_class(&ability_scores);

        // Should only allow max dex bonus of 2
        let dex_mod = *armor_class
            .value
            .get(&ModifierSource::Ability(Ability::Dexterity))
            .expect("Dexterity modifier should be present");
        assert!(dex_mod <= armor_class.dexterity_bonus.max_bonus() as i32);
    }

    #[test]
    fn heavy_armor_no_dexterity_bonus() {
        let mut ability_scores = AbilityScoreMap::new();
        ability_scores.set(
            Ability::Dexterity,
            AbilityScore::new(Ability::Dexterity, 18),
        ); // Modifier should be +4

        let armor = Armor::heavy(Item::default(), 16, vec![]);
        let armor_class = armor.armor_class(&ability_scores);

        // Should not add any dex bonus
        assert_eq!(armor_class.total(), 16);
    }
}
