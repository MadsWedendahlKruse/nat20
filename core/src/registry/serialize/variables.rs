use std::{
    fmt::{self, Display},
    str::FromStr,
};

use hecs::{Entity, World};

use crate::{
    components::{
        ability::{Ability, AbilityScoreMap},
        actions::action::ActionContext,
        id::ClassId,
        level::CharacterLevels,
        modifier::ModifierSource,
        spells::spellbook::Spellbook,
    },
    systems,
};

/// Something an expression can refer to by name. Whether the class of a `ClassLevel`
/// exists is checked along with every other reference to the registry.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Variable {
    SpellLevel,
    CasterLevel,
    CharacterLevel,
    ClassLevel(ClassId),
    AbilityModifier(Ability),
    SpellcastingAbilityModifier,
}

impl FromStr for Variable {
    type Err = String;

    fn from_str(name: &str) -> Result<Self, Self::Err> {
        let unknown = || format!("Unknown variable '{name}'");
        match name {
            "spell_level" => Ok(Self::SpellLevel),
            "caster_level" => Ok(Self::CasterLevel),
            "character_level" => Ok(Self::CharacterLevel),
            "spellcasting_ability.modifier" => Ok(Self::SpellcastingAbilityModifier),
            _ => {
                if let Some(ability) = name.strip_suffix(".modifier") {
                    let ability = ability.parse().map_err(|_| unknown())?;
                    return Ok(Self::AbilityModifier(ability));
                }
                // TODO: Consider if namespace should be included in variable name
                let class = name.strip_suffix(".level").ok_or_else(unknown)?;
                Ok(Self::ClassLevel(class.parse().map_err(|_| unknown())?))
            }
        }
    }
}

impl Display for Variable {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::SpellLevel => write!(f, "spell_level"),
            Self::CasterLevel => write!(f, "caster_level"),
            Self::CharacterLevel => write!(f, "character_level"),
            Self::ClassLevel(class) => write!(f, "{}.level", class.id()),
            Self::AbilityModifier(ability) => write!(f, "{}.modifier", String::from(*ability)),
            Self::SpellcastingAbilityModifier => write!(f, "spellcasting_ability.modifier"),
        }
    }
}

impl Variable {
    pub fn value(&self, world: &World, entity: Entity, context: &ActionContext) -> i32 {
        match self {
            Self::SpellLevel => context.spell.as_ref().map_or(0, |spell| spell.level as i32),
            Self::CasterLevel => systems::spells::spellcaster_levels(world, entity) as i32,
            Self::CharacterLevel => {
                systems::helpers::get_component::<CharacterLevels>(world, entity).total_level()
                    as i32
            }
            Self::ClassLevel(class) => systems::class::class_level(world, entity, class) as i32,
            Self::AbilityModifier(ability) => ability_modifier(world, entity, ability),
            Self::SpellcastingAbilityModifier => spellcasting_ability(world, entity, context)
                .map_or(0, |ability| ability_modifier(world, entity, &ability)),
        }
    }

    /// What a modifier that comes from this variable is attributed to. It's the base for
    /// those which only scale something, and aren't a modifier of their own.
    pub fn source(&self, world: &World, entity: Entity, context: &ActionContext) -> ModifierSource {
        match self {
            Self::SpellLevel | Self::CasterLevel | Self::CharacterLevel => ModifierSource::Base,
            Self::ClassLevel(class) => ModifierSource::Class(class.clone()),
            Self::AbilityModifier(ability) => ModifierSource::Ability(*ability),
            Self::SpellcastingAbilityModifier => spellcasting_ability(world, entity, context)
                .map_or(ModifierSource::Base, ModifierSource::Ability),
        }
    }
}

fn ability_modifier(world: &World, entity: Entity, ability: &Ability) -> i32 {
    systems::helpers::get_component::<AbilityScoreMap>(world, entity)
        .ability_modifier(ability)
        .total()
}

/// `None` if it isn't a spell that's being cast
fn spellcasting_ability(world: &World, entity: Entity, context: &ActionContext) -> Option<Ability> {
    context.spell.as_ref().map(|spell| {
        systems::helpers::get_component::<Spellbook>(world, entity).spellcasting_ability(
            world,
            entity,
            &spell.source,
        )
    })
}

#[cfg(test)]
mod tests {
    use rstest::rstest;

    use crate::registry::{
        registry::{REGISTRIES, RegistryError},
        registry_reference::{RegistryReference, record_references_scoped},
    };

    use super::*;

    #[rstest]
    #[case("spell_level", Variable::SpellLevel)]
    #[case("caster_level", Variable::CasterLevel)]
    #[case("character_level", Variable::CharacterLevel)]
    #[case("class.fighter.level", Variable::ClassLevel("class.fighter".into()))]
    #[case("wisdom.modifier", Variable::AbilityModifier(Ability::Wisdom))]
    #[case("spellcasting_ability.modifier", Variable::SpellcastingAbilityModifier)]
    fn variables_have_a_name(#[case] name: &str, #[case] variable: Variable) {
        assert_eq!(name.parse(), Ok(variable.clone()));
        assert_eq!(variable.to_string(), name);
    }

    #[rstest]
    #[case("spel_level")]
    #[case("wisdom")]
    #[case("wisdm.modifier")]
    #[case("fighter.level")]
    fn unknown_variables_are_rejected(#[case] name: &str) {
        assert_eq!(
            name.parse::<Variable>(),
            Err(format!("Unknown variable '{name}'"))
        );
    }

    #[test]
    fn unknown_classes_are_missing_references() {
        let (variable, references) =
            record_references_scoped(|| "class.figter.level".parse::<Variable>());
        assert!(variable.is_ok());

        let mut errors = Vec::new();
        REGISTRIES.validate_registry_references(&mut errors, &references);
        let [
            RegistryError::MissingRegistryEntry {
                reference,
                suggestion,
                ..
            },
        ] = errors.as_slice()
        else {
            panic!("Expected one missing entry, found {errors:?}");
        };
        assert_eq!(
            *reference,
            RegistryReference::Class(ClassId::new("nat20_core", "class.figter"))
        );
        assert_eq!(suggestion.as_deref(), Some("nat20_core::class.fighter"));
    }
}
