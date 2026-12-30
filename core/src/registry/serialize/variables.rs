use std::{
    collections::HashMap,
    sync::{Arc, LazyLock},
};

use hecs::{Entity, World};
use strum::IntoEnumIterator;

use crate::{
    components::{
        ability::{Ability, AbilityScoreMap},
        actions::action::ActionContext,
        level::CharacterLevels,
        modifier::ModifierSource,
        spells::spellbook::Spellbook,
    },
    registry::registry::ClassesRegistry,
    systems,
};

pub type VariableFunction = dyn Fn(&World, Entity, &ActionContext) -> i32 + Send + Sync;

pub type VariableSourceFunction =
    dyn Fn(&World, Entity, &ActionContext) -> ModifierSource + Send + Sync;

#[derive(Clone)]
pub struct Variable {
    pub value: Arc<VariableFunction>,
    /// What a modifier that comes from this variable is attributed to
    pub source: Arc<VariableSourceFunction>,
}

impl Variable {
    pub fn new(
        value: impl Fn(&World, Entity, &ActionContext) -> i32 + Send + Sync + 'static,
        source: impl Fn(&World, Entity, &ActionContext) -> ModifierSource + Send + Sync + 'static,
    ) -> Self {
        Self {
            value: Arc::new(value),
            source: Arc::new(source),
        }
    }

    /// For variables which only scale something, and aren't a modifier of their own
    pub fn base(
        value: impl Fn(&World, Entity, &ActionContext) -> i32 + Send + Sync + 'static,
    ) -> Self {
        Self::new(value, |_, _, _| ModifierSource::Base)
    }
}

pub type VariableMap = HashMap<String, Variable>;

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

pub static PARSER_VARIABLES: LazyLock<VariableMap> = LazyLock::new(|| {
    let mut map = HashMap::from([
        (
            "spell_level".to_string(),
            Variable::base(|_, _, context| {
                context.spell.as_ref().map_or(0, |spell| spell.level as i32)
            }),
        ),
        (
            "caster_level".to_string(),
            Variable::base(|world, entity, _| {
                systems::spells::spellcaster_levels(world, entity) as i32
            }),
        ),
        (
            "character_level".to_string(),
            Variable::base(|world, entity, _| {
                systems::helpers::get_component::<CharacterLevels>(world, entity).total_level()
                    as i32
            }),
        ),
        (
            "spellcasting_ability.modifier".to_string(),
            Variable::new(
                |world, entity, context| {
                    spellcasting_ability(world, entity, context)
                        .map_or(0, |ability| ability_modifier(world, entity, &ability))
                },
                |world, entity, context| {
                    spellcasting_ability(world, entity, context)
                        .map_or(ModifierSource::Base, ModifierSource::Ability)
                },
            ),
        ),
    ]);

    for class_id in ClassesRegistry::keys() {
        // TODO: Consider if namespace should be included in variable name
        map.insert(
            format!("{}.level", class_id.id),
            Variable::new(
                move |world, entity, _| systems::class::class_level(world, entity, class_id) as i32,
                move |_, _, _| ModifierSource::Class(class_id.clone()),
            ),
        );
    }

    for ability in Ability::iter() {
        map.insert(
            format!("{}.modifier", String::from(ability)),
            Variable::new(
                move |world, entity, _| ability_modifier(world, entity, &ability),
                move |_, _, _| ModifierSource::Ability(ability),
            ),
        );
    }

    map
});
