use std::{cmp::max, collections::HashMap, sync::LazyLock};

use hecs::{Entity, World};
use tracing::{debug, error};

use crate::{
    components::{
        actions::action::ActionContext,
        class::{
            ClassAndSubclass, SpellAccessModel, SpellReplacementModel, SpellcastingProgression,
        },
        effects::effect::EffectInstance,
        id::{ActionId, EntityIdentifier, ResourceId, SpellId},
        level::CharacterLevels,
        level_up::LevelUpPrompt,
        modifier::ModifierSource,
        resource::{
            ResourceAmount, ResourceBudgetKind, ResourceMap, ResourceMergeOperation,
            ResourceMergePolicy,
        },
        spells::{
            concentration::{ConcentrationError, ConcentrationInstance},
            spell::SpellFlag,
            spellbook::{ClassSpellcastingState, SpellSource, Spellbook, SpellbookError},
        },
    },
    engine::{
        action_prompt::ActionData,
        engine_state::EngineState,
        event::{Event, EventKind},
    },
    registry::registry::{ClassesRegistry, SpellsRegistry},
    systems,
};

pub fn spellcaster_levels(world: &World, entity: Entity) -> u8 {
    let mut spellcaster_levels = 0.0;
    if let Ok(class_levels) = world.get::<&CharacterLevels>(entity) {
        for (class_id, level_progression) in class_levels.all_classes() {
            if let Some(class) = ClassesRegistry::get(class_id)
                && let Some(spellcasting_rules) =
                    class.spellcasting_rules(&level_progression.subclass().cloned())
            {
                let level = level_progression.level() as f32;

                spellcaster_levels += match spellcasting_rules.progression {
                    SpellcastingProgression::Full => level,
                    SpellcastingProgression::Half => level / 2.0,
                    SpellcastingProgression::Third => level / 3.0,
                    SpellcastingProgression::None => 0.0,
                };
            }
        }
    }
    spellcaster_levels as u8
}

pub static MAX_SPELL_LEVEL: u8 = 9;

static SPELL_SLOTS_PER_LEVEL: LazyLock<HashMap<u8, Vec<u8>>> = LazyLock::new(|| {
    HashMap::from([
        (0, vec![]),
        (1, vec![2]),
        (2, vec![3]),
        (3, vec![4, 2]),
        (4, vec![4, 3]),
        (5, vec![4, 3, 2]),
        (6, vec![4, 3, 3]),
        (7, vec![4, 3, 3, 1]),
        (8, vec![4, 3, 3, 2]),
        (9, vec![4, 3, 3, 3, 1]),
        (10, vec![4, 3, 3, 3, 2]),
        (11, vec![4, 3, 3, 3, 2, 1]),
        (12, vec![4, 3, 3, 3, 2, 1]),
        (13, vec![4, 3, 3, 3, 2, 1, 1]),
        (14, vec![4, 3, 3, 3, 2, 1, 1]),
        (15, vec![4, 3, 3, 3, 2, 1, 1, 1]),
        (16, vec![4, 3, 3, 3, 2, 1, 1, 1]),
        (17, vec![4, 3, 3, 3, 2, 1, 1, 1, 1]),
        (18, vec![4, 3, 3, 3, 2, 1, 1, 1, 1]),
        (19, vec![4, 3, 3, 3, 3, 2, 1, 1, 1]),
        (20, vec![4, 3, 3, 3, 3, 2, 2, 1, 1]),
    ])
});

pub fn add_spell(
    engine_state: &mut EngineState,
    entity: Entity,
    spell_id: &SpellId,
    source: &SpellSource,
) -> Result<(), SpellbookError> {
    if let Ok((spellbook, resources)) = engine_state
        .world
        .query_one_mut::<(&mut Spellbook, &ResourceMap)>(entity)
    {
        spellbook
            .add_spell(spell_id, source, resources)
            .inspect_err(|err| {
                error!(
                    "Failed to add spell {:?} to entity {:?} from source {:?}: {:?}",
                    spell_id, entity, source, err
                )
            })
    } else {
        Err(SpellbookError::NotFound)
    }
}

pub fn remove_spell(
    engine_state: &mut EngineState,
    entity: Entity,
    spell_id: &SpellId,
    source: &SpellSource,
) -> Result<(), SpellbookError> {
    systems::helpers::get_component_mut::<Spellbook>(&mut engine_state.world, entity)
        .remove_spell(spell_id, source)
        .inspect_err(|err| {
            error!(
                "Failed to remove spell {:?} from entity {:?} from source {:?}: {:?}",
                spell_id, entity, source, err
            )
        })
}

pub fn update_spellbook(
    world: &mut World,
    entity: Entity,
    class_and_subclass: ClassAndSubclass,
    level: u8,
) -> Vec<LevelUpPrompt> {
    let mut prompts = Vec::new();

    let spellcaster_levels = spellcaster_levels(world, entity);
    let slots_per_level = SPELL_SLOTS_PER_LEVEL.get(&spellcaster_levels).unwrap();

    {
        let resources = systems::helpers::get_component_mut::<ResourceMap>(world, entity);
        for (level, &num_slots) in slots_per_level.iter().enumerate() {
            let spellslot_level = level as u8 + 1;
            resources
                .add(
                    // TODO: Don't hardcode this?
                    ResourceId::new("nat20_core", "resource.spell_slot"),
                    ResourceBudgetKind::from_amount(
                        &ResourceAmount::Tiered {
                            tier: spellslot_level,
                            amount: num_slots,
                        },
                        // TODO: What if it's the subclass which grants the spell slot?
                        ModifierSource::Class(class_and_subclass.class.clone()),
                    ),
                    &ResourceMergePolicy {
                        current_uses: ResourceMergeOperation::Skip,
                        max_uses: ResourceMergeOperation::Replace,
                    },
                )
                .expect("Failed to add spell slot");
        }
    }

    {
        let (new_cantrips, new_spells, replacement_model) = if let Some(spellcasting_rules) =
            ClassesRegistry::get(&class_and_subclass.class)
                .unwrap()
                .spellcasting_rules(&class_and_subclass.subclass)
        {
            let spellbook = systems::helpers::get_component_mut::<Spellbook>(world, entity);

            let max_cantrips = spellcasting_rules.cantrips_per_level.get(&level).unwrap();
            let max_prepared_spells = spellcasting_rules
                .prepared_spells_per_level
                .get(&level)
                .unwrap();
            let max_learned_spells = if spellcasting_rules.access_model == SpellAccessModel::Learned
            {
                max_prepared_spells
            } else {
                &0
            };

            let (new_cantrips, new_spells) =
                if spellbook.class_state_mut(&class_and_subclass).is_none() {
                    spellbook.insert_class_state(
                        class_and_subclass.clone(),
                        ClassSpellcastingState::new(
                            *max_cantrips,
                            *max_learned_spells,
                            *max_prepared_spells,
                        ),
                    );

                    (
                        *max_cantrips,
                        max(*max_prepared_spells, *max_learned_spells),
                    )
                } else {
                    let class_state = spellbook.class_state_mut(&class_and_subclass).unwrap();
                    let new_cantrips = *max_cantrips - class_state.selections.cantrips.max_size();
                    let new_spells = match spellcasting_rules.access_model {
                        SpellAccessModel::EntireClassList => {
                            *max_prepared_spells - class_state.selections.prepared_spells.max_size()
                        }
                        SpellAccessModel::Learned => {
                            *max_learned_spells - class_state.selections.learned_spells.max_size()
                        }
                    };
                    spellbook
                        .class_state_mut(&class_and_subclass)
                        .unwrap()
                        .set_caps(*max_cantrips, *max_learned_spells, *max_prepared_spells);

                    (new_cantrips, new_spells)
                };

            (
                new_cantrips,
                new_spells,
                Some(spellcasting_rules.spell_replacement_model.clone()),
            )
        } else {
            (0, 0, None)
        };

        if new_cantrips > 0 {
            prompts.extend(LevelUpPrompt::spells(
                world,
                entity,
                &class_and_subclass,
                true,
                new_cantrips as u8,
            ));
        }
        if new_spells > 0 {
            prompts.extend(LevelUpPrompt::spells(
                world,
                entity,
                &class_and_subclass,
                false,
                new_spells as u8,
            ));
        }
        if let Some(replacement_model) = replacement_model
            && matches!(replacement_model, SpellReplacementModel::LevelUp)
            && level > 1
        {
            prompts.push(LevelUpPrompt::ReplaceSpells {
                class: class_and_subclass.clone(),
                cantrips: 1,
                spells: 1,
            });
        }
        prompts
    }
}

pub fn is_cantrip(spell: &SpellId) -> bool {
    SpellsRegistry::get(spell).is_some_and(|spell| spell.is_cantrip())
}

/// A cantrip can only be replaced by a cantrip, and a leveled spell by a leveled one
pub fn can_replace_spell(old: &SpellId, new: &SpellId) -> bool {
    is_cantrip(old) == is_cantrip(new)
}

/// The spells a class can replace when it levels up, and the ones that can replace them.
/// Both include cantrips.
pub fn spell_replacements(
    spellbook: &Spellbook,
    resources: &ResourceMap,
    class: &ClassAndSubclass,
) -> Result<(Vec<SpellId>, Vec<SpellId>), SpellbookError> {
    let selections = &spellbook
        .class_state(class)
        .ok_or(SpellbookError::ClassNotFound)?
        .selections;
    let learned = selections
        .cantrips
        .iter()
        .chain(selections.learned_spells.iter())
        .cloned()
        .collect();
    let learnable = spellbook.learnable_spells_for_class(class, resources)?;
    Ok((learned, learnable))
}

pub fn can_concentrate(world: &World, entity: Entity) -> Result<(), ConcentrationError> {
    let spellbook = systems::helpers::get_component::<Spellbook>(world, entity);
    spellbook.concentration_tracker().can_concentrate()
}

/// Makes the caster concentrate on something the action created, if it belongs to a
/// spell that requires it
pub fn add_concentration_if_spell(
    engine_state: &mut EngineState,
    action: &ActionData,
    instance: ConcentrationInstance,
) {
    if !requires_concentration(&action.context) {
        return;
    }

    let caster = action.actor.id();
    let action_instance = &action.instance_id;

    debug!(
        "Adding concentration instance for entity {:?}: {:?} ({:?})",
        caster, instance, action_instance
    );

    let current_action = {
        let spellbook =
            systems::helpers::get_component_mut::<Spellbook>(&mut engine_state.world, caster);
        let tracker = spellbook.concentration_tracker_mut();
        tracker.action_instance().cloned()
    };

    if let Some(existing_action_instance) = current_action
        && existing_action_instance != *action_instance
    {
        debug!(
            "Existing concentration instance: {:?}. New instance: {:?}. Breaking concentration.",
            existing_action_instance, action_instance
        );
        break_concentration(engine_state, caster);
    }

    {
        let spellbook =
            systems::helpers::get_component_mut::<Spellbook>(&mut engine_state.world, caster);
        spellbook
            .concentration_tracker_mut()
            .add_instance(instance, action_instance);
    }
}

pub fn break_concentration(engine_state: &mut EngineState, target: Entity) {
    let instances_to_break: Vec<ConcentrationInstance> = {
        let spellbook =
            systems::helpers::get_component_mut::<Spellbook>(&mut engine_state.world, target);
        spellbook.concentration_tracker_mut().take_instances()
    };

    if instances_to_break.is_empty() {
        return;
    }

    debug!("Breaking concentration for entity {:?}", target);

    engine_state.process_event(Event::new(EventKind::LostConcentration {
        entity: EntityIdentifier::from_world(&engine_state.world, target),
        instances: instances_to_break.clone(),
    }));

    for instance in &instances_to_break {
        instance.break_concentration(engine_state);
    }
}

/// For something that's over without its caster losing concentration on it, e.g. because
/// it expired
pub fn release_concentration(
    world: &World,
    caster: Entity,
    is_over: impl Fn(&ConcentrationInstance) -> bool,
) {
    if let Ok(mut spellbook) = world.get::<&mut Spellbook>(caster) {
        spellbook
            .concentration_tracker_mut()
            .remove_instances(is_over);
    }
}

pub fn release_concentration_on_effect(world: &World, effect: &EffectInstance) {
    if let Some(applier) = effect.applier(world) {
        release_concentration(world, applier, |concentration| {
            matches!(concentration, ConcentrationInstance::Effect { instance, .. }
                if *instance == effect.instance_id)
        });
    }
}

pub fn break_concentration_if_spell(engine_state: &mut EngineState, action: &ActionData) {
    if requires_concentration(&action.context) {
        systems::spells::break_concentration(engine_state, action.actor.id());
    }
}

/// Whether performing the action is casting a spell. Having a spell in its context isn't
/// enough, since that only says which spell it belongs to, e.g. moving Hex to a new target.
pub fn is_spell(action_id: &ActionId) -> bool {
    SpellsRegistry::get(&action_id.into()).is_some()
}

/// Also for actions that aren't spells themselves, but continue one that was already cast
pub fn requires_concentration(context: &ActionContext) -> bool {
    context
        .spell
        .as_ref()
        .and_then(|spell| SpellsRegistry::get(&spell.id))
        .is_some_and(|spell| spell.has_flag(SpellFlag::Concentration))
}
