//! Casts every spell in the registry, so new ones don't need a test just to know that
//! they work. Whether e.g. the damage is right has to be checked against the SRD.

use std::{
    collections::HashSet,
    panic::{self, AssertUnwindSafe},
};

use nat20_core::{
    components::{
        ability::Ability,
        actions::{
            action::{ActionContext, ActionKind, ActionResultComponent, EffectResultKind},
            targeting::{AreaFilter, EntityFilter, TargetingKind},
        },
        d20::{D20CheckKind, D20CheckOutcome},
        damage::{AttackSource, DamageType},
        health::life_state::LifeState,
        id::{ActionVariantId, ItemId},
        resource::ResourceAmount,
        saving_throw::SavingThrowKind,
        spells::{
            spell::Spell,
            spellbook::{GrantedSpellSource, SpellSource},
        },
    },
    engine::event::EventKind,
    registry::registry::SpellsRegistry,
    systems,
    test_utils::scenario::Scenario,
};
use strum::IntoEnumIterator;

const CASTER: &str = "caster";
const TARGET: &str = "target";
const ENEMY: &str = "enemy";

fn spell_scenario() -> Scenario {
    let mut scenario = Scenario::new();
    // Doesn't have any spells already, which would make it ambiguous how to cast them
    scenario
        .spawn_hero(CASTER, "hero.fighter")
        .level(5)
        .position([0.0, 0.0, 0.0], true)
        .spawn();
    // A hero, since some spells only work on humanoids
    scenario
        .spawn_hero(TARGET, "hero.fighter")
        .level(5)
        .position([1.0, 0.0, 0.0], true)
        .spawn();
    // Some zones only affect enemies
    scenario
        .spawn_hero(ENEMY, "hero.fighter")
        .level(5)
        .faction("faction.goblins")
        .position([-2.0, 0.0, 0.0], true)
        .spawn();

    scenario.probe(CASTER).d20_force_outcome(
        D20CheckKind::AttackRoll(AttackSource::Spell),
        D20CheckOutcome::Success,
    );
    // The caster can be hit by their own area spells
    for handle in [CASTER, TARGET, ENEMY] {
        for ability in Ability::iter() {
            scenario.probe(handle).d20_force_outcome(
                D20CheckKind::SavingThrow(SavingThrowKind::Ability(ability)),
                D20CheckOutcome::Failure,
            );
        }
    }
    // Leave something to heal
    scenario.probe(TARGET).damage(5, DamageType::default());
    scenario
}

fn had_effect(component: &ActionResultComponent) -> bool {
    match component {
        ActionResultComponent::Damage(damage) => damage.damage_taken.is_some(),
        ActionResultComponent::Effect(effect) => effect.result != EffectResultKind::None,
        ActionResultComponent::Healing(healing) => healing.healing.total() > 0,
        ActionResultComponent::Revive(revive) => revive.new_life_state.is_some(),
        ActionResultComponent::Displacement(displacement) => displacement.is_some(),
        ActionResultComponent::Reaction(_) | ActionResultComponent::Script(_) => true,
        ActionResultComponent::Zone(zone) => zone.is_some(),
        ActionResultComponent::Summon(monster) => monster.is_some(),
    }
}

/// Every attack hits and every save fails, so every part of the spell should do something
fn cast(spell: &Spell, variant: Option<&ActionVariantId>) {
    let mut scenario = spell_scenario();
    let caster = scenario.entity(CASTER);

    // Granted spells don't need a spell slot, so this works for any level
    let source = SpellSource::Granted {
        source: GrantedSpellSource::Item(ItemId::new("nat20_core", "item.test")),
        level: spell.base_level(),
    };
    systems::spells::add_spell(&mut scenario.engine_state, caster, spell.id(), &source).unwrap();

    let action = spell.action();
    let targeting = systems::actions::targeting_context(
        &scenario.engine_state.world,
        caster,
        action.id(),
        &ActionContext::spell(spell.id().clone(), source, spell.base_level()),
    );
    if targeting
        .allowed_entities
        .contains(&EntityFilter::LifeStates(HashSet::from([LifeState::Dead])))
    {
        scenario.probe(TARGET).kill_outright();
    }
    let costs = action
        .resource_cost()
        .iter()
        .map(|(resource, cost)| match cost {
            ResourceAmount::Flat(amount) => {
                let before = scenario.probe(CASTER).resource(resource.clone());
                (resource.clone(), before - amount)
            }
            ResourceAmount::Tiered { .. } => panic!("Spell slots aren't part of a spell's cost"),
        })
        .collect::<Vec<_>>();
    let target_position = scenario.position(TARGET);

    let mut builder = scenario.act(CASTER, action.id().clone());
    if let Some(variant) = variant {
        builder = builder.variant(variant.clone());
    }
    match targeting.kind {
        TargetingKind::SelfTarget => builder,
        TargetingKind::Single | TargetingKind::Multiple { .. } => builder.target_entity(TARGET),
        TargetingKind::Area { filters, .. } if filters.contains(&AreaFilter::Unoccupied) => {
            builder.target_point([0.0, 0.0, 3.0])
        }
        TargetingKind::Area {
            fixed_on_actor: true,
            ..
        } => builder.target_point(target_position),
        // Next to the target, since there's no line of sight to the ground they're standing on
        TargetingKind::Area { .. } => builder.target_point([1.0, 0.0, 1.0]),
    }
    .perform();

    let results = scenario
        .event_filter()
        .actor(CASTER)
        .action_performed(action.id().clone())
        .filter()
        .into_iter()
        .flat_map(|event| match &event.kind {
            EventKind::ActionResult { result, .. } => Some(result.clone()),
            _ => None,
        })
        .collect::<Vec<_>>();
    let components = results
        .iter()
        .flat_map(|result| result.components())
        .collect::<Vec<_>>();
    assert!(!components.is_empty(), "It didn't do anything");
    for component in &components {
        assert!(had_effect(component), "No effect: {component:#?}");
    }
    let is_zone =
        |component: &&ActionResultComponent| matches!(component, ActionResultComponent::Zone(_));
    if components.iter().any(is_zone) {
        assert!(
            !components.iter().all(is_zone),
            "The zone didn't do anything"
        );
    }

    for (resource, remaining) in costs {
        assert_eq!(
            scenario.probe(CASTER).resource(resource.clone()),
            remaining,
            "Wrong amount of {resource} left"
        );
    }
}

/// Reactions need something to react to, so they have their own tests
#[test]
fn every_spell_can_be_cast() {
    let mut failed = Vec::new();
    for spell in SpellsRegistry::values().filter(|spell| !spell.action().is_reaction()) {
        let variants = match spell.action().kind() {
            ActionKind::Variant { variants, .. } => variants.iter().map(Some).collect(),
            _ => vec![None],
        };
        for variant in variants {
            // Keep going, so all the broken spells are found at once
            if panic::catch_unwind(AssertUnwindSafe(|| cast(spell, variant))).is_err() {
                failed.push((spell.id().to_string(), variant.map(ToString::to_string)));
            }
        }
    }
    assert!(
        failed.is_empty(),
        "Spells that don't work (see the panics above): {failed:#?}"
    );
}
