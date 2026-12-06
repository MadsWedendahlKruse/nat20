use nat20_core::{
    components::{
        ability::Ability,
        d20::{D20CheckKind, D20CheckOutcome},
        saving_throw::SavingThrowKind,
    },
    engine::event::ListenerSource,
    test_utils::scenario::Scenario,
};

/// Rage's end conditions listen for events about the barbarian, so they'd outlive
/// the barbarian unless despawning removes them
#[test]
fn despawn_removes_effect_listeners() {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("barbarian", "hero.barbarian")
        .level(5)
        .spawn();
    scenario.act("barbarian", "action.barbarian.rage").perform();

    let barbarian = scenario.entity("barbarian");
    let effect_listeners = |scenario: &Scenario| {
        scenario
            .engine_state
            .event_dispatcher
            .listeners()
            .filter(|(_, listener)| {
                matches!(listener.source, ListenerSource::EffectInstance { entity, .. } if entity == barbarian)
            })
            .count()
    };
    assert!(effect_listeners(&scenario) > 0);

    scenario.despawn("barbarian");
    assert_eq!(effect_listeners(&scenario), 0);
}

fn hold_person_on_fighter() -> Scenario {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("warlock", "hero.warlock")
        .level(5)
        .spawn();
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .position([1.0, 0.0, 0.0], true)
        .spawn();

    scenario.probe("fighter").d20_force_outcome(
        D20CheckKind::SavingThrow(SavingThrowKind::Ability(Ability::Wisdom)),
        D20CheckOutcome::Failure,
    );
    scenario
        .act("warlock", "action.hold_person")
        .target_entity("fighter")
        .perform();

    scenario
        .probe("fighter")
        .assert_effect("effect.condition.paralyzed");
    scenario
        .probe("warlock")
        .assert_concentration("effect.spell.hold_person");
    scenario
}

#[test]
fn despawned_caster_loses_concentration() {
    let mut scenario = hold_person_on_fighter();

    scenario.despawn("warlock");

    scenario
        .probe("fighter")
        .assert_no_effect("effect.spell.hold_person")
        .assert_no_effect("effect.condition.paralyzed");
}

#[test]
fn despawned_target_leaves_concentration() {
    let mut scenario = hold_person_on_fighter();

    scenario.despawn("fighter");

    scenario.probe("warlock").assert_no_concentration();
}
