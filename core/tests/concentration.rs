use nat20_core::{
    components::{
        ability::Ability,
        d20::{D20CheckKind, D20CheckOutcome},
        saving_throw::SavingThrowKind,
    },
    engine::event::EventKind,
    persistence::{
        engine::{SaveFileSource, SaveFileTarget},
        registry::LoadPolicy,
    },
    systems,
    test_utils::scenario::Scenario,
};

const HOLD_PERSON: &str = "effect.spell.hold_person";
const WISDOM_SAVE: D20CheckKind =
    D20CheckKind::SavingThrow(SavingThrowKind::Ability(Ability::Wisdom));

/// Hold Person on two fighters, who keep failing their saves
fn hold_two_fighters() -> Scenario {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("warlock", "hero.warlock")
        .level(5)
        .spawn();
    for (handle, x) in [("first", 1.0), ("second", -1.0)] {
        scenario
            .spawn_hero(handle, "hero.fighter")
            .position([x, 0.0, 0.0], true)
            .spawn();
        scenario
            .probe(handle)
            .d20_force_outcome(WISDOM_SAVE, D20CheckOutcome::Failure);
    }
    scenario
        .act("warlock", "action.hold_person")
        .target_entities(vec!["first", "second"])
        .perform();
    for handle in ["first", "second"] {
        scenario.probe(handle).assert_effect(HOLD_PERSON);
    }
    scenario.probe("warlock").assert_concentration(HOLD_PERSON);
    scenario
}

fn times_lost(scenario: &Scenario) -> usize {
    let events = &scenario.engine_state.event_log.events;
    events
        .iter()
        .filter(|event| matches!(event.kind, EventKind::LostConcentration { .. }))
        .count()
}

#[test]
fn concentration_ends_with_the_last_effect() {
    let mut scenario = hold_two_fighters();

    // They repeat the save at the end of their turns
    scenario
        .probe("first")
        .d20_force_outcome(WISDOM_SAVE, D20CheckOutcome::Success);
    scenario.update(6.0);
    scenario.probe("first").assert_no_effect(HOLD_PERSON);
    scenario.probe("second").assert_effect(HOLD_PERSON);
    scenario.probe("warlock").assert_concentration(HOLD_PERSON);

    scenario
        .probe("second")
        .d20_force_outcome(WISDOM_SAVE, D20CheckOutcome::Success);
    scenario.update(6.0);
    scenario.probe("second").assert_no_effect(HOLD_PERSON);
    scenario.probe("warlock").assert_no_concentration();
    assert_eq!(times_lost(&scenario), 0);
}

#[test]
fn concentration_ends_when_the_effects_expire() {
    let mut scenario = hold_two_fighters();

    scenario.update(60.0);

    scenario.probe("first").assert_no_effect(HOLD_PERSON);
    scenario.probe("warlock").assert_no_concentration();
    assert_eq!(times_lost(&scenario), 0);
}

#[test]
fn losing_concentration_ends_the_remaining_effects() {
    let mut scenario = hold_two_fighters();
    scenario.probe("first").kill();
    scenario.probe("warlock").assert_concentration(HOLD_PERSON);

    let warlock = scenario.entity("warlock");
    systems::spells::break_concentration(&mut scenario.engine_state, warlock);
    scenario.probe("second").assert_no_effect(HOLD_PERSON);
    assert_eq!(times_lost(&scenario), 1);
}

/// Their own effects are removed too when they drop to 0 HP, but it still has to be
/// announced
#[test]
fn dying_while_concentrating_on_yourself() {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("wizard", "hero.wizard")
        .level(5)
        .spawn();
    scenario
        .probe("wizard")
        .act("action.expeditious_retreat")
        .context_spell_level(1)
        .perform();
    scenario
        .probe("wizard")
        .assert_concentration("effect.spell.expeditious_retreat")
        .kill();

    scenario.probe("wizard").assert_no_concentration();
    assert_eq!(times_lost(&scenario), 1);
}

#[test]
fn dropping_a_missing_effect_ends_concentration() {
    let mut scenario = hold_two_fighters();
    let Ok(SaveFileSource::String(save)) = scenario.save_to_target(SaveFileTarget::String) else {
        panic!("Expected save file to be a string");
    };

    let save = save.replace(HOLD_PERSON, "effect.spell.missing");
    scenario
        .load_from_source(
            SaveFileSource::String(save),
            LoadPolicy::DropDroppable,
            false,
        )
        .unwrap();
    scenario.probe("warlock").assert_no_concentration();
}
