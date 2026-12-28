use nat20_core::{
    components::{
        ability::Ability,
        d20::{D20CheckKind, D20CheckOutcome, RollMode},
        saving_throw::SavingThrowKind,
        time::{EntityClock, TurnBoundary},
    },
    engine::event::EventKind,
    systems::helpers::get_component,
    test_utils::scenario::{Operator, Scenario},
};

const WISDOM_SAVE: D20CheckKind =
    D20CheckKind::SavingThrow(SavingThrowKind::Ability(Ability::Wisdom));

fn wait_a_turn(scenario: &mut Scenario) {
    for _ in 0..12 {
        scenario.update(0.5);
    }
}

fn assert_no_turn_boundaries_logged(scenario: &Scenario) {
    let events = &scenario.engine_state.event_log.events;
    assert!(
        !events
            .iter()
            .any(|event| matches!(event.kind, EventKind::TurnBoundary { .. }))
    );
}

#[test]
fn turn_resources_recharge() {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .level(1)
        .spawn();
    scenario
        .probe("fighter")
        .act("action.dash")
        .auto_update(false)
        .perform();
    scenario
        .probe("fighter")
        .assert_resource("resource.action", Operator::Equal(0));

    wait_a_turn(&mut scenario);
    scenario
        .probe("fighter")
        .assert_resource("resource.action", Operator::Equal(1));
    assert_no_turn_boundaries_logged(&scenario);
}

#[test]
fn save_is_repeated_at_the_end_of_every_turn() {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("warlock", "hero.warlock")
        .level(5)
        .spawn();
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .level(1)
        .position([1.0, 0.0, 0.0], true)
        .spawn();
    scenario
        .probe("fighter")
        .d20_force_outcome(WISDOM_SAVE, D20CheckOutcome::Failure);
    scenario
        .act("warlock", "action.hold_person")
        .target_entity("fighter")
        .perform();

    let saves = |scenario: &Scenario| {
        scenario
            .event_filter()
            .actor("fighter")
            .d20_roll_mode(WISDOM_SAVE, RollMode::Normal)
            .filter()
            .len()
    };
    let before = saves(&scenario);
    wait_a_turn(&mut scenario);
    wait_a_turn(&mut scenario);
    assert_eq!(saves(&scenario), before + 2);
    scenario
        .probe("fighter")
        .assert_effect("effect.spell.hold_person")
        .d20_force_outcome(WISDOM_SAVE, D20CheckOutcome::Success);

    wait_a_turn(&mut scenario);
    scenario
        .probe("fighter")
        .assert_no_effect("effect.spell.hold_person");
}

#[test]
fn turn_boundaries_are_not_logged_in_combat_either() {
    let mut scenario = Scenario::new();
    for handle in ["first", "second"] {
        scenario.spawn_hero(handle, "hero.fighter").level(1).spawn();
    }
    scenario
        .encounter()
        .initiative_order(vec!["first", "second"])
        .build();
    scenario.probe("first").end_turn();
    scenario.probe("second").end_turn();
    assert_no_turn_boundaries_logged(&scenario);
}

#[test]
fn no_time_passes_while_waiting_for_a_reaction() {
    let mut scenario = Scenario::new();
    for (handle, x) in [("caster", 0.0), ("reactor", 3.0)] {
        scenario
            .spawn_hero(handle, "hero.wizard")
            .level(5)
            .position([x, 0.0, 0.0], true)
            .spawn();
    }
    let times = |scenario: &Scenario| {
        ["caster", "reactor"].map(|handle| {
            get_component::<EntityClock>(&scenario.engine_state.world, scenario.entity(handle))
                .time(TurnBoundary::Start)
        })
    };

    // The reactor can cast Counterspell
    scenario
        .act("caster", "action.fireball")
        .target_entity("reactor")
        .perform();
    let before = times(&scenario);
    wait_a_turn(&mut scenario);
    assert_eq!(times(&scenario), before);

    scenario.react("reactor").option_none().perform();
    let after = times(&scenario);
    assert!(after[0] > before[0] && after[1] > before[1]);
}
