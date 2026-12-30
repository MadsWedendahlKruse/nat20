use nat20_core::{
    components::{
        ability::Ability,
        activity::ActivityStateTag,
        d20::{D20CheckKind, D20CheckOutcome, RollMode},
        health::life_state::LifeState,
        saving_throw::SavingThrowKind,
        time::{EntityClock, TurnBoundary},
    },
    engine::event::{EventKind, EventKindTag},
    systems,
    test_utils::scenario::{Operator, Scenario},
};
use rstest::rstest;

const WISDOM_SAVE: D20CheckKind =
    D20CheckKind::SavingThrow(SavingThrowKind::Ability(Ability::Wisdom));

const DEATH_SAVE: D20CheckKind = D20CheckKind::SavingThrow(SavingThrowKind::Death);

fn wait_a_turn(scenario: &mut Scenario) {
    for _ in 0..12 {
        scenario.update(0.5);
    }
}

fn assert_no_turn_boundaries_logged(scenario: &Scenario) {
    let events = &scenario.engine_state.event_log.events;
    assert!(!events.iter().any(|event| matches!(
        event.kind,
        EventKind::TurnStarted { .. } | EventKind::TurnEnded { .. }
    )));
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

#[rstest]
#[case(D20CheckOutcome::Failure, LifeState::Dead)]
#[case(D20CheckOutcome::Success, LifeState::Stable)]
fn death_saves_are_made_every_turn(#[case] outcome: D20CheckOutcome, #[case] expected: LifeState) {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .level(1)
        .spawn();
    scenario
        .probe("fighter")
        .d20_force_outcome(DEATH_SAVE, outcome)
        .kill();

    let saves = |scenario: &Scenario| {
        scenario
            .event_filter()
            .actor("fighter")
            .d20_roll_mode(DEATH_SAVE, RollMode::Normal)
            .filter()
            .len()
    };
    // Each save is more than one event
    wait_a_turn(&mut scenario);
    let saves_per_turn = saves(&scenario);
    assert!(saves_per_turn > 0);
    wait_a_turn(&mut scenario);
    assert_eq!(saves(&scenario), 2 * saves_per_turn);
    scenario
        .event_filter()
        .life_state_changed("fighter", expected)
        .assert_event_count(0);

    wait_a_turn(&mut scenario);
    scenario.probe("fighter").assert_life_state(expected);
    scenario
        .event_filter()
        .life_state_changed("fighter", expected)
        .parent(EventKindTag::D20CheckResolved)
        .assert_event_count(1);

    // They're either dead or stable, so there's nothing left to save against
    wait_a_turn(&mut scenario);
    assert_eq!(saves(&scenario), 3 * saves_per_turn);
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
            systems::helpers::get_component::<EntityClock>(
                &scenario.engine_state.world,
                scenario.entity(handle),
            )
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

/// Movement isn't limited out of combat, but a Speed of 0 still is
#[test]
fn paralysis_stops_someone_walking() {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .position([0.0, 0.0, 0.0], true)
        .spawn();
    scenario
        .probe("fighter")
        .try_move_to([10.0, 0.0, 0.0])
        .unwrap();
    // The first one only gets them to the start of the path
    for _ in 0..2 {
        scenario.update(0.5);
    }
    scenario
        .probe("fighter")
        .assert_activity_state(ActivityStateTag::Moving)
        .apply_effect("effect.condition.paralyzed");

    let position = scenario.position("fighter");
    assert!(position.x > 0.0);
    scenario.update(0.5);
    assert_eq!(scenario.position("fighter"), position);
    scenario
        .probe("fighter")
        .assert_activity_state(ActivityStateTag::Idle);
}
