use hecs::Entity;
use nat20_core::{
    components::{
        ability::Ability,
        actions::execution::{ActionExecutor, ExecutionStatus, PhaseState, WaitReason},
        d20::{D20CheckKind, D20CheckOutcome},
        id::ActionId,
        saving_throw::SavingThrowKind,
    },
    engine::action_prompt::ActionData,
    entities::common::spawn_bundle,
    systems,
    test_utils::scenario::{Operator, Scenario},
};
use rstest::rstest;

const SACRED_FLAME: &str = "action.sacred_flame";
const DEXTERITY_SAVE: D20CheckKind =
    D20CheckKind::SavingThrow(SavingThrowKind::Ability(Ability::Dexterity));

/// The fighters can react to a failed save with Indomitable
fn cleric_vs_fighters() -> Scenario {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("cleric", "hero.cleric")
        .position([0.0, 0.0, 0.0], false)
        .spawn();
    for (handle, x) in [("first", 3.0), ("second", -3.0)] {
        scenario
            .spawn_hero(handle, "hero.fighter")
            .level(9)
            .position([x, 0.0, 0.0], false)
            .spawn();
    }
    scenario
}

fn sacred_flame(scenario: &Scenario, target: &str) -> ActionData {
    let action_id = ActionId::from(SACRED_FLAME);
    let cleric = scenario.entity_identifier("cleric");
    let (context, cost) = systems::actions::available_actions(&scenario.engine_state, cleric.id())
        [&action_id][0]
        .clone();
    ActionData::new(
        cleric,
        action_id,
        context,
        cost,
        vec![scenario.target(target)],
    )
}

/// Has something that isn't a creature run the action's phases on the actor's behalf,
/// picking the targets itself
fn execute_for_actor(scenario: &mut Scenario, action_data: ActionData, target: &str) -> Entity {
    let target = scenario.entity(target);
    let action = systems::actions::get_action(&action_data.action_id).unwrap();
    let phases = PhaseState::from_specs(&action_data, &action.kind().phases(None), |_, _| {
        vec![target]
    });

    let engine_state = &mut scenario.engine_state;
    let executor = spawn_bundle(engine_state, (ActionExecutor::default(),), None);
    systems::actions::start_execution(engine_state, executor, action_data, phases);
    systems::actions::advance_execution(engine_state, executor);
    executor
}

fn assert_damaged(scenario: &mut Scenario, handle: &str, damaged: bool) {
    let max_hp = scenario.probe(handle).max_hp();
    scenario.probe(handle).assert_hp(if damaged {
        Operator::Less(max_hp)
    } else {
        Operator::Equal(max_hp)
    });
}

fn is_done(scenario: &Scenario, executor: Entity) -> bool {
    systems::actions::execution_status(&scenario.engine_state, executor).is_none()
}

#[test]
fn executor_does_not_need_to_be_the_actor() {
    let mut scenario = cleric_vs_fighters();
    scenario
        .probe("first")
        .d20_force_outcome(DEXTERITY_SAVE, D20CheckOutcome::CriticalFailure);

    let action = sacred_flame(&scenario, "first");
    let executor = execute_for_actor(&mut scenario, action, "first");
    assert!(!is_done(&scenario, executor), "should wait for a reaction");
    assert_damaged(&mut scenario, "first", false);

    scenario.probe("first").react().option_none().perform();

    assert!(is_done(&scenario, executor));
    assert_damaged(&mut scenario, "first", true);
    // The Cleric is still the one who did it, but isn't doing anything themselves
    scenario
        .event_filter()
        .actor("cleric")
        .action_performed(SACRED_FLAME)
        .assert_event_count(1);
    let cleric = scenario.entity("cleric");
    assert_eq!(
        systems::actions::execution_status(&scenario.engine_state, cleric),
        None
    );
}

/// Both are waiting for a save by a different fighter, and have to get their own
/// result back
#[test]
fn executor_and_actor_can_wait_at_the_same_time() {
    let mut scenario = cleric_vs_fighters();
    for handle in ["first", "second"] {
        scenario
            .probe(handle)
            .d20_force_outcome(DEXTERITY_SAVE, D20CheckOutcome::CriticalFailure);
    }

    // Before casting it, since that uses up the action
    let action = sacred_flame(&scenario, "second");
    scenario
        .probe("cleric")
        .act(SACRED_FLAME)
        .target_entity("first")
        .perform();
    let executor = execute_for_actor(&mut scenario, action, "second");
    let cleric = scenario.entity("cleric");
    let waiting = Some(ExecutionStatus::Waiting(WaitReason::EventResolution));
    for entity in [cleric, executor] {
        assert_eq!(
            systems::actions::execution_status(&scenario.engine_state, entity),
            waiting
        );
    }

    // The latest reaction window has to be answered first
    scenario.probe("second").react().option_none().perform();
    assert!(is_done(&scenario, executor));
    assert_damaged(&mut scenario, "second", true);
    assert_eq!(
        systems::actions::execution_status(&scenario.engine_state, cleric),
        waiting
    );
    assert_damaged(&mut scenario, "first", false);

    scenario.probe("first").react().option_none().perform();
    assert_damaged(&mut scenario, "first", true);
}

/// The save belongs to the fighter's scope, but it's the cleric who's waiting for it
#[rstest]
#[case::caster_in_encounter("cleric", "fighter")]
#[case::target_in_encounter("fighter", "cleric")]
fn waiting_for_someone_in_another_scope(#[case] in_encounter: &str, #[case] outside: &str) {
    let mut scenario = Scenario::new();
    let spawn = |scenario: &mut Scenario, handle: &str| match handle {
        "cleric" => scenario.spawn_hero(handle, "hero.cleric").spawn(),
        _ => scenario
            .spawn_hero(handle, "hero.fighter")
            .level(9)
            .position([3.0, 0.0, 0.0], false)
            .spawn(),
    };
    spawn(&mut scenario, in_encounter);
    scenario
        .encounter()
        .initiative_order(vec![in_encounter])
        .build();
    // Too late to be part of the encounter
    spawn(&mut scenario, outside);
    scenario
        .probe("fighter")
        .d20_force_outcome(DEXTERITY_SAVE, D20CheckOutcome::CriticalFailure);

    scenario
        .probe("cleric")
        .act(SACRED_FLAME)
        .target_entity("fighter")
        .perform();
    let cleric = scenario.entity("cleric");
    assert_eq!(
        systems::actions::execution_status(&scenario.engine_state, cleric),
        Some(ExecutionStatus::Waiting(WaitReason::EventResolution))
    );

    scenario.probe("fighter").react().option_none().perform();

    assert!(is_done(&scenario, cleric));
    assert_damaged(&mut scenario, "fighter", true);
}
