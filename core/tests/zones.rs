use nat20_core::{
    components::{
        ability::Ability,
        actions::action::ActionResultComponent,
        activity::ActivityStateTag,
        d20::{D20CheckKind, D20CheckOutcome},
        saving_throw::SavingThrowKind,
    },
    engine::event::{Event, EventKind},
    persistence::{
        engine::{SaveFileTarget, can_save},
        registry::LoadPolicy,
    },
    registry::serialize::zone::ZoneDefinition,
    replication::Replicator,
    test_utils::{
        fixtures,
        players::HOST,
        scenario::{Operator, Scenario},
    },
};
use rstest::rstest;
use serde_json::{Value, json};

const FAR_AWAY: [f32; 3] = [30.0, 0.0, 0.0];

fn cleric() -> Scenario {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("cleric", "hero.cleric")
        .level(5)
        .position([0.0, 0.0, 0.0], false)
        .spawn();
    scenario
}

fn spawn_dummy(scenario: &mut Scenario, handle: &str, position: [f32; 3]) {
    scenario
        .spawn_monster(handle, "monster.training_dummy")
        .owner(Some(HOST))
        .faction("faction.goblins")
        .position(position, false)
        .spawn();
}

/// Casting the spell has a result too, but only the zone deals damage
fn dealt_damage(event: &Event) -> bool {
    matches!(&event.kind, EventKind::ActionResult { result, .. }
        if result
            .components()
            .iter()
            .any(|component| matches!(component, ActionResultComponent::Damage(_))))
}

fn zone_results(scenario: &Scenario) -> usize {
    scenario
        .event_filter()
        .action_performed("action.spirit_guardians")
        .filter()
        .into_iter()
        .filter(|event| dealt_damage(event))
        .count()
}

/// Clients save from their replica, so it has to agree with the server
#[track_caller]
fn assert_can_save(scenario: &Scenario, expected: bool) {
    let mut replica = fixtures::engine::engine_state();
    Replicator::default()
        .changes(&scenario.engine_state)
        .apply(&mut replica);
    assert_eq!(can_save(&scenario.engine_state).is_ok(), expected, "server");
    assert_eq!(can_save(&replica).is_ok(), expected, "replica");
}

/// The zone deals with one target per update, so someone can enter while it's
/// still busy with the ones already there
#[test]
fn entering_a_busy_zone_does_not_skip_the_remaining_targets() {
    let mut scenario = cleric();
    spawn_dummy(&mut scenario, "first", [2.0, 0.0, 0.0]);
    spawn_dummy(&mut scenario, "second", [-2.0, 0.0, 0.0]);
    spawn_dummy(&mut scenario, "late", FAR_AWAY);

    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .auto_update(false)
        .perform();
    for _ in 0..10 {
        if zone_results(&scenario) > 0 {
            break;
        }
        scenario.update(0.5);
    }
    assert_eq!(zone_results(&scenario), 1);

    scenario.probe("late").teleport([0.0, 0.0, 2.0]);
    for _ in 0..10 {
        scenario.update(0.5);
    }

    // Both of the original targets, and then everyone once "late" has entered
    assert_eq!(zone_results(&scenario), 2 + 3);
    for handle in ["first", "second", "late"] {
        let max_hp = scenario.probe(handle).max_hp();
        scenario.probe(handle).assert_hp(Operator::Less(max_hp));
    }
}

#[test]
fn zone_finishes_after_a_reaction_to_its_saving_throw() {
    let mut scenario = cleric();
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .level(9)
        .faction("faction.goblins")
        .position([2.0, 0.0, 0.0], false)
        .spawn();
    scenario.probe("fighter").d20_force_outcome(
        D20CheckKind::SavingThrow(SavingThrowKind::Ability(Ability::Wisdom)),
        D20CheckOutcome::CriticalFailure,
    );

    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .perform();
    assert_eq!(zone_results(&scenario), 0);

    scenario
        .probe("fighter")
        .react()
        .option_id("action.fighter.indomitable")
        .perform();

    assert_eq!(zone_results(&scenario), 1);
    let max_hp = scenario.probe("fighter").max_hp();
    scenario.probe("fighter").assert_hp(Operator::Less(max_hp));
}

#[test]
fn save_blocked_by_busy_zone() {
    let mut scenario = cleric();
    for (handle, x) in [("a", 1.0), ("b", 2.0), ("c", 3.0), ("d", 4.0), ("e", 5.0)] {
        spawn_dummy(&mut scenario, handle, [x, 0.0, 0.0]);
    }
    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .auto_update(false)
        .perform();

    // The cleric is done casting before the zone has dealt with everyone
    for _ in 0..10 {
        scenario.update(0.5);
        if zone_results(&scenario) == 4 {
            break;
        }
    }
    assert_eq!(zone_results(&scenario), 4);
    scenario
        .probe("cleric")
        .assert_activity_state(ActivityStateTag::Idle);
    assert_can_save(&scenario, false);

    for _ in 0..3 {
        scenario.update(0.5);
    }
    assert_eq!(zone_results(&scenario), 5);
    assert_can_save(&scenario, true);
}

#[test]
fn zone_still_works_after_loading() {
    let mut scenario = cleric();
    spawn_dummy(&mut scenario, "dummy", FAR_AWAY);
    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .perform();
    assert_eq!(zone_results(&scenario), 0);

    let save = scenario.save_to_target(SaveFileTarget::String).unwrap();
    scenario
        .load_from_source(save, LoadPolicy::Strict, false)
        .unwrap();

    scenario.probe("dummy").teleport([2.0, 0.0, 0.0]);
    for _ in 0..3 {
        scenario.update(0.5);
    }
    assert_eq!(zone_results(&scenario), 1);
    assert_can_save(&scenario, true);
}

#[test]
fn zone_follows_its_owner() {
    let mut scenario = cleric();
    spawn_dummy(&mut scenario, "dummy", FAR_AWAY);
    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .perform();
    assert_eq!(zone_results(&scenario), 0);

    let [x, y, z] = FAR_AWAY;
    scenario.probe("cleric").teleport([x - 2.0, y, z]);
    for _ in 0..3 {
        scenario.update(0.5);
    }
    assert_eq!(zone_results(&scenario), 1);
}

/// These can't work in a zone, so they should fail when loading it rather than when
/// someone walks into it
#[rstest]
#[should_panic(expected = "a zone needs phases")]
#[case::no_phases(json!([]))]
#[should_panic(expected = "must have `immediate` delivery")]
#[case::projectile(json!([{
    "payload": {
        "components": [{ "damage": "1d8;radiant" }],
        "delivery": { "projectile": { "trajectory": "ray", "velocity": "10 m/s" } }
    }
}]))]
#[should_panic(expected = "the first phase cannot have `requires`")]
#[case::requires_nothing(json!([{
    "requires": "success",
    "payload": { "components": [{ "damage": "1d8;radiant" }], "delivery": "immediate" }
}]))]
fn invalid_zone_is_rejected(#[case] phases: Value) {
    let zone: ZoneDefinition = serde_json::from_value(json!({
        "id": "nat20_core::zone.test",
        "shape": { "emmanation": { "radius": "15 ft" } },
        "allowed_targets": [],
        "phases": phases
    }))
    .unwrap();
    zone.validate();
}
