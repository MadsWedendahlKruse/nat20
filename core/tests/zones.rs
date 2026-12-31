use hecs::Entity;
use nat20_core::{
    components::{
        ability::Ability,
        actions::action::ActionResultComponent,
        activity::{ActivityState, ActivityStateTag},
        d20::{D20CheckKind, D20CheckOutcome},
        damage::{AttackSource, DamageType},
        items::equipment::weapon::WeaponKind,
        saving_throw::SavingThrowKind,
    },
    engine::{
        encounter::TurnPhase,
        event::{EncounterEvent, Event, EventKind},
    },
    entities::zone::ZoneOccupants,
    persistence::{
        engine::{SaveFileTarget, can_save},
        registry::LoadPolicy,
    },
    replication::Replicator,
    systems,
    test_utils::{
        fixtures,
        players::HOST,
        scenario::{Operator, Scenario},
    },
};
use parry3d::na::Point3;
use rstest::rstest;
use uom::si::length::meter;

const FAR_AWAY: [f32; 3] = [30.0, 0.0, 0.0];
const INSIDE: [f32; 3] = [2.0, 0.0, 0.0];

fn cleric() -> Scenario {
    let mut scenario = Scenario::new();
    spawn_cleric(&mut scenario);
    scenario
}

fn spawn_cleric(scenario: &mut Scenario) {
    scenario
        .spawn_hero("cleric", "hero.cleric")
        .level(5)
        .position([0.0, 0.0, 0.0], false)
        .spawn();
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

/// Fails its save, but can react to that with Indomitable
fn spawn_fighter(scenario: &mut Scenario, position: [f32; 3]) {
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .level(9)
        .faction("faction.goblins")
        .position(position, false)
        .spawn();
    scenario.probe("fighter").d20_force_outcome(
        D20CheckKind::SavingThrow(SavingThrowKind::Ability(Ability::Wisdom)),
        D20CheckOutcome::Failure,
    );
}

/// Waiting for the fighter to react
fn busy_zone() -> Scenario {
    let mut scenario = cleric();
    spawn_fighter(&mut scenario, INSIDE);
    spawn_dummy(&mut scenario, "inside", [-2.0, 0.0, 0.0]);
    spawn_dummy(&mut scenario, "late", FAR_AWAY);

    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .variant("variant.spirit_guardians.radiant")
        .perform();
    assert_eq!(zone_results(&scenario), 0);
    scenario
}

fn busy_zone_in_encounter() -> Scenario {
    let mut scenario = cleric();
    spawn_fighter(&mut scenario, FAR_AWAY);
    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .variant("variant.spirit_guardians.radiant")
        .perform();
    scenario
        .encounter()
        .initiative_order(vec!["fighter", "cleric"])
        .build();
    // Too late to be part of the encounter
    spawn_dummy(&mut scenario, "late", FAR_AWAY);
    teleport(&mut scenario, "fighter", INSIDE);
    assert_eq!(zone_results(&scenario), 0);
    scenario
}

#[test]
fn everyone_is_affected_at_once() {
    let mut scenario = cleric();
    let dummies = [("a", 1.0), ("b", 2.0), ("c", 3.0)];
    for (handle, _) in dummies {
        spawn_dummy(&mut scenario, handle, FAR_AWAY);
    }
    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .variant("variant.spirit_guardians.radiant")
        .perform();

    for (handle, x) in dummies {
        scenario.probe(handle).teleport([x, 0.0, 0.0]);
    }
    scenario.update(0.0);

    for (handle, _) in dummies {
        assert_eq!(zone_results_for(&scenario, handle), 1, "{handle}");
    }
    assert_can_save(&scenario, true);
}

#[test]
fn entering_a_busy_zone_does_not_skip_anyone() {
    let mut scenario = busy_zone();

    teleport(&mut scenario, "late", [0.0, 0.0, 2.0]);
    assert_eq!(zone_results(&scenario), 0);

    scenario.react("fighter").option_none().perform();
    scenario.update(0.0);
    for handle in ["fighter", "inside", "late"] {
        assert_eq!(zone_results_for(&scenario, handle), 1, "{handle}");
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
        .variant("variant.spirit_guardians.radiant")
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
    let mut scenario = busy_zone();
    // The cleric is done casting, so it's only the zone that's busy
    scenario
        .probe("cleric")
        .assert_activity_state(ActivityStateTag::Idle);
    assert_can_save(&scenario, false);

    scenario.react("fighter").option_none().perform();
    assert_can_save(&scenario, true);
}

#[test]
fn zone_still_works_after_loading() {
    let mut scenario = cleric();
    spawn_dummy(&mut scenario, "dummy", FAR_AWAY);
    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .variant("variant.spirit_guardians.radiant")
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
        .variant("variant.spirit_guardians.radiant")
        .perform();
    assert_eq!(zone_results(&scenario), 0);

    let [x, y, z] = FAR_AWAY;
    scenario.probe("cleric").teleport([x - 2.0, y, z]);
    for _ in 0..3 {
        scenario.update(0.5);
    }
    assert_eq!(zone_results(&scenario), 1);
}

/// Long enough for a turn to pass out of combat, and for the zone to deal with it
fn wait_a_turn(scenario: &mut Scenario) {
    for _ in 0..14 {
        scenario.update(0.5);
    }
}

fn zone_results_for(scenario: &Scenario, handle: &str) -> usize {
    let entity = scenario.entity(handle);
    scenario
        .event_filter()
        .action_performed("action.spirit_guardians")
        .filter()
        .into_iter()
        .filter(|event| dealt_damage(event))
        .filter(|event| {
            matches!(&event.kind, EventKind::ActionResult { result, .. }
                if result.target.id() == entity)
        })
        .count()
}

/// Cast before the fight starts, so nobody is inside on the first turn
fn encounter_with_zone(initiative_order: Vec<&str>) -> Scenario {
    let mut scenario = cleric();
    spawn_dummy(&mut scenario, "dummy", FAR_AWAY);
    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .variant("variant.spirit_guardians.radiant")
        .perform();
    scenario
        .encounter()
        .initiative_order(initiative_order)
        .build();
    scenario
}

fn teleport(scenario: &mut Scenario, handle: &str, position: [f32; 3]) {
    scenario.probe(handle).teleport(position);
    scenario.update(0.0);
}

#[test]
fn going_in_and_out_triggers_once_per_turn() {
    let mut scenario = encounter_with_zone(vec!["dummy", "cleric"]);

    for _ in 0..3 {
        teleport(&mut scenario, "dummy", INSIDE);
        teleport(&mut scenario, "dummy", FAR_AWAY);
    }
    teleport(&mut scenario, "dummy", INSIDE);
    assert_eq!(zone_results(&scenario), 1);

    // Still the same turn
    scenario.probe("dummy").end_turn();
    assert_eq!(zone_results(&scenario), 1);
}

#[test]
fn limit_is_per_turn_and_not_per_round() {
    let mut scenario = encounter_with_zone(vec!["cleric", "dummy"]);

    // E.g. pushed inside on the cleric's turn
    teleport(&mut scenario, "dummy", INSIDE);
    assert_eq!(zone_results(&scenario), 1);
    // Someone else's turn ending doesn't matter
    scenario.probe("cleric").end_turn();
    assert_eq!(zone_results(&scenario), 1);

    scenario.probe("dummy").end_turn();
    assert_eq!(zone_results(&scenario), 2);
}

#[test]
fn every_turn_counts_no_matter_whose_it_is() {
    let mut scenario = cleric();
    spawn_dummy(&mut scenario, "dummy", FAR_AWAY);
    spawn_dummy(&mut scenario, "other", FAR_AWAY);
    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .variant("variant.spirit_guardians.radiant")
        .perform();
    scenario
        .encounter()
        .initiative_order(vec!["cleric", "other", "dummy"])
        .build();

    // E.g. pushed in and out by both of them
    for (turn, handle) in ["cleric", "other"].into_iter().enumerate() {
        teleport(&mut scenario, "dummy", INSIDE);
        teleport(&mut scenario, "dummy", FAR_AWAY);
        assert_eq!(zone_results(&scenario), turn + 1);
        scenario.probe(handle).end_turn();
    }
}

#[test]
fn turn_end_triggers_after_loading() {
    let mut scenario = encounter_with_zone(vec!["cleric", "dummy"]);
    teleport(&mut scenario, "dummy", INSIDE);
    assert_eq!(zone_results(&scenario), 1);

    let save = scenario.save_to_target(SaveFileTarget::String).unwrap();
    scenario
        .load_from_source(save, LoadPolicy::Strict, false)
        .unwrap();

    scenario.probe("cleric").end_turn();
    scenario.probe("dummy").end_turn();
    assert_eq!(zone_results(&scenario), 2);
}

fn zones(scenario: &Scenario) -> Vec<Entity> {
    scenario
        .engine_state
        .world
        .query::<&ZoneOccupants>()
        .iter()
        .map(|(entity, _)| entity)
        .collect()
}

/// The attack happens in the same update that the zone would've been updated in
#[rstest]
fn losing_concentration_removes_the_zone(#[values(false, true)] after_loading: bool) {
    let mut scenario = cleric();
    scenario
        .spawn_hero("attacker", "hero.fighter")
        .level(5)
        .faction("faction.goblins")
        .position([1.0, 0.0, 0.0], false)
        .spawn();
    scenario.probe("attacker").d20_force_outcome(
        D20CheckKind::SavingThrow(SavingThrowKind::Ability(Ability::Wisdom)),
        D20CheckOutcome::Success,
    );
    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .variant("variant.spirit_guardians.radiant")
        .perform();
    scenario
        .probe("cleric")
        .assert_concentration("zone.spirit_guardians.radiant");
    if after_loading {
        let save = scenario.save_to_target(SaveFileTarget::String).unwrap();
        scenario
            .load_from_source(save, LoadPolicy::Strict, false)
            .unwrap();
    }

    scenario.probe("cleric").d20_force_outcome(
        D20CheckKind::SavingThrow(SavingThrowKind::Concentration),
        D20CheckOutcome::Failure,
    );
    scenario.probe("attacker").d20_force_outcome(
        D20CheckKind::AttackRoll(AttackSource::Weapon(WeaponKind::Melee)),
        D20CheckOutcome::Success,
    );
    scenario
        .probe("attacker")
        .act("action.melee_attack")
        .target_entity("cleric")
        .perform();

    assert_eq!(zones(&scenario), vec![]);
    scenario.probe("cleric").assert_no_concentration();
}

#[rstest]
fn zone_expires_out_of_combat(#[values(false, true)] after_loading: bool) {
    let mut scenario = cleric();
    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .variant("variant.spirit_guardians.radiant")
        .perform();
    for _ in 0..9 {
        scenario.update(60.0);
    }
    assert_eq!(zones(&scenario).len(), 1);

    if after_loading {
        let save = scenario.save_to_target(SaveFileTarget::String).unwrap();
        scenario
            .load_from_source(save, LoadPolicy::Strict, false)
            .unwrap();
    }

    scenario.update(60.0);
    assert_eq!(zones(&scenario), vec![]);
    scenario.probe("cleric").assert_no_concentration();
}

/// 10 minutes are 100 rounds, and it ends right as the last one is over
#[test]
fn zone_expires_at_the_start_of_the_casters_turn() {
    let mut scenario = cleric();
    scenario
        .encounter()
        .initiative_order(vec!["cleric"])
        .build();
    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .variant("variant.spirit_guardians.radiant")
        .perform();

    for _ in 0..99 {
        scenario.probe("cleric").end_turn();
    }
    scenario.update(0.0);
    assert_eq!(zones(&scenario).len(), 1);

    scenario.probe("cleric").end_turn();
    scenario.update(0.0);
    assert_eq!(zones(&scenario), vec![]);
}

#[test]
fn casting_it_again_replaces_the_zone() {
    let mut scenario = cleric();
    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .variant("variant.spirit_guardians.radiant")
        .perform();
    let first = zones(&scenario);
    wait_a_turn(&mut scenario);
    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .variant("variant.spirit_guardians.radiant")
        .perform();

    let second = zones(&scenario);
    assert_eq!(second.len(), 1);
    assert_ne!(first, second);
    scenario
        .probe("cleric")
        .assert_concentration("zone.spirit_guardians.radiant");
}

/// The fighter's save no longer has anyone waiting for its result
#[test]
fn losing_concentration_while_the_zone_waits_for_a_reaction() {
    let mut scenario = busy_zone();
    let cleric = scenario.entity("cleric");
    systems::spells::break_concentration(&mut scenario.engine_state, cleric);

    scenario.react("fighter").option_none().perform();
    assert_eq!(zones(&scenario), vec![]);
    assert_eq!(zone_results(&scenario), 0);
    assert_can_save(&scenario, true);
}

#[test]
fn despawned_zone_leaves_concentration() {
    let mut scenario = cleric();
    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .variant("variant.spirit_guardians.radiant")
        .perform();
    scenario.engine_state.despawn(zones(&scenario)[0]).unwrap();
    scenario.probe("cleric").assert_no_concentration();
}

#[test]
fn despawned_zone_stops_listening() {
    let mut scenario = encounter_with_zone(vec!["dummy", "cleric"]);
    scenario.engine_state.despawn(zones(&scenario)[0]).unwrap();

    // Panics if anything still looks for the zone
    scenario.probe("dummy").teleport(INSIDE).end_turn();
    assert_eq!(zone_results(&scenario), 0);
}

#[test]
fn staying_inside_out_of_combat_triggers_every_turn() {
    let mut scenario = cleric();
    spawn_dummy(&mut scenario, "dummy", FAR_AWAY);
    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .variant("variant.spirit_guardians.radiant")
        .perform();
    wait_a_turn(&mut scenario);
    assert_eq!(zone_results(&scenario), 0);

    teleport(&mut scenario, "dummy", INSIDE);
    assert_eq!(zone_results(&scenario), 1);
    // The rest of this turn, and then three whole ones
    for _ in 0..48 {
        scenario.update(0.5);
    }
    assert_eq!(zone_results(&scenario), 4);

    teleport(&mut scenario, "dummy", FAR_AWAY);
    wait_a_turn(&mut scenario);
    assert_eq!(zone_results(&scenario), 4);
}

#[test]
fn limit_survives_loading() {
    let mut scenario = encounter_with_zone(vec!["dummy", "cleric"]);
    teleport(&mut scenario, "dummy", INSIDE);
    assert_eq!(zone_results(&scenario), 1);

    let save = scenario.save_to_target(SaveFileTarget::String).unwrap();
    scenario
        .load_from_source(save, LoadPolicy::Strict, false)
        .unwrap();

    teleport(&mut scenario, "dummy", FAR_AWAY);
    teleport(&mut scenario, "dummy", INSIDE);
    assert_eq!(zone_results(&scenario), 1);
}

/// Everyone in the encounter is paused while the zone waits for a reaction, but time
/// still passes for those outside it
#[test]
fn ending_a_turn_in_a_busy_zone_from_outside_the_encounter() {
    let mut scenario = busy_zone_in_encounter();

    scenario.probe("late").teleport([0.0, 0.0, 2.0]);
    wait_a_turn(&mut scenario);
    scenario.probe("late").teleport(FAR_AWAY);
    assert_eq!(zone_results(&scenario), 0);

    scenario.react("fighter").option_none().perform();
    scenario.update(0.0);
    assert_eq!(zone_results_for(&scenario, "fighter"), 1);
    assert_eq!(zone_results_for(&scenario, "late"), 1);
}

#[test]
fn zone_finishes_after_a_reaction_from_inside_an_encounter() {
    let mut scenario = Scenario::new();
    spawn_fighter(&mut scenario, INSIDE);
    scenario
        .encounter()
        .initiative_order(vec!["fighter"])
        .build();
    // Too late to be part of the encounter
    spawn_cleric(&mut scenario);

    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .variant("variant.spirit_guardians.radiant")
        .perform();
    assert_can_save(&scenario, false);

    scenario.react("fighter").option_none().perform();
    assert_eq!(zone_results_for(&scenario, "fighter"), 1);
    assert_can_save(&scenario, true);
}

#[test]
fn next_turn_waits_for_the_zone_at_the_end_of_a_turn() {
    let mut scenario = cleric();
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .level(9)
        .faction("faction.goblins")
        .position(FAR_AWAY, false)
        .spawn();
    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .variant("variant.spirit_guardians.radiant")
        .perform();
    scenario
        .encounter()
        .initiative_order(vec!["cleric", "fighter"])
        .build();
    scenario.probe("fighter").d20_force_outcome(
        D20CheckKind::SavingThrow(SavingThrowKind::Ability(Ability::Wisdom)),
        D20CheckOutcome::Failure,
    );

    scenario.probe("cleric").end_turn();
    // The zone hasn't noticed them yet when they end their turn
    scenario.probe("fighter").teleport(INSIDE).end_turn();
    assert_eq!(zone_results(&scenario), 0);
    let fighter = scenario.entity("fighter");
    let encounter = scenario.engine_state.encounter_for_entity(fighter).unwrap();
    assert_eq!(encounter.current_entity(), fighter);
    assert_eq!(encounter.turn_phase(), TurnPhase::Ending);

    scenario.react("fighter").option_none().perform();

    let events = &scenario.engine_state.event_log.events;
    let damage = events.iter().position(dealt_damage).unwrap();
    // The cleric is first in the next round
    let next_turn = events
        .iter()
        .position(|event| {
            matches!(
                &event.kind,
                EventKind::Encounter(EncounterEvent::NewRound(_, 2))
            )
        })
        .unwrap();
    assert!(damage < next_turn);
    assert_eq!(zone_results(&scenario), 1);
    scenario.probe("cleric").end_turn();
}

#[test]
fn being_revived_in_a_zone_is_not_entering_it() {
    let mut scenario = cleric();
    spawn_dummy(&mut scenario, "dummy", [2.0, 0.0, 0.0]);
    scenario.probe("dummy").kill_outright();
    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .variant("variant.spirit_guardians.radiant")
        .perform();
    assert_eq!(zone_results(&scenario), 0);

    scenario.probe("dummy").revive();
    // No time passes, since ending its turn inside would trigger the zone
    for _ in 0..3 {
        scenario.update(0.0);
    }
    assert_eq!(zone_results(&scenario), 0);
}

/// Everything is sent again when it changes, so a zone where nothing happens shouldn't
#[test]
fn idle_zone_is_not_replicated_again() {
    let mut scenario = cleric();
    for (handle, x) in [("a", 1.0), ("b", 2.0), ("c", 3.0), ("d", 4.0)] {
        spawn_dummy(&mut scenario, handle, [x, 0.0, 0.0]);
    }
    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .variant("variant.spirit_guardians.radiant")
        .perform();

    let zone = scenario
        .engine_state
        .world
        .query::<&ZoneOccupants>()
        .iter()
        .map(|(entity, _)| entity)
        .next()
        .unwrap();
    let mut replicator = Replicator::default();
    replicator.changes(&scenario.engine_state);
    scenario.update(0.5);
    let changes = replicator.changes(&scenario.engine_state);
    assert!(changes.updated.iter().all(|(entity, _)| *entity != zone));
}

const HALF_SPEED: &str = "effect.spell.spirit_guardians";

/// Training dummies have no Speed to halve
fn cast_with_walker(position: [f32; 3]) -> Scenario {
    let mut scenario = cleric();
    scenario
        .spawn_hero("walker", "hero.fighter")
        .level(5)
        .faction("faction.goblins")
        .position(position, false)
        .spawn();
    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .variant("variant.spirit_guardians.radiant")
        .perform();
    scenario
}

#[rstest]
fn effects_last_while_inside(#[values(false, true)] after_loading: bool) {
    let mut scenario = cast_with_walker(FAR_AWAY);
    let speed = scenario.probe("walker").movement_speed();
    assert!(speed.value > 0.0);

    teleport(&mut scenario, "walker", INSIDE);
    if after_loading {
        let save = scenario.save_to_target(SaveFileTarget::String).unwrap();
        scenario
            .load_from_source(save, LoadPolicy::Strict, false)
            .unwrap();
    }
    scenario.update(0.0);
    scenario
        .probe("walker")
        .assert_effect_instances(HALF_SPEED, 1)
        .assert_movement_speed(Operator::Equal(speed / 2.0));
    scenario.probe("cleric").assert_no_effect(HALF_SPEED);

    teleport(&mut scenario, "walker", FAR_AWAY);
    scenario
        .probe("walker")
        .assert_no_effect(HALF_SPEED)
        .assert_movement_speed(Operator::Equal(speed));
}

#[test]
fn effects_end_with_the_zone() {
    let mut scenario = cast_with_walker(INSIDE);
    scenario.probe("walker").assert_effect(HALF_SPEED);

    let cleric = scenario.entity("cleric");
    systems::spells::break_concentration(&mut scenario.engine_state, cleric);
    scenario.probe("walker").assert_no_effect(HALF_SPEED);
}

/// It only affects the living
#[test]
fn effects_follow_who_the_zone_affects() {
    let mut scenario = cast_with_walker(INSIDE);

    scenario.probe("walker").kill_outright();
    scenario.update(0.0);
    scenario.probe("walker").assert_no_effect(HALF_SPEED);

    scenario.probe("walker").revive();
    scenario.update(0.0);
    scenario.probe("walker").assert_effect(HALF_SPEED);
}

/// They have the same effect, but each only removes its own
#[test]
fn overlapping_zones() {
    let mut scenario = cast_with_walker([6.0, 0.0, 0.0]);
    let speed = scenario.probe("walker").movement_speed();
    scenario
        .spawn_hero("other", "hero.cleric")
        .level(5)
        .position([8.0, 0.0, 0.0], false)
        .spawn();
    scenario
        .probe("other")
        .act("action.spirit_guardians")
        .variant("variant.spirit_guardians.radiant")
        .perform();
    scenario.update(0.0);

    for (x, instances) in [(6.0, 1), (4.0, 2), (6.0, 1)] {
        teleport(&mut scenario, "walker", [x, 0.0, 0.0]);
        scenario
            .probe("walker")
            .assert_effect_instances(HALF_SPEED, instances)
            .assert_movement_speed(Operator::Equal(speed / 2.0));
    }
}

/// They get to move first, on a turn of their own
fn encounter_with_walker(position: [f32; 3]) -> Scenario {
    let mut scenario = cast_with_walker(position);
    scenario
        .encounter()
        .initiative_order(vec!["walker"])
        .build();
    scenario.update(0.0);
    scenario
}

fn is_moving(scenario: &Scenario) -> bool {
    let walker = scenario.entity("walker");
    systems::helpers::get_component::<ActivityState>(&scenario.engine_state.world, walker).tag()
        == ActivityStateTag::Moving
}

/// Small steps, so they don't get far into the zone before being slowed down.
/// Returns where they were when they went in or out of the zone.
fn walk_until_stopped(scenario: &mut Scenario) -> Option<Point3<f32>> {
    let slowed_at_start = scenario.probe("walker").has_effect(HALF_SPEED);
    let mut crossed_at = None;
    while is_moving(scenario) {
        scenario.update(0.01);
        if crossed_at.is_none()
            && scenario.probe("walker").has_effect(HALF_SPEED) != slowed_at_start
        {
            crossed_at = Some(scenario.position("walker"));
        }
    }
    crossed_at
}

#[test]
fn walking_in_halves_the_remaining_movement() {
    let mut scenario = encounter_with_walker([10.0, 0.0, 0.0]);
    let speed = scenario.probe("walker").movement_speed().get::<meter>();
    let start = scenario.position("walker");

    scenario
        .probe("walker")
        .try_move_to([1.5, 0.0, 0.0])
        .unwrap();
    let slowed_at = walk_until_stopped(&mut scenario).unwrap();

    let outside = (slowed_at - start).norm();
    let inside = (scenario.position("walker") - slowed_at).norm();
    assert!(inside > 1.0);
    assert!((outside + 2.0 * inside - speed).abs() < 0.1);
    assert!(scenario.probe("walker").remaining_movement().get::<meter>() < 0.01);
}

#[test]
fn walking_out_doubles_the_remaining_movement() {
    let mut scenario = encounter_with_walker([3.0, 0.0, 0.0]);
    let half_speed = scenario.probe("walker").movement_speed();

    scenario
        .probe("walker")
        .try_move_to([3.0, 0.0, 2.0])
        .unwrap();
    walk_until_stopped(&mut scenario);
    let remaining = scenario.probe("walker").remaining_movement();
    assert!((half_speed - remaining).get::<meter>() > 1.9);

    teleport(&mut scenario, "walker", FAR_AWAY);
    assert_eq!(
        scenario.probe("walker").remaining_movement(),
        remaining * 2.0
    );
}

/// Both goals are out of reach when they start, and only one of them still is outside
#[rstest]
#[case::in_reach(8.0, true)]
#[case::out_of_reach(12.0, false)]
fn walking_out_continues_towards_the_goal(#[case] goal: f32, #[case] in_reach: bool) {
    let mut scenario = encounter_with_walker([3.0, 0.0, 0.0]);
    let start = scenario.position("walker");
    let half_speed = scenario.probe("walker").remaining_movement().get::<meter>();
    assert!(goal - start.x > half_speed);

    scenario
        .probe("walker")
        .try_move_to([goal, 0.0, 0.0])
        .unwrap();
    let left_at = walk_until_stopped(&mut scenario).unwrap();
    let end = scenario.position("walker");

    if in_reach {
        assert!((end.x - goal).abs() < 0.01);
    } else {
        let cost = 2.0 * (left_at - start).norm() + (end - left_at).norm();
        assert!((cost - 2.0 * half_speed).abs() < 0.1);
    }
}

#[rstest]
fn dying_on_the_way_in_stops_them(#[values(false, true)] in_combat: bool) {
    const START: [f32; 3] = [10.0, 0.0, 0.0];
    let mut scenario = if in_combat {
        encounter_with_walker(START)
    } else {
        cast_with_walker(START)
    };
    let hp = scenario.probe("walker").hp();
    scenario.probe("walker").damage(hp - 1, DamageType::Force);

    scenario
        .probe("walker")
        .try_move_to([1.5, 0.0, 0.0])
        .unwrap();
    walk_until_stopped(&mut scenario);

    scenario.probe("walker").assert_hp(Operator::Equal(0));
    let position = scenario.position("walker");
    assert!(
        position.x > 4.0,
        "Should've stopped at the edge: {position}"
    );
}

/// It would have been in range if they hadn't been slowed down on the way
#[test]
fn attack_is_not_spent_when_the_zone_stops_them_short() {
    let mut scenario = encounter_with_walker([10.0, 0.0, 0.0]);
    scenario
        .probe("walker")
        .act("action.melee_attack")
        .target_entity("cleric")
        .auto_update(false)
        .perform();
    assert!(is_moving(&scenario));
    assert!(walk_until_stopped(&mut scenario).is_some());

    scenario
        .probe("walker")
        .assert_resource("resource.action", Operator::Equal(1));
    let attacks = scenario
        .event_filter()
        .action_performed("action.melee_attack")
        .filter()
        .len();
    assert_eq!(attacks, 0);
}
