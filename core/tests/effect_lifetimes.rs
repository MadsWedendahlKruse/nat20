use std::time::Duration;

use nat20_core::{
    components::{
        d20::{D20CheckKind, D20CheckOutcome},
        damage::AttackSource,
        id::EffectId,
        time::{EntityClock, TimeDuration, TurnBoundary},
    },
    systems::{effects::extend_effect_duration, helpers::get_component},
    test_utils::{players::HOST, scenario::Scenario},
};

const RAY_OF_FROST: &str = "effect.spell.ray_of_frost";

fn spawn_wizard(scenario: &mut Scenario) {
    scenario
        .spawn_hero("wizard", "hero.wizard")
        .level(4)
        .spawn();
}

fn spawn_goblin(scenario: &mut Scenario) {
    scenario
        .spawn_monster("goblin", "monster.goblin_warrior")
        .owner(Some(HOST))
        .position([3.0, 0.0, 0.0], true)
        .spawn();
}

/// Lasts until the start of the wizard's next turn
fn cast_ray_of_frost(scenario: &mut Scenario) {
    scenario
        .probe("wizard")
        .d20_force_outcome(
            D20CheckKind::AttackRoll(AttackSource::Spell),
            D20CheckOutcome::Success,
        )
        .act("action.ray_of_frost")
        .target_entity("goblin")
        .perform();
    scenario.probe("goblin").assert_effect(RAY_OF_FROST);
}

fn wait_longer_than_a_turn(scenario: &mut Scenario) {
    for _ in 0..14 {
        scenario.update(0.5);
    }
}

#[test]
fn a_round_takes_one_turn_for_every_participant() {
    let mut scenario = Scenario::new();
    let handles = ["first", "second", "third"];
    for handle in handles {
        scenario.spawn_hero(handle, "hero.fighter").level(1).spawn();
    }
    scenario
        .encounter()
        .initiative_order(handles.to_vec())
        .build();

    let times = |scenario: &Scenario, boundary| {
        handles.map(|handle| {
            get_component::<EntityClock>(&scenario.engine_state.world, scenario.entity(handle))
                .time(boundary)
        })
    };
    for boundary in [TurnBoundary::Start, TurnBoundary::End] {
        let before = times(&scenario, boundary);
        for handle in handles {
            scenario.probe(handle).end_turn();
        }
        assert_eq!(
            times(&scenario, boundary),
            before.map(|time| time + Duration::from_secs(6))
        );
    }
}

#[test]
fn lifetime_follows_an_applier_in_combat() {
    let mut scenario = Scenario::new();
    spawn_wizard(&mut scenario);
    scenario
        .encounter()
        .initiative_order(vec!["wizard"])
        .build();
    // Too late to be part of the encounter
    spawn_goblin(&mut scenario);
    cast_ray_of_frost(&mut scenario);

    wait_longer_than_a_turn(&mut scenario);
    scenario.probe("goblin").assert_effect(RAY_OF_FROST);

    scenario.probe("wizard").end_turn();
    scenario.probe("goblin").assert_no_effect(RAY_OF_FROST);
}

#[test]
fn lifetime_follows_an_applier_out_of_combat() {
    let mut scenario = Scenario::new();
    spawn_goblin(&mut scenario);
    scenario
        .encounter()
        .initiative_order(vec!["goblin"])
        .build();
    spawn_wizard(&mut scenario);
    cast_ray_of_frost(&mut scenario);

    scenario.probe("goblin").end_turn();
    scenario.probe("goblin").assert_effect(RAY_OF_FROST);

    wait_longer_than_a_turn(&mut scenario);
    scenario.probe("goblin").assert_no_effect(RAY_OF_FROST);
}

#[test]
fn lifetime_keeps_going_without_its_applier() {
    let mut scenario = Scenario::new();
    spawn_wizard(&mut scenario);
    spawn_goblin(&mut scenario);
    // So the clocks aren't the same
    scenario.probe("goblin").end_turn().end_turn();
    cast_ray_of_frost(&mut scenario);

    scenario.despawn("wizard");
    scenario.update(0.0);
    scenario.probe("goblin").assert_effect(RAY_OF_FROST);

    wait_longer_than_a_turn(&mut scenario);
    scenario.probe("goblin").assert_no_effect(RAY_OF_FROST);
}

#[test]
fn extending_a_permanent_effect_does_nothing() {
    let mut scenario = Scenario::new();
    spawn_goblin(&mut scenario);
    scenario.probe("goblin").apply_effect(RAY_OF_FROST);

    let goblin = scenario.entity("goblin");
    extend_effect_duration(
        &mut scenario.engine_state,
        goblin,
        &EffectId::from(RAY_OF_FROST),
        &TimeDuration::from_turns(1),
    );
    wait_longer_than_a_turn(&mut scenario);
    scenario.probe("goblin").assert_effect(RAY_OF_FROST);
}
