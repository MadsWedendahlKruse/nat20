use nat20_core::{
    components::{
        d20::{D20CheckKind, D20CheckOutcome},
        damage::{AttackSource, DamageType},
        health::life_state::LifeState,
        items::equipment::weapon::WeaponKind,
        saving_throw::SavingThrowKind,
    },
    engine::event::EventKindTag,
    systems::time::RestKind,
    test_utils::scenario::{Operator, Scenario},
};

#[test]
fn killing_blow_announces_death_under_the_action_result() {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .level(1)
        .position([0.0, 0.0, 0.0], true)
        .spawn();
    scenario
        .spawn_monster("goblin", "monster.goblin_warrior")
        .position([1.0, 0.0, 0.0], true)
        .spawn();

    // Leave goblin with 1 HP
    scenario.probe("goblin").damage(9, DamageType::default());
    scenario
        .probe("fighter")
        .d20_force_outcome(
            D20CheckKind::AttackRoll(AttackSource::Weapon(WeaponKind::Melee)),
            D20CheckOutcome::Success,
        )
        .act("action.melee_attack")
        .target_entity("goblin")
        .perform();

    scenario
        .event_filter()
        .life_state_changed("goblin", LifeState::Dead)
        .parent(EventKindTag::ActionResult)
        .assert_event_count(1);
}

#[test]
fn failed_death_saves_announce_death_under_the_save() {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .level(1)
        .spawn();
    scenario
        .spawn_hero("wizard", "hero.wizard")
        .level(1)
        .spawn();
    scenario
        .encounter()
        .initiative_order(vec!["fighter", "wizard"])
        .build();

    scenario
        .probe("fighter")
        .d20_force_outcome(
            D20CheckKind::SavingThrow(SavingThrowKind::Death),
            D20CheckOutcome::CriticalFailure,
        )
        .kill()
        .end_turn();

    // Each critical failure counts twice, so the second save is the last. The
    // unconscious fighter's turn is skipped after each save
    scenario.probe("wizard").end_turn();
    scenario.probe("wizard").end_turn();

    scenario
        .event_filter()
        .life_state_changed("fighter", LifeState::Dead)
        .parent(EventKindTag::D20CheckResolved)
        .assert_event_count(1);
}

#[test]
fn rolling_a_20_on_a_death_save_wakes_the_creature_up_for_its_turn() {
    let mut scenario = Scenario::new();
    for (handle, hero) in [("fighter", "hero.fighter"), ("wizard", "hero.wizard")] {
        scenario.spawn_hero(handle, hero).level(1).spawn();
    }
    scenario
        .encounter()
        .initiative_order(vec!["fighter", "wizard"])
        .build();

    scenario
        .probe("fighter")
        .d20_force_outcome(
            D20CheckKind::SavingThrow(SavingThrowKind::Death),
            D20CheckOutcome::CriticalSuccess,
        )
        .kill()
        .end_turn();
    scenario.probe("wizard").end_turn();

    // `end_turn` panics if it isn't their turn
    scenario
        .probe("fighter")
        .assert_life_state(LifeState::Normal)
        .assert_hp(Operator::Equal(1))
        .end_turn();
    scenario
        .event_filter()
        .life_state_changed("fighter", LifeState::Normal)
        .parent(EventKindTag::D20CheckResolved)
        .assert_event_count(1);
}

#[test]
fn rest_healing_announces_waking_up_under_the_rest() {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .level(1)
        .spawn();

    scenario.probe("fighter").kill().rest(RestKind::Long);

    scenario
        .event_filter()
        .life_state_changed("fighter", LifeState::Normal)
        .parent(EventKindTag::RestFinished)
        .assert_event_count(1);
}

#[test]
fn resting_does_not_revive_the_dead() {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .level(1)
        .spawn();

    scenario
        .probe("fighter")
        .kill_outright()
        .rest(RestKind::Long)
        .assert_hp(Operator::Equal(0));

    scenario
        .event_filter()
        .life_state_changed("fighter", LifeState::Normal)
        .assert_event_count(0);
}

fn scenario_with_cleric() -> Scenario {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("cleric", "hero.cleric")
        .level(5)
        .position([0.0, 0.0, 0.0], true)
        .spawn();
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .level(1)
        .position([1.0, 0.0, 0.0], true)
        .spawn();
    scenario
}

#[test]
fn a_revived_creature_gets_its_next_turn() {
    let mut scenario = scenario_with_cleric();
    scenario
        .encounter()
        .initiative_order(vec!["cleric", "fighter"])
        .build();
    scenario.probe("fighter").kill_outright();

    // The dead don't get a turn
    scenario.probe("cleric").end_turn();
    scenario
        .probe("cleric")
        .act("action.revivify")
        .target_entity("fighter")
        .perform();

    scenario
        .probe("fighter")
        .assert_life_state(LifeState::Normal)
        .assert_hp(Operator::Equal(1));
    scenario
        .event_filter()
        .life_state_changed("fighter", LifeState::Normal)
        .parent(EventKindTag::ActionResult)
        .assert_event_count(1);

    // Panics if it isn't their turn
    scenario.probe("cleric").end_turn();
    scenario.probe("fighter").end_turn();
}

#[test]
fn only_the_dead_can_be_revived() {
    let mut scenario = scenario_with_cleric();
    let fighter = scenario.target("fighter");
    let usable = |scenario: &mut Scenario| {
        scenario
            .probe("cleric")
            .usable_on("action.revivify", fighter.clone())
            .is_ok()
    };

    assert!(!usable(&mut scenario));
    scenario.probe("fighter").kill();
    assert!(!usable(&mut scenario));
    scenario.probe("fighter").kill_outright();
    assert!(usable(&mut scenario));
}
