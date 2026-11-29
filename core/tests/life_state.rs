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

    // The first kill knocks them unconscious, and each hit after that is a failed
    // death save
    let mut fighter = scenario.probe("fighter");
    for _ in 0..4 {
        fighter.kill();
    }
    fighter.component(|life_state: &LifeState| assert_eq!(*life_state, LifeState::Dead));
    fighter.rest(RestKind::Long).assert_hp(Operator::Equal(0));
    // drop(fighter);

    scenario
        .event_filter()
        .life_state_changed("fighter", LifeState::Normal)
        .assert_event_count(0);
}
