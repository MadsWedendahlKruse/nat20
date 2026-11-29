use nat20_core::{
    components::{
        d20::{D20CheckKind, D20CheckOutcome},
        damage::{AttackSource, DamageType},
        health::life_state::LifeState,
        items::equipment::weapon::WeaponKind,
        level::ChallengeRating,
        saving_throw::SavingThrowKind,
    },
    engine::event::EventKindTag,
    test_utils::scenario::{Operator, Scenario},
};

fn scenario_with_goblin(goblin_faction: Option<&str>) -> Scenario {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .level(1)
        .position([0.0, 0.0, 0.0], true)
        .spawn();
    let goblin = scenario
        .spawn_monster("goblin", "monster.goblin_warrior")
        .position([1.0, 0.0, 0.0], true);
    match goblin_faction {
        Some(faction) => goblin.faction(faction).spawn(),
        None => goblin.spawn(),
    }
    scenario
}

/// Brings the goblin down to 1 HP so a single hit kills it
fn kill_goblin(scenario: &mut Scenario) {
    let hp = scenario.probe("goblin").hp();
    scenario
        .probe("goblin")
        .damage(hp - 1, DamageType::default());
    scenario
        .probe("fighter")
        .d20_force_outcome(
            D20CheckKind::AttackRoll(AttackSource::Weapon(WeaponKind::Melee)),
            D20CheckOutcome::Success,
        )
        .act("action.melee_attack")
        .target_entity("goblin")
        .perform();
    assert!(!scenario.probe("goblin").is_alive());
}

#[test]
fn defeating_a_hostile_creature_awards_its_experience() {
    let mut scenario = scenario_with_goblin(None);

    kill_goblin(&mut scenario);

    scenario
        .probe("fighter")
        .assert_experience(Operator::Equal(ChallengeRating::Quarter.experience()));
    scenario
        .event_filter()
        .actor("fighter")
        .parent(EventKindTag::LifeStateChanged)
        .assert_event_count(1);
}

// TODO: This will fail if the (default) XP distribution rules are changed. Maybe
// we should add some way to override the rules?
#[test]
fn every_party_member_gets_the_full_experience() {
    let mut scenario = scenario_with_goblin(None);
    scenario
        .spawn_hero("wizard", "hero.wizard")
        .level(1)
        .position([20.0, 0.0, 0.0], true)
        .spawn();

    kill_goblin(&mut scenario);

    for hero in ["fighter", "wizard"] {
        scenario
            .probe(hero)
            .assert_experience(Operator::Equal(ChallengeRating::Quarter.experience()));
    }
}

#[test]
fn a_revived_creature_only_awards_experience_once() {
    let mut scenario = scenario_with_goblin(None);

    kill_goblin(&mut scenario);
    scenario.probe("goblin").revive();
    scenario.probe("fighter").end_turn();
    kill_goblin(&mut scenario);

    scenario
        .event_filter()
        .life_state_changed("goblin", LifeState::Dead)
        .assert_event_count(2);
    scenario
        .probe("fighter")
        .assert_experience(Operator::Equal(ChallengeRating::Quarter.experience()));
}

#[test]
fn awarded_experience_is_remembered_across_a_save() {
    let mut scenario = scenario_with_goblin(None);

    kill_goblin(&mut scenario);
    scenario.save().unwrap();
    scenario.load(true).unwrap();
    scenario.probe("goblin").revive();
    scenario.probe("fighter").end_turn();
    kill_goblin(&mut scenario);

    scenario
        .probe("fighter")
        .assert_experience(Operator::Equal(ChallengeRating::Quarter.experience()));
}

#[test]
fn defeating_an_ally_awards_no_experience() {
    let mut scenario = scenario_with_goblin(Some("faction.players"));

    kill_goblin(&mut scenario);

    scenario
        .probe("fighter")
        .assert_experience(Operator::Equal(0));
}

#[test]
fn a_hero_dying_awards_no_experience() {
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
    scenario.probe("wizard").end_turn();
    scenario.probe("wizard").end_turn();
    assert!(!scenario.probe("fighter").is_alive());

    for hero in ["fighter", "wizard"] {
        scenario.probe(hero).assert_experience(Operator::Equal(0));
    }
}
