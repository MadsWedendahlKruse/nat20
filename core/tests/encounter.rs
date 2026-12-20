use nat20_core::{
    components::{
        ability::Ability,
        d20::{D20CheckKind, D20CheckOutcome, RollMode},
        damage::AttackSource,
        saving_throw::SavingThrowKind,
    },
    engine::command::PlayerId,
    test_utils::scenario::Scenario,
};
use rstest::rstest;

#[rstest]
// Removing whoever has the turn hands it to the next in the order
#[case("first", vec!["second", "third", "second"])]
#[case("second", vec!["first", "third", "first"])]
#[case("third", vec!["first", "second", "first"])]
fn despawned_participant_is_removed_from_the_turn_order(
    #[case] despawned: &str,
    #[case] turn_order: Vec<&str>,
) {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("first", "hero.fighter")
        .level(1)
        .spawn();
    scenario
        .spawn_hero("second", "hero.wizard")
        .level(1)
        .spawn();
    scenario
        .spawn_hero("third", "hero.warlock")
        .level(1)
        .spawn();

    scenario
        .encounter()
        .initiative_order(vec!["first", "second", "third"])
        .build();

    scenario.despawn(despawned);

    // Ending a turn panics unless it's that creature's turn
    for handle in turn_order {
        scenario.probe(handle).end_turn();
    }
}

/// Ray of Frost lasts until the start of the caster's next turn. With the caster gone,
/// it ends when the caster's turn would have started: right before the fighter's
#[rstest]
#[case::during_casters_turn(0)]
#[case::after_casters_turn(1)]
fn effect_timed_by_departed_participant_counts_on_follower(#[case] turns_before_despawn: usize) {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("wizard", "hero.wizard")
        .level(4)
        .spawn();
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .level(1)
        .position([0.0, 0.0, 3.0], true)
        .spawn();
    scenario
        .spawn_monster("goblin", "monster.goblin_warrior")
        // Goblin is player controlled to avoid the AI automatically skipping
        // its own turn, which will interfere with the test scenario
        .owner(Some(PlayerId::HOST))
        .position([3.0, 0.0, 0.0], true)
        .spawn();
    scenario
        .encounter()
        .initiative_order(vec!["wizard", "fighter", "goblin"])
        .build();

    scenario
        .probe("wizard")
        .d20_force_outcome(
            D20CheckKind::AttackRoll(AttackSource::Spell),
            D20CheckOutcome::Success,
        )
        .act("action.ray_of_frost")
        .target_entity("goblin")
        .perform();
    scenario
        .probe("goblin")
        .assert_effect("effect.spell.ray_of_frost");

    let turns = ["wizard", "fighter", "goblin"];
    for &handle in &turns[..turns_before_despawn] {
        scenario.probe(handle).end_turn();
    }
    scenario.despawn("wizard");

    scenario
        .probe("goblin")
        .assert_effect("effect.spell.ray_of_frost");
    scenario.probe("fighter").end_turn();
    scenario
        .probe("goblin")
        .assert_effect("effect.spell.ray_of_frost");
    scenario.probe("goblin").end_turn();
    scenario
        .probe("goblin")
        .assert_no_effect("effect.spell.ray_of_frost");
}

#[test]
fn turn_boundary_events_belong_to_the_encounter() {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("warlock", "hero.warlock")
        .level(4)
        .spawn();
    scenario
        .spawn_hero("barbarian", "hero.barbarian")
        .level(3)
        .position([3.0, 0.0, 0.0], false)
        .spawn();

    scenario
        .encounter()
        .initiative_order(vec!["warlock", "barbarian"])
        .build();

    scenario.probe("barbarian").d20_force_outcome(
        D20CheckKind::SavingThrow(SavingThrowKind::Ability(Ability::Wisdom)),
        D20CheckOutcome::Failure,
    );

    scenario
        .act("warlock", "action.hold_person")
        .target_entity("barbarian")
        .perform();

    scenario
        .probe("barbarian")
        .assert_effect("effect.spell.hold_person");
    scenario
        .event_filter()
        .in_encounter()
        .actor("barbarian")
        .d20_roll_mode(
            D20CheckKind::SavingThrow(SavingThrowKind::Ability(Ability::Wisdom)),
            RollMode::Normal,
        )
        .assert_event_count(1);

    // The barbarian is Paralyzed, so their turn is skipped, and Hold Person's
    // save is repeated at the end of it
    scenario.probe("warlock").end_turn();

    scenario
        .probe("barbarian")
        .assert_effect("effect.spell.hold_person");
    scenario
        .event_filter()
        .in_encounter()
        .actor("barbarian")
        .d20_roll_mode(
            D20CheckKind::SavingThrow(SavingThrowKind::Ability(Ability::Wisdom)),
            RollMode::Normal,
        )
        .assert_event_count(2);
}
