use std::time::Duration;

use nat20_core::{
    components::{
        ability::Ability,
        activity::ActivityError,
        d20::{D20CheckDC, D20CheckKind, D20CheckOutcome, RollMode},
        damage::AttackSource,
        modifier::{ModifierMap, ModifierSource},
        saving_throw::SavingThrowKind,
        time::{EntityClock, TURN_DURATION, TurnBoundary},
    },
    engine::event::{
        CallbackResult, EventCallback, EventFilter, EventKind, EventListener, ListenerSource,
    },
    persistence::engine::can_save,
    systems::{self, combat::EndTurnError, helpers::get_component, movement::MovementError},
    test_utils::{
        players::HOST,
        scenario::{Operator, Scenario},
    },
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
        .owner(Some(HOST))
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

/// Stands in for content, since none can open a reaction window at the end of a turn yet
fn roll_at_turn_end(scenario: &mut Scenario, handle: &str, dc: D20CheckDC) {
    let entity = scenario.entity(handle);
    scenario
        .engine_state
        .event_dispatcher
        .register_listener(EventListener::new(
            EventFilter::new(move |event| {
                matches!(&event.kind, EventKind::TurnBoundary {
                    entity: turn_entity,
                    boundary: TurnBoundary::End,
                } if turn_entity.id() == entity)
            }),
            EventCallback::new(move |engine_state, _, _| {
                CallbackResult::Event(systems::d20::check(engine_state, entity, &dc))
            }),
            ListenerSource::Other,
            false,
        ));
}

/// The fighter has ended its turn, but failed a save at the end of it, which it can
/// react to with Indomitable
fn fighter_failing_a_save_at_turn_end() -> Scenario {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .level(9)
        .position([0.0, 0.0, 0.0], true)
        .spawn();
    scenario
        .spawn_hero("wizard", "hero.wizard")
        .level(1)
        .position([5.0, 0.0, 0.0], true)
        .spawn();
    scenario
        .encounter()
        .initiative_order(vec!["fighter", "wizard"])
        .build();

    let saving_throw = SavingThrowKind::Ability(Ability::Wisdom);
    roll_at_turn_end(
        &mut scenario,
        "fighter",
        D20CheckDC::SavingThrow {
            saving_throw,
            dc: ModifierMap::from(ModifierSource::Base, 99).evaluate(),
        },
    );
    scenario
        .probe("fighter")
        .d20_force_outcome(
            D20CheckKind::SavingThrow(saving_throw),
            D20CheckOutcome::Failure,
        )
        .end_turn();
    scenario
}

fn time(scenario: &Scenario, handle: &str, boundary: TurnBoundary) -> Duration {
    get_component::<EntityClock>(&scenario.engine_state.world, scenario.entity(handle))
        .time(boundary)
}

#[rstest]
#[case::reacts(true)]
#[case::declines(false)]
fn next_turn_waits_for_reactions_at_the_end_of_a_turn(#[case] reacts: bool) {
    let mut scenario = fighter_failing_a_save_at_turn_end();

    let fighter_end = time(&scenario, "fighter", TurnBoundary::End);
    let wizard_start = time(&scenario, "wizard", TurnBoundary::Start);

    // The turn is over for the fighter, but it isn't the wizard's yet
    assert!(matches!(
        scenario.probe("fighter").try_end_turn(),
        Err(EndTurnError::PendingEvents { .. })
    ));
    assert!(matches!(
        scenario.probe("wizard").try_end_turn(),
        Err(EndTurnError::NotCurrentEntity { .. })
    ));
    assert!(matches!(
        scenario.probe("fighter").try_move_to([1.0, 0.0, 0.0]),
        Err(ActivityError::MovementError(MovementError::TurnEnding))
    ));
    assert!(can_save(&scenario.engine_state).is_err());

    let reaction = scenario.react("fighter");
    if reacts {
        reaction.option_id("action.fighter.indomitable").perform();
    } else {
        reaction.option_none().perform();
    }

    scenario.probe("fighter").assert_resource(
        "resource.fighter.indomitable",
        Operator::Equal(if reacts { 0 } else { 1 }),
    );
    // The fighter's turn didn't end a second time, and the wizard's has started
    assert_eq!(time(&scenario, "fighter", TurnBoundary::End), fighter_end);
    assert_eq!(
        time(&scenario, "wizard", TurnBoundary::Start),
        wizard_start + TURN_DURATION
    );
    assert!(can_save(&scenario.engine_state).is_ok());

    scenario.probe("wizard").end_turn();
}

#[test]
fn despawning_whoever_the_next_turn_waits_for_starts_it() {
    let mut scenario = fighter_failing_a_save_at_turn_end();

    scenario.despawn("fighter");

    scenario.probe("wizard").end_turn();
}
