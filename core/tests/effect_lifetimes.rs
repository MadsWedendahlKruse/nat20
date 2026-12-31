use std::time::Duration;

use nat20_core::{
    components::{
        ability::Ability,
        actions::action::ActionMap,
        d20::{D20CheckKind, D20CheckOutcome},
        damage::{AttackSource, DamageType},
        health::hit_points::HitPoints,
        id::{ActionId, EffectId},
        modifier::Modifiable,
        saving_throw::SavingThrowKind,
        skill::{Skill, SkillSet},
        time::{EntityClock, TimeDuration, TurnBoundary},
    },
    persistence::{engine::SaveFileTarget, registry::LoadPolicy},
    systems,
    test_utils::{
        players::HOST,
        scenario::{Operator, Scenario},
    },
};
use rstest::rstest;

const RAY_OF_FROST: &str = "effect.spell.ray_of_frost";
const DASH: &str = "effect.dash";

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
            systems::helpers::get_component::<EntityClock>(
                &scenario.engine_state.world,
                scenario.entity(handle),
            )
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
    systems::effects::extend_effect_duration(
        &mut scenario.engine_state,
        goblin,
        &EffectId::from(RAY_OF_FROST),
        &TimeDuration::from_turns(1),
    );
    wait_longer_than_a_turn(&mut scenario);
    scenario.probe("goblin").assert_effect(RAY_OF_FROST);
}

/// Both the Speed of 0 and the disabled action come from child effects
#[test]
fn held_until_the_last_of_two_hold_persons_ends() {
    const HOLD_PERSON: &str = "effect.spell.hold_person";

    let mut scenario = Scenario::new();
    scenario.spawn_hero("target", "hero.fighter").spawn();
    let speed = scenario.probe("target").movement_speed();
    scenario.probe("target").d20_force_outcome(
        D20CheckKind::SavingThrow(SavingThrowKind::Ability(Ability::Wisdom)),
        D20CheckOutcome::Failure,
    );
    for (handle, x) in [("first", 2.0), ("second", -2.0)] {
        scenario
            .spawn_hero(handle, "hero.warlock")
            .level(5)
            .position([x, 0.0, 0.0], true)
            .spawn();
        scenario
            .act(handle, "action.hold_person")
            .target_entity("target")
            .perform();
    }
    scenario
        .probe("target")
        .assert_effect_instances(HOLD_PERSON, 2);

    let first = scenario.entity("first");
    systems::spells::break_concentration(&mut scenario.engine_state, first);
    scenario
        .probe("target")
        .assert_effect_instances(HOLD_PERSON, 1)
        .assert_movement_speed(Operator::Equal(speed * 0.0))
        .assert_action_unavailable("action.dash");

    let second = scenario.entity("second");
    systems::spells::break_concentration(&mut scenario.engine_state, second);
    scenario
        .probe("target")
        .assert_no_effect(HOLD_PERSON)
        .assert_movement_speed(Operator::Equal(speed))
        .assert_action_available("action.dash");
}

#[test]
fn granted_actions_stay_until_the_last_of_the_same_effect_ends() {
    const RECKLESS_ATTACK: &str = "effect.barbarian.reckless_attack";
    const ACTION: &str = "action.barbarian.reckless_attack";

    let mut scenario = Scenario::new();
    scenario.spawn_hero("fighter", "hero.fighter").spawn();
    scenario
        .probe("fighter")
        .apply_effect(RECKLESS_ATTACK)
        .apply_effect(RECKLESS_ATTACK)
        .assert_effect_instances(RECKLESS_ATTACK, 2)
        .assert_has_action(ACTION);

    let fighter = scenario.entity("fighter");
    let action_id = ActionId::from(ACTION);
    assert_eq!(
        systems::helpers::get_component::<ActionMap>(&scenario.engine_state.world, fighter)
            [&action_id]
            .len(),
        systems::actions::get_action(&action_id)
            .unwrap()
            .contexts
            .len()
    );

    let instances: Vec<_> = systems::effects::effects(&scenario.engine_state.world, fighter)
        .iter()
        .filter(|(_, effect)| effect.effect_id == EffectId::from(RECKLESS_ATTACK))
        .map(|(id, _)| *id)
        .collect();

    systems::effects::remove_effect(&mut scenario.engine_state, fighter, &instances[0]);
    scenario.probe("fighter").assert_has_action(ACTION);
    systems::effects::remove_effect(&mut scenario.engine_state, fighter, &instances[1]);
    scenario.probe("fighter").assert_no_action(ACTION);
}

#[test]
fn flat_bonuses_of_the_same_effect_do_not_add_up() {
    const STEALTH_BONUS: &str = "effect.item.armor_of_sneaking";

    let mut scenario = Scenario::new();
    scenario.spawn_hero("fighter", "hero.fighter").spawn();
    let fighter = scenario.entity("fighter");
    let bonuses = |scenario: &Scenario| {
        systems::helpers::get_component::<SkillSet>(&scenario.engine_state.world, fighter)
            .get(&Skill::Stealth)
            .modifiers()
            .clone()
    };

    let without = bonuses(&scenario);
    scenario.probe("fighter").apply_effect(STEALTH_BONUS);
    let with_one = bonuses(&scenario);
    assert_ne!(without, with_one);
    scenario.probe("fighter").apply_effect(STEALTH_BONUS);
    assert_eq!(bonuses(&scenario), with_one);
}

/// Each instance only takes away its own, also after they've been saved
#[rstest]
fn modifiers_of_a_stacking_effect_add_up(#[values(false, true)] after_loading: bool) {
    let mut scenario = Scenario::new();
    scenario.spawn_hero("fighter", "hero.fighter").spawn();
    let fighter = scenario.entity("fighter");
    let speed = scenario.probe("fighter").movement_speed();

    for dashes in 1..=2 {
        scenario.probe("fighter").apply_effect(DASH);
        assert_eq!(
            scenario.probe("fighter").total_movement(),
            speed * (1.0 + dashes as f32)
        );
    }

    if after_loading {
        let save = scenario.save_to_target(SaveFileTarget::String).unwrap();
        scenario
            .load_from_source(save, LoadPolicy::Strict, false)
            .unwrap();
    }

    for dashes in [1, 0] {
        let instance_id = systems::effects::effects(&scenario.engine_state.world, fighter)
            .effects
            .values()
            .find(|instance| instance.effect_id == DASH.into())
            .unwrap()
            .instance_id;
        systems::effects::remove_effect(&mut scenario.engine_state, fighter, &instance_id);
        assert_eq!(
            scenario.probe("fighter").total_movement(),
            speed * (1.0 + dashes as f32)
        );
    }
}

#[test]
fn casting_false_life_again_gives_new_temporary_hit_points() {
    let mut scenario = Scenario::new();
    spawn_wizard(&mut scenario);
    let wizard = scenario.entity("wizard");
    let temp_hp = |scenario: &Scenario| {
        systems::helpers::get_component::<HitPoints>(&scenario.engine_state.world, wizard)
            .temp()
            .map_or(0, |temp| temp.amount())
    };

    let cast = |scenario: &mut Scenario| {
        scenario
            .probe("wizard")
            .act("action.false_life")
            .context_spell_level(1)
            .perform();
    };

    cast(&mut scenario);
    // The effect ends with the last of them
    let all_but_one = temp_hp(&scenario) - 1;
    scenario
        .probe("wizard")
        .damage(all_but_one, DamageType::Force);
    assert_eq!(temp_hp(&scenario), 1);

    wait_longer_than_a_turn(&mut scenario);
    cast(&mut scenario);
    assert!(temp_hp(&scenario) > 1);
    scenario
        .probe("wizard")
        .assert_effect_instances("effect.spell.false_life", 1);
}
