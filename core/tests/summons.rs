//! There's no summoning spell yet, so these run the payload as if it was part of an
//! existing one

use hecs::Entity;
use nat20_core::{
    components::{
        ability::Ability,
        actions::{
            action::ActionPhaseSpec,
            execution::{ActionExecutor, Executing, PhaseState},
            targeting::TargetInstance,
        },
        d20::{D20CheckKind, D20CheckOutcome},
        damage::{AttackSource, DamageType},
        faction::FactionSet,
        id::ActionId,
        items::equipment::weapon::WeaponKind,
        level::CharacterLevels,
        saving_throw::SavingThrowKind,
        skill::SkillSet,
    },
    engine::{action_prompt::ActionData, command::PlayerId, event::EventKind},
    entities::common::spawn_bundle,
    persistence::{
        engine::{EngineLoadBlocker, SaveFileSource, SaveFileTarget},
        registry::{LoadPolicy, RegistryLoadBlocker},
    },
    registry::serialize::action::ActionPhaseDefinition,
    replication::Replicator,
    systems,
    test_utils::{
        fixtures,
        players::HOST,
        replication::assert_replica_matches,
        scenario::{Operator, Scenario},
    },
};
use parry3d::na::Point3;
use rstest::rstest;
use serde_json::json;

const CONCENTRATION: &str = "action.spirit_guardians";
const NO_CONCENTRATION: &str = "action.sacred_flame";
const POSITION: [f32; 3] = [0.0, 0.0, 3.0];

fn scenario() -> Scenario {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("cleric", "hero.cleric")
        .level(5)
        .position([0.0, 0.0, 0.0], true)
        .spawn();
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .level(5)
        .position([3.0, 0.0, 0.0], true)
        .spawn();
    scenario
}

/// The cleric summons a goblin for a minute, which gets the handle "summon"
fn summon(scenario: &mut Scenario, action: &str) -> Entity {
    let action_id = ActionId::from(action);
    let cleric = scenario.entity_identifier("cleric");
    let (context, cost) = systems::actions::available_actions(&scenario.engine_state, cleric.id())
        [&action_id][0]
        .clone();
    let action_data = ActionData::new(
        cleric,
        action_id,
        context,
        cost,
        vec![TargetInstance::Point(Point3::from(POSITION))],
    );
    let phase: ActionPhaseSpec = serde_json::from_value::<ActionPhaseDefinition>(json!({
        "payload": {
            "components": [{ "summon": {
                "monster": "nat20_core::monster.goblin_warrior",
                "duration": { "turns": 10 }
            } }],
            "delivery": "immediate"
        }
    }))
    .unwrap()
    .into();
    let phases = PhaseState::from_specs(&action_data, &[&phase], |_, _| vec![cleric.id()]);

    let existing = creatures(scenario);
    let engine_state = &mut scenario.engine_state;
    let executor = spawn_bundle(engine_state, (ActionExecutor::default(),), None);
    systems::actions::start_execution(engine_state, executor, action_data, phases);
    systems::actions::run_execution(engine_state, executor);
    engine_state.despawn(executor).unwrap();

    let summoned: Vec<Entity> = creatures(scenario)
        .into_iter()
        .filter(|entity| !existing.contains(entity))
        .collect();
    assert_eq!(summoned.len(), 1);
    scenario.add_handle("summon".to_string(), summoned[0]);
    summoned[0]
}

fn creatures(scenario: &Scenario) -> Vec<Entity> {
    scenario
        .engine_state
        .world
        .query::<&SkillSet>()
        .iter()
        .map(|(entity, _)| entity)
        .collect()
}

fn is_gone(scenario: &Scenario, entity: Entity) -> bool {
    !scenario.engine_state.world.contains(entity)
}

fn end_concentration(scenario: &mut Scenario) {
    let cleric = scenario.entity("cleric");
    systems::spells::break_concentration(&mut scenario.engine_state, cleric);
}

#[track_caller]
fn save_and_load(scenario: &mut Scenario) {
    let save = scenario.save_to_target(SaveFileTarget::String).unwrap();
    scenario
        .load_from_source(save, LoadPolicy::Strict, false)
        .unwrap();
}

#[rstest]
#[case::player(Some(HOST), "faction.players")]
#[case::ai(None, "faction.goblins")]
fn summon_is_on_the_side_of_its_summoner(#[case] owner: Option<PlayerId>, #[case] faction: &str) {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("cleric", "hero.cleric")
        .level(5)
        .owner(owner)
        .faction(faction)
        .position([0.0, 0.0, 0.0], true)
        .spawn();
    let summon = summon(&mut scenario, NO_CONCENTRATION);

    let world = &scenario.engine_state.world;
    assert_eq!(systems::control::owner(world, summon), owner);
    let cleric = scenario.entity("cleric");
    let factions = |entity| systems::helpers::get_component_clone::<FactionSet>(world, entity);
    assert_eq!(factions(summon), factions(cleric));
    let position = scenario.position("summon");
    assert_eq!([position.x, position.z], [POSITION[0], POSITION[2]]);
    let max_hp = scenario.probe("summon").max_hp();
    scenario.probe("summon").assert_hp(Operator::Equal(max_hp));
}

#[test]
fn takes_its_turn_right_after_its_summoner() {
    let mut scenario = scenario();
    scenario
        .encounter()
        .initiative_order(vec!["cleric", "fighter"])
        .build();
    summon(&mut scenario, NO_CONCENTRATION);
    let order = ["cleric", "summon", "fighter"];
    scenario.assert_turn_order(&order, "cleric");

    for (current, next) in [
        ("cleric", "summon"),
        ("summon", "fighter"),
        ("fighter", "cleric"),
    ] {
        scenario.probe(current).end_turn();
        scenario.assert_turn_order(&order, next);
    }
}

/// E.g. as a reaction, or a spell with a longer casting time
#[test]
fn joining_does_not_change_whose_turn_it_is() {
    let mut scenario = scenario();
    scenario
        .encounter()
        .initiative_order(vec!["cleric", "fighter"])
        .build();
    scenario.probe("cleric").end_turn();
    summon(&mut scenario, NO_CONCENTRATION);
    let order = ["cleric", "summon", "fighter"];
    scenario.assert_turn_order(&order, "fighter");

    scenario.probe("fighter").end_turn();
    scenario.assert_turn_order(&order, "cleric");
}

#[test]
fn encounter_starts_with_a_summon() {
    let mut scenario = scenario();
    summon(&mut scenario, NO_CONCENTRATION);
    scenario
        .encounter()
        .initiative_order(vec!["cleric", "fighter"])
        .build();
    scenario.assert_turn_order(&["cleric", "summon", "fighter"], "cleric");
}

#[derive(Debug, Clone, Copy)]
enum End {
    Expired,
    Died,
    LostConcentration,
    SummonerLeft,
}

#[rstest]
fn summon_disappears(
    #[values(End::Expired, End::Died, End::LostConcentration, End::SummonerLeft)] end: End,
    #[values(false, true)] in_encounter: bool,
    #[values(false, true)] after_loading: bool,
) {
    let mut scenario = scenario();
    if in_encounter {
        scenario
            .encounter()
            .initiative_order(vec!["cleric", "fighter"])
            .build();
    }
    let summon = summon(&mut scenario, CONCENTRATION);
    if after_loading {
        save_and_load(&mut scenario);
    }
    scenario.update(0.0);
    scenario.probe("cleric").assert_concentration_on(summon);

    match end {
        End::Expired => {
            for round in 0..10 {
                assert!(!is_gone(&scenario, summon), "after {round} rounds");
                let handles: &[&str] = if in_encounter {
                    &["cleric", "summon", "fighter"]
                } else {
                    &["cleric"]
                };
                for handle in handles {
                    scenario.probe(*handle).end_turn();
                }
            }
        }
        End::Died => {
            scenario.probe("summon").kill();
        }
        End::LostConcentration => end_concentration(&mut scenario),
        End::SummonerLeft => scenario.despawn("cleric"),
    }
    scenario.update(0.0);

    assert!(is_gone(&scenario, summon));
    if !matches!(end, End::SummonerLeft) {
        scenario.probe("cleric").assert_no_concentration();
    }
    if in_encounter {
        let encounter = scenario.encounter_id.unwrap();
        let encounter = scenario.engine_state.encounter(&encounter).unwrap();
        assert!(
            encounter
                .initiative_order()
                .iter()
                .all(|(entity, _)| *entity != summon)
        );
    }
}

#[test]
fn turn_moves_on_when_the_summon_disappears() {
    let mut scenario = scenario();
    scenario
        .encounter()
        .initiative_order(vec!["cleric", "fighter"])
        .build();
    let summon = summon(&mut scenario, CONCENTRATION);
    scenario.probe("cleric").end_turn();
    end_concentration(&mut scenario);
    scenario.update(0.0);

    assert!(is_gone(&scenario, summon));
    scenario.assert_turn_order(&["cleric", "fighter"], "fighter");
}

/// Losing concentration on the summon can't remove it before it has been hit too
#[test]
fn summon_is_hit_by_what_breaks_concentration() {
    let mut scenario = scenario();
    scenario
        .spawn_hero("wizard", "hero.wizard")
        .level(5)
        .position([-12.0, 0.0, 0.0], true)
        .spawn();
    let summon = summon(&mut scenario, CONCENTRATION);
    scenario
        .probe("cleric")
        .d20_force_outcome(
            D20CheckKind::SavingThrow(SavingThrowKind::Ability(Ability::Dexterity)),
            D20CheckOutcome::Success,
        )
        .d20_force_outcome(
            D20CheckKind::SavingThrow(SavingThrowKind::Concentration),
            D20CheckOutcome::Failure,
        );

    scenario
        .act("wizard", "action.fireball")
        .target_point([0.0, 0.0, 1.5])
        .perform();

    scenario.probe("cleric").assert_no_concentration();
    assert!(is_gone(&scenario, summon));
    let hits = scenario
        .event_filter()
        .action_performed("action.fireball")
        .filter()
        .into_iter()
        .filter(|event| {
            matches!(&event.kind, EventKind::ActionResult { result, .. }
                if result.target.id() == summon)
        })
        .count();
    assert_eq!(hits, 1);
}

/// Otherwise the arrow would be left hanging in the air
#[test]
fn summon_finishes_its_attack_before_it_disappears() {
    let mut scenario = scenario();
    let summon = summon(&mut scenario, CONCENTRATION);
    scenario.probe("summon").d20_force_outcome(
        D20CheckKind::AttackRoll(AttackSource::Weapon(WeaponKind::Ranged)),
        D20CheckOutcome::Success,
    );
    scenario
        .act("summon", "action.ranged_attack")
        .target_entity("fighter")
        .auto_update(false)
        .perform();
    assert!(
        scenario
            .engine_state
            .world
            .get::<&Executing>(summon)
            .is_ok()
    );

    end_concentration(&mut scenario);
    scenario.update(0.0);
    assert!(!is_gone(&scenario, summon));

    for _ in 0..50 {
        scenario.update(0.1);
    }
    assert!(is_gone(&scenario, summon));
    let max_hp = scenario.probe("fighter").max_hp();
    scenario.probe("fighter").assert_hp(Operator::Less(max_hp));
    assert!(scenario.save_to_target(SaveFileTarget::String).is_ok());
}

#[rstest]
#[case::summoned(true, 0)]
#[case::not_summoned(false, 50)]
fn summons_award_no_experience(#[case] is_summoned: bool, #[case] expected: u32) {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("cleric", "hero.cleric")
        .level(5)
        .owner(None)
        .faction("faction.goblins")
        .position([0.0, 0.0, 0.0], true)
        .spawn();
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .position([0.0, 0.0, 1.5], true)
        .spawn();
    if is_summoned {
        summon(&mut scenario, NO_CONCENTRATION);
    } else {
        scenario
            .spawn_monster("summon", "monster.goblin_warrior")
            .position(POSITION, true)
            .spawn();
    }
    let hp = scenario.probe("summon").hp();
    scenario
        .probe("summon")
        .damage(hp - 1, DamageType::default());
    let before = experience(&scenario);

    scenario.probe("fighter").d20_force_outcome(
        D20CheckKind::AttackRoll(AttackSource::Weapon(WeaponKind::Melee)),
        D20CheckOutcome::Success,
    );
    scenario
        .act("fighter", "action.melee_attack")
        .target_entity("summon")
        .perform();
    assert_eq!(experience(&scenario) - before, expected);
}

fn experience(scenario: &Scenario) -> u32 {
    systems::helpers::get_component::<CharacterLevels>(
        &scenario.engine_state.world,
        scenario.entity("fighter"),
    )
    .experience()
}

#[test]
fn summons_are_replicated() {
    let mut scenario = scenario();
    scenario
        .encounter()
        .initiative_order(vec!["cleric", "fighter"])
        .build();
    let mut replica = fixtures::engine::engine_state();
    let mut replicator = Replicator::default();
    let mut assert_replicated = |scenario: &Scenario| {
        replicator
            .changes(&scenario.engine_state)
            .apply(&mut replica);
        assert_replica_matches(&replica, &scenario.engine_state);
    };

    assert_replicated(&scenario);
    summon(&mut scenario, CONCENTRATION);
    assert_replicated(&scenario);
    end_concentration(&mut scenario);
    scenario.update(0.0);
    assert_replicated(&scenario);
}

/// The event log says which monster was summoned, but the summon doesn't need it
#[test]
fn save_can_mention_a_monster_that_no_longer_exists() {
    let mut scenario = scenario();
    let summon = summon(&mut scenario, CONCENTRATION);
    let SaveFileSource::String(save) = scenario.save_to_target(SaveFileTarget::String).unwrap()
    else {
        panic!("Expected a string");
    };
    let save = save.replace("monster.goblin_warrior", "monster.goblin_worrier");

    let result = scenario.load_from_source(
        SaveFileSource::String(save.clone()),
        LoadPolicy::Strict,
        false,
    );
    assert!(matches!(
        result,
        Err(EngineLoadBlocker::Registry(
            RegistryLoadBlocker::MissingDroppableReferences { .. }
        ))
    ));
    scenario
        .load_from_source(
            SaveFileSource::String(save),
            LoadPolicy::DropDroppable,
            false,
        )
        .unwrap();
    assert!(!is_gone(&scenario, summon));
}
