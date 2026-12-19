use hecs::World;
use nat20_core::{
    components::{
        ai::ControlledBy,
        d20::{D20CheckKind, D20CheckOutcome},
        damage::AttackSource,
        id::{ItemId, Name},
        items::{equipment::weapon::WeaponKind, inventory::InventoryItemIdentifier},
    },
    engine::{action_prompt::ActionPromptKind, command::PlayerId, engine_state::EngineState},
    entities::projectile::ProjectileData,
    persistence::{engine::can_save, world::SavedComponentKey},
    replication::{Changes, Replicator, Snapshot},
    systems,
    test_utils::{fixtures, scenario::Scenario},
};
use rstest::rstest;
use serde::Serialize;
use serde_json::{Value, json};

/// A replica that gets its changes the way a client would
struct Replica {
    replicator: Replicator,
    engine_state: EngineState,
}

impl Replica {
    fn new() -> Self {
        Self {
            replicator: Replicator::default(),
            engine_state: fixtures::engine::engine_state(),
        }
    }

    /// Returns what was sent
    fn sync(&mut self, scenario: &Scenario) -> Changes {
        let changes = self.replicator.changes(&scenario.engine_state);
        self.apply(&changes);
        changes
    }

    fn apply(&mut self, changes: &Changes) {
        let json = serde_json::to_string(changes).unwrap();
        let received: Changes = serde_json::from_str(&json).unwrap();
        received.apply(&mut self.engine_state);
    }

    /// A second replica that starts from a snapshot. It has no replicator of its own,
    /// so it has to be given the changes of this one.
    fn join(&mut self, scenario: &Scenario) -> Replica {
        let (changes, snapshot) = self.replicator.changes_and_snapshot(&scenario.engine_state);
        self.apply(&changes);
        let json = serde_json::to_string(&snapshot).unwrap();
        let received: Snapshot = serde_json::from_str(&json).unwrap();
        Replica {
            replicator: Replicator::default(),
            engine_state: received.into_replica().unwrap(),
        }
    }

    #[track_caller]
    fn assert_matches(&self, scenario: &Scenario) {
        let (expected, actual) = (&scenario.engine_state, &self.engine_state);
        assert_same("world", &world(&actual.world), &world(&expected.world));
        assert_same(
            "encounters",
            &value(&actual.encounters),
            &value(&expected.encounters),
        );
        assert_same(
            "prompts",
            &value(&actual.prompts),
            &value(&expected.prompts),
        );
        assert_same(
            "events",
            &value(&actual.event_log.events),
            &value(&expected.event_log.events),
        );
        assert_eq!(
            actual.entity_census.departed(),
            expected.entity_census.departed()
        );
    }

    #[track_caller]
    fn sync_and_check(&mut self, scenario: &Scenario) -> Changes {
        let changes = self.sync(scenario);
        self.assert_matches(scenario);
        changes
    }
}

fn world(world: &World) -> Value {
    let mut entities: Vec<_> = world.iter().collect();
    entities.sort_by_key(|entity| entity.entity());
    entities
        .into_iter()
        .map(|entity| {
            let components: Vec<_> = SavedComponentKey::ALL
                .iter()
                .filter_map(|key| key.get(entity))
                .map(|component| value(&component))
                .collect();
            json!([entity.entity().to_bits().get(), components])
        })
        .collect()
}

/// Points at what's different, since the values are far too big to read
#[track_caller]
fn assert_same(path: &str, actual: &Value, expected: &Value) {
    match (actual, expected) {
        (Value::Array(a), Value::Array(b)) if a.len() == b.len() => {
            for (i, (a, b)) in a.iter().zip(b).enumerate() {
                assert_same(&format!("{path}[{i}]"), a, b);
            }
        }
        (Value::Object(a), Value::Object(b)) if a.keys().eq(b.keys()) => {
            for (key, a) in a {
                assert_same(&format!("{path}.{key}"), a, &b[key]);
            }
        }
        _ => assert_eq!(actual, expected, "at {path}"),
    }
}

/// Sets have a random order, so arrays are compared without it
fn value(value: &impl Serialize) -> Value {
    fn sort(value: &mut Value) {
        match value {
            Value::Array(values) => {
                values.iter_mut().for_each(sort);
                values.sort_by_key(Value::to_string);
            }
            Value::Object(map) => map.values_mut().for_each(sort),
            _ => {}
        }
    }
    let mut value = serde_json::to_value(value).unwrap();
    sort(&mut value);
    value
}

fn keys(changes: &Changes) -> Vec<String> {
    let mut keys: Vec<_> = changes
        .updated
        .iter()
        .flat_map(|(_, components)| components)
        .flat_map(|component| match serde_json::to_value(component).unwrap() {
            Value::Object(map) => map.into_iter().map(|(key, _)| key).collect::<Vec<_>>(),
            other => panic!("Expected a component with its key, got {other}"),
        })
        .collect();
    keys.sort();
    keys
}

fn wizard_vs_fighter() -> Scenario {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("wizard", "hero.wizard")
        .level(3)
        .spawn();
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .level(5)
        .position([8.0, 0.0, 0.0], false)
        .spawn();
    scenario
}

#[test]
fn only_changes_are_sent() {
    let mut scenario = wizard_vs_fighter();
    let mut replica = Replica::new();

    let everything = replica.sync_and_check(&scenario);
    assert_eq!(everything.updated.len(), 2);

    let nothing = replica.sync_and_check(&scenario);
    assert!(nothing.updated.is_empty());
    assert!(nothing.removed.is_empty());
    assert!(nothing.encounters.is_none());
    assert!(nothing.prompts.is_none());
    assert!(nothing.events.is_empty());

    scenario.probe("fighter").teleport([5.0, 0.0, 1.0]);
    let moved = replica.sync_and_check(&scenario);
    assert_eq!(keys(&moved), vec!["pose"]);
}

/// Unlike a save, a replica has to work in the middle of an action
#[test]
fn replica_follows_a_cast_in_combat() {
    let mut scenario = wizard_vs_fighter();
    let mut replica = Replica::new();
    replica.sync_and_check(&scenario);
    scenario
        .encounter()
        .initiative_order(vec!["wizard", "fighter"])
        .build();
    replica.sync_and_check(&scenario);
    let hp = scenario.probe("fighter").hp();

    scenario
        .act("wizard", "action.magic_missile")
        .context_spell_level(1)
        .target_entities(vec!["fighter"; 3])
        .auto_update(false)
        .perform();

    let mut saw_projectile = false;
    let mut mid_action = false;
    for _ in 0..200 {
        scenario.update(0.05);
        replica.sync_and_check(&scenario);
        let mut projectiles = replica.engine_state.world.query::<&ProjectileData>();
        saw_projectile |= projectiles.iter().next().is_some();
        let saveable = can_save(&scenario.engine_state).is_ok();
        assert_eq!(can_save(&replica.engine_state).is_ok(), saveable);
        mid_action |= !saveable;
    }
    assert!(mid_action, "should have been replicated while casting");
    assert!(saw_projectile, "the darts should have been replicated");
    assert!(scenario.probe("fighter").hp() < hp);

    scenario.probe("wizard").end_turn();
    replica.sync_and_check(&scenario);
}

#[test]
fn removed_components_are_removed() {
    let mut scenario = wizard_vs_fighter();
    let mut replica = Replica::new();
    let entity = scenario.entity("wizard");
    let controlled_by =
        |replica: &Replica| systems::control::controller(&replica.engine_state.world, entity);

    scenario
        .engine_state
        .world
        .insert_one(entity, ControlledBy(PlayerId(1)))
        .unwrap();
    replica.sync_and_check(&scenario);
    assert_eq!(controlled_by(&replica), Some(PlayerId(1)));

    scenario
        .engine_state
        .world
        .remove_one::<ControlledBy>(entity)
        .unwrap();
    replica.sync_and_check(&scenario);
    assert_eq!(controlled_by(&replica), None);
}

#[test]
fn despawned_entities_keep_their_name_in_the_log() {
    let mut scenario = wizard_vs_fighter();
    let mut replica = Replica::new();
    replica.sync_and_check(&scenario);
    let known = scenario.entity_identifier("fighter");
    let name = replica.engine_state.entity_name(&known);

    scenario.despawn("fighter");
    // Came and went without the replica ever seeing it
    scenario
        .spawn_monster("goblin", "monster.goblin_warrior")
        .spawn();
    let unseen = scenario.entity_identifier("goblin");
    scenario.despawn("goblin");

    replica.sync_and_check(&scenario);
    assert_eq!(replica.engine_state.entity_name(&known), name);
    assert_eq!(
        replica.engine_state.entity_name(&unseen),
        Name::new("Goblin Warrior")
    );
}

/// hecs hands out the slot of a despawned entity again
#[test]
fn reused_entity_slot_is_a_new_entity() {
    let mut scenario = wizard_vs_fighter();
    let mut replica = Replica::new();
    replica.sync_and_check(&scenario);

    let old = scenario.entity("fighter");
    scenario.despawn("fighter");
    scenario
        .spawn_monster("goblin", "monster.goblin_warrior")
        .spawn();
    let new = scenario.entity("goblin");
    assert_eq!(old.id(), new.id());

    replica.sync_and_check(&scenario);
    assert!(!replica.engine_state.world.contains(old));
}

#[test]
fn items_move_between_inventory_and_world() {
    let mut scenario = wizard_vs_fighter();
    scenario.probe("fighter").give_item("item.dagger");
    let mut replica = Replica::new();
    replica.sync_and_check(&scenario);

    scenario.probe("fighter").drop_item(
        InventoryItemIdentifier::id(ItemId::new("nat20_core", "item.dagger")).into(),
        "dagger",
    );
    replica.sync_and_check(&scenario);
    assert!(
        replica
            .engine_state
            .world
            .contains(scenario.entity("dagger"))
    );
}

/// A replica can join at any time, and ends up the same as one that was there from
/// the start
#[test]
fn late_replica_catches_up() {
    let mut scenario = wizard_vs_fighter();
    scenario
        .encounter()
        .initiative_order(vec!["wizard", "fighter"])
        .build();
    scenario
        .act("wizard", "action.magic_missile")
        .context_spell_level(1)
        .target_entities(vec!["fighter"; 3])
        .perform();

    Replica::new().sync_and_check(&scenario);
}

#[test]
fn snapshot_in_the_middle_of_a_cast() {
    let mut scenario = wizard_vs_fighter();
    let mut replica = Replica::new();
    scenario
        .act("wizard", "action.magic_missile")
        .context_spell_level(1)
        .target_entities(vec!["fighter"; 3])
        .auto_update(false)
        .perform();
    while scenario
        .engine_state
        .world
        .query::<&ProjectileData>()
        .iter()
        .next()
        .is_none()
    {
        scenario.update(0.05);
    }

    // Despawned and logged since the last changes, so they're only in the snapshot
    replica.sync(&scenario);
    scenario
        .spawn_monster("goblin", "monster.goblin_warrior")
        .position([0.0, 0.0, 20.0], false)
        .spawn();
    scenario.update(0.05);
    let mut newcomer = replica.join(&scenario);
    replica.assert_matches(&scenario);
    newcomer.assert_matches(&scenario);

    scenario.despawn("goblin");
    for _ in 0..100 {
        scenario.update(0.05);
        let changes = replica.sync_and_check(&scenario);
        newcomer.apply(&changes);
        newcomer.assert_matches(&scenario);
    }
    assert!(can_save(&scenario.engine_state).is_ok());
}

/// The prompt has to be in the snapshot, or no one who joins now could answer it.
/// An attack is already in progress when Shield can be used against it, so this
/// also has to work when the game can't be saved.
#[rstest]
#[case::before_the_action_starts("hero.wizard", "action.magic_missile", 3, true)]
#[case::in_the_middle_of_it("hero.fighter", "action.melee_attack", 1, false)]
fn joining_during_a_reaction(
    #[case] attacker: &str,
    #[case] action: &str,
    #[case] targets: usize,
    #[case] saveable: bool,
) {
    let mut scenario = Scenario::new();
    scenario.spawn_hero("attacker", attacker).spawn();
    scenario
        .spawn_hero("defender", "hero.wizard")
        .level(2)
        .position([1.0, 0.0, 0.0], false)
        .spawn();
    scenario.probe("attacker").d20_force_outcome(
        D20CheckKind::AttackRoll(AttackSource::Weapon(WeaponKind::Melee)),
        D20CheckOutcome::Success,
    );
    let defender = scenario.entity("defender");
    let has_reaction = |engine_state: &EngineState| {
        engine_state
            .next_prompt_entity(defender)
            .is_some_and(|prompt| matches!(prompt.kind, ActionPromptKind::Reactions { .. }))
    };

    let mut replica = Replica::new();
    scenario
        .act("attacker", action)
        .target_entities(vec!["defender"; targets])
        .perform();
    assert!(has_reaction(&scenario.engine_state));

    let mut newcomer = replica.join(&scenario);
    newcomer.assert_matches(&scenario);
    assert!(has_reaction(&newcomer.engine_state));
    for engine_state in [&scenario.engine_state, &newcomer.engine_state] {
        assert_eq!(can_save(engine_state).is_ok(), saveable);
    }

    scenario.react("defender").option_none().perform();
    let changes = replica.sync_and_check(&scenario);
    newcomer.apply(&changes);
    newcomer.assert_matches(&scenario);
    assert!(!has_reaction(&newcomer.engine_state));
}
