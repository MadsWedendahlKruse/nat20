use std::any::TypeId;

use hecs::Entity;
use nat20_core::{
    components::{
        ability::{Ability, AbilityScoreMap},
        d20::{D20CheckKind, D20CheckOutcome},
        damage::AttackSource,
        health::hit_points::HitPoints,
        id::{EffectId, EntityIdentifier, ItemId, ResourceId, SpeciesId},
        items::{
            equipment::{armor::UnarmoredArmorClass, slots::EquipmentSlot},
            inventory::InventoryItemIdentifier,
        },
        modifier::{KeyedFlatModifiable, ModifierSource},
        resource::{ResourceBudget, ResourceBudgetKind, ResourceMap, ResourceMergePolicy},
        saving_throw::SavingThrowKind,
    },
    engine::event::ListenerSource,
    entities::{self, item::WorldItem, zone::ZoneOccupants},
    persistence::{
        engine::{EngineLoadBlocker, SaveFile, SaveFileSource, SaveFileTarget, load_engine_state},
        registry::LoadPolicy,
        world::{EntitySnapshot, should_save},
    },
    replication::Replicator,
    systems::{self, inventory::ItemLocation},
    test_utils::{replication::assert_replica_matches, scenario::Scenario},
};
use rstest::rstest;

/// A little sanity check to make sure we didn't forget to save any creature components.
/// Checks the live entities rather than the bundles, since components can be added
/// after spawning (uid, experience awarded). hecs only knows names of bundle types, so
/// on failure, compare the `Character`/`Monster` bundles against the list.
#[test]
fn save_all_creature_components() {
    let mut scenario = Scenario::new();
    scenario.spawn_hero("hero", "hero.wizard").spawn();
    scenario
        .spawn_monster("goblin", "monster.goblin_warrior")
        .spawn();

    let world = &scenario.engine_state.world;
    // Nothing in the registry has an Armor Class of its own yet
    assert!(should_save(TypeId::of::<UnarmoredArmorClass>()));
    let unsaved: Vec<(&str, TypeId)> = ["hero", "goblin"]
        .into_iter()
        .flat_map(|handle| {
            world
                .entity(scenario.entity(handle))
                .unwrap()
                .component_types()
                .filter(|type_id| !should_save(*type_id))
                .map(move |type_id| (handle, type_id))
        })
        .collect();
    assert!(
        unsaved.is_empty(),
        "Components missing from `saved_components!`: {unsaved:#?}"
    );
}

#[test]
fn save_blocked_by_action() {
    let mut scenario = Scenario::new();
    scenario.spawn_hero("fighter", "hero.fighter").spawn();
    scenario
        .spawn_monster("goblin", "monster.goblin_warrior")
        .spawn();

    scenario
        .probe("fighter")
        .act("action.melee_attack")
        .target_entity("goblin")
        // Disable auto updating after perform so it's still in progress
        .auto_update(false)
        .perform();

    assert!(scenario.save().is_err());
}

/// Effect end conditions live in the EventDispatcher as EventListener, which can't
/// be serialized, so they need to be rebuilt when loading the engine state
#[test]
fn load_rebuilds_effect_end_condition() {
    let mut scenario = Scenario::new();
    // Spawn a Warlock with Hold Person, which uses repeat save end condition
    scenario
        .spawn_hero("warlock", "hero.warlock")
        .level(5)
        .spawn();
    // Spawn a target for Hold Person
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .position([1.0, 0.0, 0.0], true)
        .spawn();
    // Spawn a Barbarian with Rage, which ends on equipping heavy armor
    scenario
        .spawn_hero("barbarian", "hero.barbarian")
        .level(5)
        .position([0.0, 0.0, 1.0], true)
        .spawn();

    scenario.probe("fighter").d20_force_outcome(
        D20CheckKind::SavingThrow(SavingThrowKind::Ability(Ability::Wisdom)),
        D20CheckOutcome::Failure,
    );

    scenario
        .act("warlock", "action.hold_person")
        .target_entity("fighter")
        .perform();

    scenario.act("barbarian", "action.barbarian.rage").perform();

    // Loading panics if any listeners are missing
    scenario.save().unwrap();
    scenario.load(true).unwrap();
}

#[test]
fn load_blocked_by_fatal_missing_references() {
    let mut scenario = Scenario::new();

    let (mut save_file, entity) = spawn_entity_and_save(&mut scenario);

    // Modify the save file to introduce a fatal missing reference
    {
        *save_file
            .world
            .query_one_mut::<&mut SpeciesId>(entity)
            .unwrap() = SpeciesId::new("nat20_core", "species.species_that_does_not_exist");
    }

    let load_result = serialize_and_load(&mut scenario, &save_file, LoadPolicy::Strict);

    println!("{:#?}", load_result);
    assert!(load_result.is_err());
}

// TODO: Come up with more scenarios to cover all droppable components?
#[test]
fn load_droppable() {
    let mut scenario = Scenario::new();

    let (mut save_file, entity) = spawn_entity_and_save(&mut scenario);

    // Resources are considered droppable, so introducing a missing resource should
    // still allow loading with the DropDroppable policy
    {
        save_file
            .world
            .query_one_mut::<&mut ResourceMap>(entity)
            .unwrap()
            .add(
                ResourceId::new("nat20_core", "resource.that_does_not_exist"),
                ResourceBudgetKind::Flat(
                    ResourceBudget::with_max_uses(
                        1,
                        ModifierSource::Effect(EffectId::new(
                            "nat20_core",
                            "effect.that_does_not_exist",
                        )),
                    )
                    .unwrap(),
                ),
                &ResourceMergePolicy::add_all(),
            )
            .unwrap();
    }

    // Strict load should fail due to the missing resource
    let load_result = serialize_and_load(&mut scenario, &save_file, LoadPolicy::Strict);
    println!("{:#?}", load_result);
    assert!(load_result.is_err());

    // Droppable load should succeed despite the missing resource
    let load_result = serialize_and_load(&mut scenario, &save_file, LoadPolicy::DropDroppable);
    println!("{:#?}", load_result);
    assert!(load_result.is_ok());

    // The missing resource should be dropped in the loaded world when using DropDroppable policy
    scenario
        .probe("fighter")
        .assert_no_resource("resource.that_does_not_exist");
}

/// The max hit points are stored, so they have to follow when a Constitution bonus is
/// dropped
#[test]
fn load_updates_hit_points_when_dropping_constitution() {
    let mut scenario = Scenario::new();
    let (mut save_file, entity) = spawn_entity_and_save(&mut scenario);
    let max = scenario.probe("fighter").max_hp();

    let (abilities, hit_points) = save_file
        .world
        .query_one_mut::<(&mut AbilityScoreMap, &mut HitPoints)>(entity)
        .unwrap();
    abilities.add_modifier(
        &Ability::Constitution,
        ModifierSource::Effect(EffectId::new("nat20_core", "effect.that_does_not_exist")),
        4,
    );
    hit_points.update_max(max + 10);

    assert!(serialize_and_load(&mut scenario, &save_file, LoadPolicy::Strict).is_err());
    serialize_and_load(&mut scenario, &save_file, LoadPolicy::DropDroppable).unwrap();

    let fighter = scenario.probe("fighter");
    assert_eq!((fighter.hp(), fighter.max_hp()), (max, max));
}

/// After a load hecs hands out the slots of despawned entities again, so an old
/// event's `Entity` can name a newcomer. The uid keeps them apart.
#[test]
fn departed_entity_keeps_its_name() {
    let mut scenario = Scenario::new();
    scenario
        .spawn_monster("goblin", "monster.goblin_warrior")
        .spawn();
    let goblin = scenario.entity_identifier("goblin");
    let name = scenario.engine_state.entity_name(&goblin);
    scenario.despawn("goblin");

    let save_file = scenario.save_to_target(SaveFileTarget::String).unwrap();
    scenario
        .load_from_source(save_file, LoadPolicy::Strict, true)
        .unwrap();
    assert_eq!(scenario.engine_state.entity_name(&goblin), name);

    scenario.spawn_hero("newcomer", "hero.wizard").spawn();
    let newcomer = scenario.entity_identifier("newcomer");
    assert_eq!(
        newcomer.id(),
        goblin.id(),
        "The case this guards against: the newcomer took the goblin's slot"
    );
    assert_ne!(newcomer, goblin);
    assert_eq!(scenario.engine_state.entity_name(&goblin), name);
    assert_ne!(scenario.engine_state.entity_name(&newcomer), name);
}

/// An effect outliving its applier mustn't take whoever gets the applier's slot after
/// a load for its applier
#[test]
fn departed_applier_is_not_a_newcomer() {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("wizard", "hero.wizard")
        .level(4)
        .spawn();
    scenario
        .spawn_monster("goblin", "monster.goblin_warrior")
        .spawn();
    scenario
        .probe("wizard")
        .d20_force_outcome(
            D20CheckKind::AttackRoll(AttackSource::Spell),
            D20CheckOutcome::Success,
        )
        .act("action.ray_of_frost")
        .target_entity("goblin")
        .perform();
    let wizard = scenario.entity("wizard");
    scenario.despawn("wizard");

    let save_file = scenario.save_to_target(SaveFileTarget::String).unwrap();
    scenario
        .load_from_source(save_file, LoadPolicy::Strict, true)
        .unwrap();
    scenario.spawn_hero("newcomer", "hero.fighter").spawn();
    assert_eq!(
        scenario.entity("newcomer"),
        wizard,
        "The case this guards against: the newcomer took the wizard's slot"
    );

    // Manually dig out the applier of the effect
    let world = &scenario.engine_state.world;
    let effects = systems::effects::effects(world, scenario.entity("goblin"));
    let ray_of_frost = effects
        .effects
        .values()
        .find(|instance| instance.effect_id.to_string().contains("ray_of_frost"))
        .expect("Ray of Frost should outlive its caster");
    assert_eq!(ray_of_frost.applier(world), None);
}

/// Uids are only unique per engine state, so a bundle from somewhere else can carry one
/// that's already taken
#[test]
fn spawn_bundle_ignores_uid_in_bundle() {
    let mut scenario = Scenario::new();
    scenario
        .spawn_monster("goblin", "monster.goblin_warrior")
        .spawn();
    let goblin = scenario.entity_identifier("goblin");

    let newcomer =
        entities::common::spawn_bundle(&mut scenario.engine_state, (goblin.uid(),), None);
    let newcomer = EntityIdentifier::from_world(&scenario.engine_state.world, newcomer);

    assert_ne!(newcomer, goblin);
}

/// Restoring more than once shouldn't pile up listeners, and effects gained after the
/// snapshot shouldn't leave theirs behind
#[test]
fn restored_snapshot_has_its_own_listeners() {
    let mut scenario = Scenario::new();
    scenario.spawn_hero("barbarian", "hero.barbarian").spawn();
    let barbarian = scenario.entity_identifier("barbarian");
    let listeners = |scenario: &Scenario| {
        scenario
            .engine_state
            .event_dispatcher
            .listeners()
            .filter(|(_, listener)| {
                matches!(
                    listener.source,
                    ListenerSource::EffectInstance { entity, .. } if entity == barbarian.id()
                )
            })
            .count()
    };

    let calm = EntitySnapshot::take(&scenario.engine_state.world, barbarian.id());
    let calm_listeners = listeners(&scenario);

    scenario.act("barbarian", "action.barbarian.rage").perform();
    let raging = EntitySnapshot::take(&scenario.engine_state.world, barbarian.id());
    let raging_listeners = listeners(&scenario);
    assert!(raging_listeners > calm_listeners);

    for (snapshot, expected) in [
        (&calm, calm_listeners),
        (&raging, raging_listeners),
        (&raging, raging_listeners),
    ] {
        snapshot.restore(&mut scenario.engine_state);
        assert_eq!(listeners(&scenario), expected);
        assert_eq!(scenario.entity_identifier("barbarian"), barbarian);
    }
}

#[test]
fn load_drops_missing_world_item() {
    let mut scenario = Scenario::new();
    scenario.spawn_hero("hero", "hero.wizard").spawn();
    scenario
        .probe("hero")
        .give_item("item.dagger")
        .give_item("item.dagger")
        .drop_item(
            ItemLocation::Inventory(InventoryItemIdentifier::Index(0)),
            "missing",
        )
        .drop_item(
            ItemLocation::Inventory(InventoryItemIdentifier::Index(0)),
            "kept",
        );

    let SaveFileSource::Struct(mut save_file) =
        scenario.save_to_target(SaveFileTarget::Struct).unwrap()
    else {
        panic!("Expected save file to be in memory");
    };
    save_file
        .world
        .query_one_mut::<&mut WorldItem>(scenario.entity("missing"))
        .unwrap()
        .item = ItemId::new("nat20_core", "item.that_does_not_exist");

    assert!(serialize_and_load(&mut scenario, &save_file, LoadPolicy::Strict).is_err());
    assert!(serialize_and_load(&mut scenario, &save_file, LoadPolicy::DropDroppable).is_ok());

    scenario
        .assert_world_item("missing", None)
        .assert_world_item("kept", Some("item.dagger"));
}

/// Also has to undo the item's effects, and the event log still mentions it, which
/// mustn't stop anyone from joining
#[rstest]
#[case::only_the_item(&["item.chain_mail"])]
#[case::and_its_effect(&["item.chain_mail", "effect.item.armor_stealth_disadvantage"])]
fn load_drops_missing_equipment(#[case] missing: &[&str]) {
    let mut scenario = Scenario::new();
    scenario.spawn_hero("fighter", "hero.fighter").spawn();
    scenario
        .probe("fighter")
        .assert_equipped(&EquipmentSlot::Armor, Some("item.chain_mail"))
        .assert_effect("effect.item.armor_stealth_disadvantage");

    let Ok(SaveFileSource::String(json)) = scenario.save_to_target(SaveFileTarget::String) else {
        panic!("Expected save file to be a string");
    };
    let json = missing.iter().fold(json, |json, id| {
        json.replace(id, &format!("{id}_is_missing"))
    });

    let mut load =
        |policy| scenario.load_from_source(SaveFileSource::String(json.clone()), policy, false);
    assert!(load(LoadPolicy::Strict).is_err());
    load(LoadPolicy::DropDroppable).unwrap();

    scenario
        .probe("fighter")
        .assert_equipped(&EquipmentSlot::Armor, None)
        .assert_no_effect("effect.item.armor_stealth_disadvantage")
        .assert_no_effect("effect.item.armor_stealth_disadvantage_is_missing");

    let (_, snapshot) = Replicator::default().changes_and_snapshot(&scenario.engine_state);
    assert_replica_matches(&snapshot.into_replica().unwrap(), &scenario.engine_state);
}

/// Both the event log and the zone say which variant the spell was cast with, but the
/// zone doesn't need it anymore
#[test]
fn load_keeps_zone_with_missing_variant() {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("cleric", "hero.cleric")
        .level(5)
        .spawn();
    scenario
        .probe("cleric")
        .act("action.spirit_guardians")
        .variant("variant.spirit_guardians.radiant")
        .perform();

    let Ok(SaveFileSource::String(json)) = scenario.save_to_target(SaveFileTarget::String) else {
        panic!("Expected save file to be a string");
    };
    let (zone, _) = scenario
        .engine_state
        .world
        .query::<&ZoneOccupants>()
        .iter()
        .next()
        .unwrap();
    let variant = "variant.spirit_guardians.radiant";
    assert!(json.contains(variant));
    let json = json.replace(variant, &format!("{variant}_is_missing"));

    let mut load =
        |policy| scenario.load_from_source(SaveFileSource::String(json.clone()), policy, false);
    assert!(load(LoadPolicy::Strict).is_err());
    load(LoadPolicy::DropDroppable).unwrap();

    scenario.update(0.0);
    scenario.probe("cleric").assert_concentration_on(zone);
}

/// Its modifiers are stored per instance rather than under the effect's id
#[test]
fn load_drops_missing_stacking_effect() {
    let mut scenario = Scenario::new();
    scenario.spawn_hero("fighter", "hero.fighter").spawn();
    let speed = scenario.probe("fighter").movement_speed();
    for _ in 0..2 {
        scenario.probe("fighter").apply_effect("effect.dash");
    }
    assert_eq!(scenario.probe("fighter").total_movement(), speed * 3.0);

    let Ok(SaveFileSource::String(json)) = scenario.save_to_target(SaveFileTarget::String) else {
        panic!("Expected save file to be a string");
    };
    let json = json.replace("effect.dash", "effect.dash_is_missing");
    scenario
        .load_from_source(
            SaveFileSource::String(json),
            LoadPolicy::DropDroppable,
            false,
        )
        .unwrap();
    assert_eq!(scenario.probe("fighter").total_movement(), speed);
}

fn spawn_entity_and_save(scenario: &mut Scenario) -> (SaveFile, Entity) {
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .level(5)
        .spawn();
    let entity = scenario.entity("fighter");

    let save_file = scenario.save_to_target(SaveFileTarget::Struct).unwrap();

    let SaveFileSource::Struct(save_file) = save_file else {
        panic!("Expected save file to be in memory");
    };

    (save_file, entity)
}

fn serialize_and_load(
    scenario: &mut Scenario,
    save_file: &SaveFile,
    policy: LoadPolicy,
) -> Result<(), EngineLoadBlocker> {
    // TODO: Little bit hacky?
    // IDs are recorded during deserialization, so we need to serialize the modified
    // save file to a string so that the recorded IDs are updated
    let save_file_string = serde_json::to_string_pretty(save_file).unwrap();

    let load_result =
        scenario.load_from_source(SaveFileSource::String(save_file_string), policy, true);
    load_result
}

#[test]
fn custom_modifier_source_keeps_its_case() {
    let source = ModifierSource::Custom("Death Saving Throw".to_string());
    let json = serde_json::to_string(&source).unwrap();
    assert_eq!(
        serde_json::from_str::<ModifierSource>(&json).unwrap(),
        source
    );
}

/// E.g. from before a component was renamed. Skipping it would quietly lose whatever
/// was stored in it.
#[test]
fn load_blocked_by_unknown_component() {
    let mut scenario = Scenario::new();
    scenario.spawn_hero("hero", "hero.fighter").spawn();
    let Ok(SaveFileSource::String(json)) = scenario.save_to_target(SaveFileTarget::String) else {
        panic!("Expected save file to be a string");
    };
    assert!(json.contains("\"owned_by\""));
    let json = json.replace("\"owned_by\"", "\"controlled_by\"");

    match load_engine_state(SaveFileSource::String(json), LoadPolicy::DropDroppable) {
        Err(EngineLoadBlocker::SerdeJson(error)) => {
            assert!(error.to_string().contains("controlled_by"), "{error}")
        }
        Err(other) => panic!("Expected an unknown component, got {other:?}"),
        Ok(_) => panic!("Expected the unknown component to be rejected"),
    }
}
