use nat20_core::{
    components::items::{
        equipment::slots::EquipmentSlot,
        inventory::{Inventory, InventoryItemIdentifier, ItemIdFilter},
    },
    persistence::{
        engine::{SaveFileSource, SaveFileTarget},
        registry::LoadPolicy,
    },
    systems::{self, inventory::InventoryEquipError},
    test_utils::scenario::Scenario,
};
use rstest::rstest;
use strum::IntoEnumIterator;

fn wizard_scenario() -> Scenario {
    let mut scenario = Scenario::new();
    scenario.spawn_hero("wizard", "hero.wizard").spawn();
    // Free the hands, without the quarterstaff ending up in the inventory
    scenario
        .probe("wizard")
        .unequip(&EquipmentSlot::MeleeMainHand)
        .assert_inventory(&[]);
    scenario
}

fn dagger(filter: ItemIdFilter) -> InventoryItemIdentifier {
    InventoryItemIdentifier::Id {
        id: "item.dagger".into(),
        filter,
    }
}

#[test]
fn equip_moves_item_out_of_inventory() {
    let mut scenario = wizard_scenario();

    scenario
        .probe("wizard")
        .give_item("item.scimitar")
        .give_item("item.shield")
        .equip_from_inventory(InventoryItemIdentifier::Index(1))
        .assert_inventory(&["item.scimitar"])
        .assert_equipped(&EquipmentSlot::MeleeOffHand, Some("item.shield"))
        .equip_from_inventory(InventoryItemIdentifier::id("item.scimitar".into()))
        .assert_inventory(&[])
        .assert_equipped(&EquipmentSlot::MeleeMainHand, Some("item.scimitar"));
}

#[test]
fn displaced_items_return_to_inventory() {
    let mut scenario = wizard_scenario();

    scenario
        .probe("wizard")
        .give_item("item.scimitar")
        .give_item("item.shield")
        .give_item("item.greatsword")
        .equip_from_inventory(InventoryItemIdentifier::Index(0))
        .equip_from_inventory(InventoryItemIdentifier::Index(0))
        // Two-handed: displaces both the scimitar and the shield
        .equip_from_inventory(InventoryItemIdentifier::Index(0))
        .assert_equipped(&EquipmentSlot::MeleeMainHand, Some("item.greatsword"))
        .assert_equipped(&EquipmentSlot::MeleeOffHand, None)
        .assert_inventory(&["item.scimitar", "item.shield"]);
}

#[test]
fn unequip_moves_item_into_inventory() {
    let mut scenario = wizard_scenario();

    let mut wizard = scenario.probe("wizard");
    wizard
        .equip("item.shield")
        .unequip_to_inventory(&EquipmentSlot::MeleeOffHand)
        .assert_equipped(&EquipmentSlot::MeleeOffHand, None)
        .assert_inventory(&["item.shield"]);

    let entity = scenario.entity("wizard");
    let result = systems::inventory::unequip(
        &mut scenario.engine_state,
        entity,
        &EquipmentSlot::MeleeOffHand,
    );
    assert!(result.is_err(), "Unequipping an empty slot should fail");
    scenario.probe("wizard").assert_inventory(&["item.shield"]);
}

#[test]
fn equip_missing_item_fails() {
    let mut scenario = wizard_scenario();

    let mut wizard = scenario.probe("wizard");
    wizard.give_item("item.scimitar");

    assert!(matches!(
        wizard.try_equip_from_inventory(dagger(ItemIdFilter::First)),
        Err(InventoryEquipError::NoItemsFound(_))
    ));
    assert!(matches!(
        wizard.try_equip_from_inventory(InventoryItemIdentifier::Index(1)),
        Err(InventoryEquipError::ItemIndexOutOfBounds {
            index: 1,
            bounds: 1
        })
    ));
    wizard.assert_inventory(&["item.scimitar"]);
}

#[test]
fn failed_equip_keeps_item_in_inventory() {
    let mut scenario = wizard_scenario();

    let mut wizard = scenario.probe("wizard");
    wizard.give_item("item.does_not_exist");

    assert!(matches!(
        wizard.try_equip_from_inventory(InventoryItemIdentifier::Index(0)),
        Err(InventoryEquipError::TryEquipError(_))
    ));
    wizard.assert_inventory(&["item.does_not_exist"]);
}

#[test]
fn equip_first_and_last_pick_the_matching_duplicate() {
    let mut scenario = wizard_scenario();

    scenario
        .probe("wizard")
        .give_item("item.dagger")
        .give_item("item.scimitar")
        .give_item("item.dagger")
        .equip_from_inventory(dagger(ItemIdFilter::Last))
        .assert_equipped(&EquipmentSlot::MeleeMainHand, Some("item.dagger"))
        .equip_from_inventory(dagger(ItemIdFilter::First))
        .assert_equipped(&EquipmentSlot::MeleeOffHand, Some("item.dagger"))
        .assert_inventory(&["item.scimitar"]);
}

#[test]
fn equip_all_duplicates() {
    let mut scenario = wizard_scenario();

    scenario
        .probe("wizard")
        .give_item("item.dagger")
        .give_item("item.scimitar")
        .give_item("item.dagger")
        .equip_from_inventory(dagger(ItemIdFilter::All))
        .assert_equipped(&EquipmentSlot::MeleeMainHand, Some("item.dagger"))
        .assert_equipped(&EquipmentSlot::MeleeOffHand, Some("item.dagger"))
        .assert_inventory(&["item.scimitar"]);
}

#[test]
fn monster_gear_is_equipped_from_inventory() {
    let mut scenario = Scenario::new();
    scenario
        .spawn_monster("warrior", "monster.goblin_warrior")
        .spawn();
    scenario
        .spawn_monster("minion", "monster.goblin_minion")
        .spawn();

    scenario
        .probe("warrior")
        .assert_inventory(&[])
        .assert_equipped(&EquipmentSlot::Armor, Some("item.leather_armor"))
        .assert_equipped(&EquipmentSlot::MeleeMainHand, Some("item.scimitar"))
        .assert_equipped(&EquipmentSlot::MeleeOffHand, Some("item.shield"))
        .assert_equipped(&EquipmentSlot::RangedMainHand, Some("item.shortbow"));

    // Two daggers in hand, the third has nowhere to go
    scenario
        .probe("minion")
        .assert_equipped(&EquipmentSlot::MeleeMainHand, Some("item.dagger"))
        .assert_equipped(&EquipmentSlot::MeleeOffHand, Some("item.dagger"))
        .assert_inventory(&["item.dagger"]);
}

#[test]
fn inventory_survives_save_and_reload() {
    let mut scenario = Scenario::new();
    scenario
        .spawn_monster("minion", "monster.goblin_minion")
        .spawn();

    let SaveFileSource::Struct(save_file) =
        scenario.save_to_target(SaveFileTarget::Struct).unwrap()
    else {
        panic!("Expected save file to be in memory");
    };
    scenario
        .load_from_source(
            SaveFileSource::String(serde_json::to_string(&save_file).unwrap()),
            LoadPolicy::Strict,
            false,
        )
        .unwrap();

    scenario
        .probe("minion")
        .assert_inventory(&["item.dagger"])
        .equip_from_inventory(InventoryItemIdentifier::Index(0))
        .assert_equipped(&EquipmentSlot::MeleeMainHand, Some("item.dagger"))
        .assert_inventory(&["item.dagger"]);
}

/// Hands the hero `items` with nothing equipped, and lets them pick
fn equip_best(hero: &str, items: &[&str]) -> Scenario {
    let mut scenario = Scenario::new();
    scenario.spawn_hero("hero", hero).spawn();
    let entity = scenario.entity("hero");
    for slot in EquipmentSlot::iter() {
        systems::loadout::unequip(&mut scenario.engine_state, entity, &slot);
    }
    *systems::helpers::get_component_mut::<Inventory>(&mut scenario.engine_state.world, entity) =
        Inventory::new();
    for item in items {
        scenario.probe("hero").give_item(*item);
    }

    systems::inventory::equip_best(&mut scenario.engine_state, entity);
    scenario
}

#[rstest]
// The highest AC, whatever order they come in
#[case(
    "hero.fighter",
    &["item.robe", "item.studded_leather_armor", "item.chain_mail"],
    &[(EquipmentSlot::Armor, "item.chain_mail")]
)]
// The most damage, with both hands
#[case(
    "hero.fighter",
    &["item.flail", "item.dagger", "item.greatsword", "item.shield", "item.shortbow", "item.longbow"],
    &[
        (EquipmentSlot::MeleeMainHand, "item.greatsword"),
        (EquipmentSlot::RangedMainHand, "item.longbow"),
    ]
)]
// A shield goes before a second weapon
#[case(
    "hero.fighter",
    &["item.scimitar", "item.shortsword", "item.shield"],
    &[
        (EquipmentSlot::MeleeMainHand, "item.scimitar"),
        (EquipmentSlot::MeleeOffHand, "item.shield"),
    ]
)]
#[case(
    "hero.fighter",
    &["item.dagger", "item.scimitar", "item.shortsword"],
    &[
        (EquipmentSlot::MeleeMainHand, "item.scimitar"),
        (EquipmentSlot::MeleeOffHand, "item.shortsword"),
    ]
)]
// A flail isn't light
#[case(
    "hero.fighter",
    &["item.dagger", "item.flail"],
    &[(EquipmentSlot::MeleeMainHand, "item.flail")]
)]
// Only what they're proficient with
#[case(
    "hero.wizard",
    &["item.chain_mail", "item.leather_armor", "item.robe", "item.greatsword", "item.longbow", "item.shield", "item.dagger"],
    &[
        (EquipmentSlot::Armor, "item.robe"),
        (EquipmentSlot::MeleeMainHand, "item.dagger"),
    ]
)]
fn equip_best_picks_the_best_usable_items(
    #[case] hero: &str,
    #[case] items: &[&str],
    #[case] expected: &[(EquipmentSlot, &str)],
) {
    let mut scenario = equip_best(hero, items);

    for slot in EquipmentSlot::iter() {
        let item = expected
            .iter()
            .find_map(|(expected_slot, item)| (*expected_slot == slot).then_some(*item));
        scenario.probe("hero").assert_equipped(&slot, item);
    }

    // Nothing got lost
    let left: Vec<&str> = items
        .iter()
        .copied()
        .filter(|item| expected.iter().all(|(_, equipped)| equipped != item))
        .collect();
    scenario.probe("hero").assert_inventory(&left);
}

#[test]
fn equip_best_keeps_what_is_already_equipped() {
    let mut scenario = Scenario::new();
    scenario.spawn_hero("fighter", "hero.fighter").spawn();
    let fighter = scenario.entity("fighter");
    let mut probe = scenario.probe("fighter");
    probe.unequip(&EquipmentSlot::Armor).give_item("item.robe");
    probe.equip_from_inventory(InventoryItemIdentifier::id("item.robe".into()));
    probe.give_item("item.chain_mail");

    systems::inventory::equip_best(&mut scenario.engine_state, fighter);

    scenario
        .probe("fighter")
        .assert_equipped(&EquipmentSlot::Armor, Some("item.robe"));
}
