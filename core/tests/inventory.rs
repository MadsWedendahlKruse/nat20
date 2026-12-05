use nat20_core::{
    components::items::{
        equipment::slots::EquipmentSlot,
        inventory::{InventoryItemIdentifier, ItemIdFilter},
    },
    persistence::{
        engine::{SaveFileSource, SaveFileTarget},
        registry::LoadPolicy,
    },
    systems::{self, inventory::InventoryEquipError},
    test_utils::scenario::Scenario,
};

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

    let SaveFileSource::Struct(save_file) = scenario.save_to_target(SaveFileTarget::Struct).unwrap()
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
