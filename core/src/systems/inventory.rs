use std::cmp::Reverse;

use hecs::{Entity, World};
use serde::{Deserialize, Serialize};
use tracing::warn;

use crate::{
    components::{
        ability::AbilityScoreMap,
        id::{EntityIdentifier, ItemId},
        items::{
            equipment::{
                loadout::{Loadout, TryEquipError},
                slots::EquipmentSlot,
                weapon::{Weapon, WeaponKind, WeaponProperties},
            },
            inventory::{Inventory, InventoryItemIdentifier, ItemIdFilter, ItemInstance},
            money::{MonetaryValue, MonetaryValueError},
        },
        modifier::FlatModifiable,
    },
    engine::{
        engine_state::EngineState,
        event::{Event, EventKind},
    },
    entities::{
        common::EntityTemplate,
        item::{WorldItem, WorldItemTemplate},
    },
    registry::registry::ItemsRegistry,
    systems,
};

/// Where a creature is holding an item.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum ItemLocation {
    Inventory(InventoryItemIdentifier),
    Equipped(EquipmentSlot),
}

impl From<InventoryItemIdentifier> for ItemLocation {
    fn from(item: InventoryItemIdentifier) -> Self {
        ItemLocation::Inventory(item)
    }
}

impl From<EquipmentSlot> for ItemLocation {
    fn from(slot: EquipmentSlot) -> Self {
        ItemLocation::Equipped(slot)
    }
}

#[derive(Debug)]
pub enum TakeItemError {
    NoItemsFound(InventoryItemIdentifier),
    SlotEmpty(EquipmentSlot),
}

/// The one way an item leaves a creature. Whoever calls this owns the items
/// afterwards, and is responsible for putting them somewhere.
pub fn take(
    engine_state: &mut EngineState,
    entity: Entity,
    location: &ItemLocation,
) -> Result<Vec<ItemId>, TakeItemError> {
    match location {
        ItemLocation::Inventory(item) => {
            let items = remove_item(&mut engine_state.world, entity, item.clone());
            if items.is_empty() {
                Err(TakeItemError::NoItemsFound(item.clone()))
            } else {
                Ok(items)
            }
        }

        ItemLocation::Equipped(slot) => systems::loadout::unequip(engine_state, entity, slot)
            .map(|item| vec![item])
            .ok_or_else(|| TakeItemError::SlotEmpty(slot.clone())),
    }
}

/// Drops the items at the creature's feet, one world item each.
pub fn drop_item(
    engine_state: &mut EngineState,
    entity: Entity,
    location: &ItemLocation,
) -> Result<Vec<Entity>, TakeItemError> {
    let position = systems::geometry::get_foot_position(&engine_state.world, entity)
        .expect("A creature dropping an item must have a position");

    let items = take(engine_state, entity, location)?;
    Ok(items
        .into_iter()
        .map(|item| {
            WorldItemTemplate { item, position }
                .spawn(engine_state, None)
                .expect("Spawning a world item can't fail")
        })
        .collect())
}

#[derive(Debug)]
pub enum PickUpError {
    NotAWorldItem(Entity),
    /// The creature has nowhere to put it
    NoInventory(Entity),
}

pub fn pick_up(
    engine_state: &mut EngineState,
    entity: Entity,
    world_item: Entity,
) -> Result<ItemId, PickUpError> {
    let item = engine_state
        .world
        .get::<&WorldItem>(world_item)
        .map(|world_item| world_item.item.clone())
        .map_err(|_| PickUpError::NotAWorldItem(world_item))?;

    if engine_state.world.get::<&Inventory>(entity).is_err() {
        return Err(PickUpError::NoInventory(entity));
    }

    engine_state
        .despawn(world_item)
        .expect("World item was just looked up");
    add_item(&mut engine_state.world, entity, item.clone());

    engine_state.process_event(Event::new(EventKind::ItemPickedUp {
        entity: EntityIdentifier::from_world(&engine_state.world, entity),
        item: item.clone(),
    }));

    Ok(item)
}

#[derive(Debug)]
pub enum InventoryEquipError {
    TryEquipError(TryEquipError),
    NoItemsFound(InventoryItemIdentifier),
    ItemIndexOutOfBounds { index: usize, bounds: usize },
}

pub fn equip(
    engine_state: &mut EngineState,
    entity: Entity,
    item: &InventoryItemIdentifier,
) -> Result<(), InventoryEquipError> {
    let indices = match item {
        InventoryItemIdentifier::Id { id, filter } => {
            systems::helpers::get_component::<Inventory>(&engine_state.world, entity)
                .find_item(id, filter)
        }
        InventoryItemIdentifier::Index(index) => vec![*index],
    };

    if indices.is_empty() {
        return Err(InventoryEquipError::NoItemsFound(item.clone()));
    }

    let bounds = systems::helpers::get_component::<Inventory>(&engine_state.world, entity)
        .items()
        .len();
    for index in &indices {
        if *index >= bounds {
            return Err(InventoryEquipError::ItemIndexOutOfBounds {
                index: *index,
                bounds,
            });
        }
    }

    // Take everything out before equipping anything, back to front, so a removal
    // doesn't shift the indices still to be removed
    let mut inventory_items = indices
        .iter()
        .rev()
        .flat_map(|index| {
            remove_item(
                &mut engine_state.world,
                entity,
                InventoryItemIdentifier::Index(*index),
            )
        })
        .collect::<Vec<_>>();
    inventory_items.reverse();

    // Whatever doesn't end up equipped goes back in the inventory, including
    // the item that failed and the ones after it
    let mut returned_items = Vec::new();
    let mut result = Ok(());
    let mut remaining_items = inventory_items.into_iter();
    for item_id in remaining_items.by_ref() {
        match systems::loadout::equip(engine_state, entity, &item_id) {
            Ok(unequipped_items) => returned_items.extend(unequipped_items),
            Err(error) => {
                returned_items.push(item_id);
                result = Err(InventoryEquipError::TryEquipError(error));
                break;
            }
        }
    }
    returned_items.extend(remaining_items);

    for item in returned_items {
        add_item(&mut engine_state.world, entity, item);
    }

    result
}

/// Fills the empty slots with the best items from the inventory that the entity is
/// proficient with: the armor with the highest AC and the weapons that deal the most
/// damage. Never replaces anything that's already equipped.
pub fn equip_best(engine_state: &mut EngineState, entity: Entity) {
    let usable: Vec<(ItemId, &ItemInstance)> =
        systems::helpers::get_component::<Inventory>(&engine_state.world, entity)
            .items()
            .iter()
            .filter(|item| systems::loadout::is_proficient_with(&engine_state.world, entity, item))
            .filter_map(|item| Some((item.clone(), ItemsRegistry::get(item)?)))
            .collect();

    if let Some(armor) = best_armor(engine_state, entity, &usable) {
        equip_if_free(engine_state, entity, &armor);
    }

    let mut weapons: Vec<(&ItemId, &Weapon)> = usable
        .iter()
        .filter_map(|(id, item)| match item {
            ItemInstance::Weapon(weapon) => Some((id, weapon)),
            _ => None,
        })
        .collect();
    {
        let ability_scores =
            systems::helpers::get_component::<AbilityScoreMap>(&engine_state.world, entity);
        weapons.sort_by_cached_key(|(_, weapon)| {
            // The sum of the lowest and highest roll is twice the average. Versatile
            // weapons count as held in both hands.
            let damage: i32 = weapon
                .damage_roll(&ability_scores, true)
                .min_max_rolls()
                .iter()
                .map(|(min, max, _)| min + max)
                .sum();
            Reverse(damage)
        });
    }

    let mut off_hand_weapons = Vec::new();
    for kind in [WeaponKind::Melee, WeaponKind::Ranged] {
        let mut weapons = weapons.iter().filter(|(_, weapon)| *weapon.kind() == kind);
        let Some((id, best)) = weapons.next() else {
            continue;
        };
        equip_if_free(engine_state, entity, id);

        // Fighting with two weapons takes a light one in each hand
        if best.has_property(&WeaponProperties::Light) {
            off_hand_weapons
                .extend(weapons.find(|(_, weapon)| weapon.has_property(&WeaponProperties::Light)));
        }
    }

    // A two-handed weapon leaves no room for a shield, but a shield goes before a
    // second weapon
    for (id, item) in &usable {
        if matches!(item, ItemInstance::Shield(_) | ItemInstance::Equipment(_)) {
            equip_if_free(engine_state, entity, id);
        }
    }
    for (id, _) in off_hand_weapons {
        equip_if_free(engine_state, entity, id);
    }
}

/// Tried on in a sandbox, since the AC also depends on effects (Unarmored Defense). None
/// if they're better off without any armor.
fn best_armor(
    engine_state: &EngineState,
    entity: Entity,
    usable: &[(ItemId, &ItemInstance)],
) -> Option<ItemId> {
    let mut sandbox = engine_state.sandbox_with(entity);
    let mut best = None;
    let mut best_armor_class = systems::loadout::armor_class(&sandbox, entity).total();
    for (id, item) in usable {
        if !matches!(item, ItemInstance::Armor(_))
            || systems::loadout::equip(&mut sandbox, entity, id).is_err()
        {
            continue;
        }
        let armor_class = systems::loadout::armor_class(&sandbox, entity).total();
        // Clothes are worn even if they don't help
        if armor_class > best_armor_class || (best.is_none() && armor_class == best_armor_class) {
            best = Some(id.clone());
            best_armor_class = armor_class;
        }
    }
    best
}

fn equip_if_free(engine_state: &mut EngineState, entity: Entity, item: &ItemId) {
    if systems::loadout::can_equip(&engine_state.world, entity, item)
        && let Err(error) = equip(
            engine_state,
            entity,
            &InventoryItemIdentifier::id(item.clone()),
        )
    {
        warn!("Failed to equip {}: {:?}", item, error);
    }
}

#[derive(Debug)]
pub enum InventoryUnequipError {
    SlotEmpty(EquipmentSlot),
}

pub fn unequip(
    engine_state: &mut EngineState,
    entity: Entity,
    slot: &EquipmentSlot,
) -> Result<(), InventoryUnequipError> {
    if let Some(item_id) = systems::loadout::unequip(engine_state, entity, slot) {
        add_item(&mut engine_state.world, entity, item_id.clone());
        Ok(())
    } else {
        Err(InventoryUnequipError::SlotEmpty(slot.clone()))
    }
}

pub fn add_item(world: &mut World, entity: Entity, item: ItemId) -> usize {
    systems::helpers::get_component_mut::<Inventory>(world, entity).add_item(item)
}

pub fn remove_item(
    world: &mut World,
    entity: Entity,
    item: InventoryItemIdentifier,
) -> Vec<ItemId> {
    systems::helpers::get_component_mut::<Inventory>(world, entity).remove_item(item)
}

pub fn add_money(world: &mut World, entity: Entity, amount: MonetaryValue) {
    systems::helpers::get_component_mut::<Inventory>(world, entity).add_money(amount);
}

pub fn remove_money(
    world: &mut World,
    entity: Entity,
    amount: MonetaryValue,
) -> Result<(), MonetaryValueError> {
    systems::helpers::get_component_mut::<Inventory>(world, entity).remove_money(amount)
}

pub fn get_item(world: &World, entity: Entity, item: &ItemLocation) -> Option<ItemId> {
    match item {
        ItemLocation::Inventory(inventory_item_identifier) => {
            let inventory = world.get::<&Inventory>(entity).ok()?;
            let items = inventory.items();

            match inventory_item_identifier {
                InventoryItemIdentifier::Id { id, filter } => {
                    let indices = items
                        .iter()
                        .enumerate()
                        .filter_map(
                            |(index, item_id)| {
                                if item_id == id { Some(index) } else { None }
                            },
                        )
                        .collect::<Vec<_>>();

                    if indices.is_empty() {
                        return None;
                    }

                    // TODO: Not all the filters make sense here
                    match filter {
                        ItemIdFilter::All | ItemIdFilter::First | ItemIdFilter::FirstN(_) => {
                            return Some(items[indices[0]].clone());
                        }
                        ItemIdFilter::Last | ItemIdFilter::LastN(_) => {
                            return Some(items[indices[indices.len() - 1]].clone());
                        }
                    }
                }

                InventoryItemIdentifier::Index(index) => items.get(*index).cloned(),
            }
        }

        ItemLocation::Equipped(equipment_slot) => world
            .get::<&Loadout>(entity)
            .ok()?
            .item_in_slot(equipment_slot)
            .cloned(),
    }
}
