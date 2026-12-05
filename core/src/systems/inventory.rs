use hecs::{Entity, World};

use crate::{
    components::{
        id::ItemId,
        items::{
            equipment::{loadout::TryEquipError, slots::EquipmentSlot},
            inventory::{Inventory, InventoryItemIdentifier},
            money::{MonetaryValue, MonetaryValueError},
        },
    },
    engine::engine_state::EngineState,
    systems,
};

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
