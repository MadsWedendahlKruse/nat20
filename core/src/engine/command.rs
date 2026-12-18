use crate::{
    components::{
        activity::{Activity, ActivityError},
        id::ItemId,
        items::{equipment::slots::EquipmentSlot, inventory::InventoryItemIdentifier},
    },
    engine::engine_state::EngineState,
    systems::{
        self,
        combat::EndTurnError,
        inventory::{InventoryEquipError, InventoryUnequipError, ItemLocation, TakeItemError},
    },
};
use hecs::Entity;
use rerecast::Config;

/// Represents the possible commands that can be applied to the engine state.
///
/// Rather than handing out direct mutable references to the engine state, commands
/// encapsulate changes to the engine state in a controlled manner, which makes
/// it significantly easier to keep things synchronized, and to prevent someone
/// from doing something they're not supposed to.
///
/// Commands are categorized into different types, such as `Action` and `Inventory`,
/// each with their own specific set of operations and associated errors. For a
/// description of each command type refer to the respective enum documentation.
#[derive(Debug)]
pub enum Command {
    Action(ActionCommand),
    Inventory(InventoryCommand),
    Debug(DebugCommand),
}

impl Command {
    // TODO: currently takes ownership of the command, not sure if it's ever relevant
    // to be able to reuse it after applying?
    pub fn apply(self, engine_state: &mut EngineState) -> Result<(), CommandError> {
        match self {
            Command::Action(action_command) => action_command
                .apply(engine_state)
                .map_err(CommandError::Action),
            Command::Inventory(inventory_command) => inventory_command
                .apply(engine_state)
                .map_err(CommandError::Inventory),
            Command::Debug(debug_command) => debug_command
                .apply(engine_state)
                .map_err(CommandError::Debug),
        }
    }
}

#[derive(Debug)]
pub enum CommandError {
    Action(ActionCommandError),
    Inventory(InventoryCommandError),
    Debug(DebugCommandError),
}

/// Commands used in the context of an entity performing actions.
#[derive(Debug)]
pub enum ActionCommand {
    Activity(Activity),
    EndTurn { entity: Entity },
}

impl ActionCommand {
    pub fn apply(self, engine_state: &mut EngineState) -> Result<(), ActionCommandError> {
        match self {
            ActionCommand::Activity(activity) => engine_state
                .submit_activity(activity)
                .map_err(ActionCommandError::ActivityError),

            ActionCommand::EndTurn { entity } => systems::combat::end_turn(engine_state, entity)
                .map_err(ActionCommandError::EndTurnError),
        }
    }
}

#[derive(Debug)]
pub enum ActionCommandError {
    ActivityError(ActivityError),
    EndTurnError(EndTurnError),
}

/// Commands used to modify an entity's inventory, such as equipping and
/// unequipping items.
#[derive(Debug)]
pub enum InventoryCommand {
    Equip {
        entity: Entity,
        item: InventoryItemIdentifier,
        expected: ItemId,
    },
    Unequip {
        entity: Entity,
        slot: EquipmentSlot,
        expected: ItemId,
    },
    Drop {
        entity: Entity,
        item: ItemLocation,
        expected: ItemId,
    },
}

impl InventoryCommand {
    pub fn apply(self, engine_state: &mut EngineState) -> Result<(), InventoryCommandError> {
        match self {
            InventoryCommand::Equip {
                entity,
                item,
                expected,
            } => {
                check_item_existence(engine_state, entity, &item.clone().into(), &expected)?;
                systems::inventory::equip(engine_state, entity, &item)
                    .map_err(InventoryCommandError::EquipError)
            }

            InventoryCommand::Unequip {
                entity,
                slot,
                expected,
            } => {
                check_item_existence(engine_state, entity, &slot.clone().into(), &expected)?;
                systems::inventory::unequip(engine_state, entity, &slot)
                    .map_err(InventoryCommandError::UnequipError)
            }

            InventoryCommand::Drop {
                entity,
                item,
                expected,
            } => {
                check_item_existence(engine_state, entity, &item, &expected)?;
                match systems::inventory::drop_item(engine_state, entity, &item) {
                    Ok(dropped) => Ok(()),
                    Err(error) => Err(InventoryCommandError::DropError(error)),
                }
            }
        }
    }
}

fn check_item_existence(
    engine_state: &mut EngineState,
    entity: Entity,
    item: &ItemLocation,
    expected: &ItemId,
) -> Result<(), InventoryCommandError> {
    let Some(found) = systems::inventory::get_item(&mut engine_state.world, entity, item) else {
        return Err(InventoryCommandError::ExpectedItemMismatch {
            expected: expected.clone(),
            found: None,
        });
    };

    if &found != expected {
        return Err(InventoryCommandError::ExpectedItemMismatch {
            expected: expected.clone(),
            found: Some(found.clone()),
        });
    }

    Ok(())
}

#[derive(Debug)]
pub enum InventoryCommandError {
    ExpectedItemMismatch {
        expected: ItemId,
        found: Option<ItemId>,
    },
    EquipError(InventoryEquipError),
    UnequipError(InventoryUnequipError),
    DropError(TakeItemError),
}

/// Commands used for debugging purposes within the engine. These should not be
/// used in normal gameplay scenarios.
#[derive(Debug)]
pub enum DebugCommand {
    GiveItem {
        entity: Entity,
        item: ItemId,
    },

    // Low-level engine debugging
    Update {
        delta_time: f32,
    },
    RebuildNavmesh {
        config: Config,
    },
    UpdateSearchParameters {
        search_delta: f32,
        search_steps: u32,
    },
}

impl DebugCommand {
    pub fn apply(self, engine_state: &mut EngineState) -> Result<(), DebugCommandError> {
        match self {
            DebugCommand::GiveItem { entity, item } => {
                systems::inventory::add_item(&mut engine_state.world, entity, item);
                Ok(())
            }

            DebugCommand::Update { delta_time } => {
                engine_state.update(delta_time);
                Ok(())
            }

            DebugCommand::RebuildNavmesh { config } => {
                engine_state.geometry.rebuild_navmesh(&config);
                Ok(())
            }

            DebugCommand::UpdateSearchParameters {
                search_delta,
                search_steps,
            } => {
                let polyanya_mesh = &mut engine_state.geometry.polyanya_mesh;
                polyanya_mesh.search_delta = search_delta;
                polyanya_mesh.search_steps = search_steps;
                Ok(())
            }
        }
    }
}

#[derive(Debug)]
pub enum DebugCommandError {}
