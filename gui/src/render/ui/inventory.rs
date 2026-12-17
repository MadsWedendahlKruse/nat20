use hecs::{Entity, World};
use nat20_core::{
    components::items::{
        equipment::{loadout, slots::EquipmentSlot},
        inventory::{Inventory, InventoryItemIdentifier, ItemContainer, ItemInstance},
        item::Item,
    },
    engine::{
        command::{Command, DebugCommand, InventoryCommand},
        engine_state::EngineState,
    },
    registry::registry::ItemsRegistry,
    systems::{self, inventory::ItemLocation},
};
use strum::IntoEnumIterator;
use tracing::{debug, error, info};

use crate::{
    render::ui::{
        text::item_rarity_color,
        utils::{ImguiRenderable, ImguiRenderableWithContext, render_uniform_buttons},
    },
    table_with_columns,
};

#[derive(Debug, Clone)]
pub enum ContainerSlot {
    Inventory(usize),
    Loadout(EquipmentSlot),
}

#[derive(Debug, Clone)]
pub enum InteractMode {
    RightClick,
    DoubleClick,
    Drag,
    Menu(ItemMenuChoice),
}

/// What was picked in an item's right-click menu
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ItemMenuChoice {
    Equip,
    Unequip,
    Drop,
}

#[derive(Debug, Clone)]
pub struct InteractEvent {
    pub entity: Entity,
    pub slot: ContainerSlot,
    pub mode: InteractMode,
}

impl InteractEvent {
    pub fn from_ui(ui: &imgui::Ui, entity: Entity, slot: ContainerSlot) -> Option<Self> {
        if ui.is_item_hovered() {
            if ui.is_mouse_released(imgui::MouseButton::Right) {
                return Some(Self {
                    entity,
                    slot,
                    mode: InteractMode::RightClick,
                });
            }

            if ui.is_mouse_double_clicked(imgui::MouseButton::Left) {
                return Some(Self {
                    entity,
                    slot,
                    mode: InteractMode::DoubleClick,
                });
            }

            if ui.is_mouse_dragging(imgui::MouseButton::Left) {
                return Some(Self {
                    entity,
                    slot,
                    mode: InteractMode::Drag,
                });
            }
        }
        None
    }
}

fn render_item_button(ui: &imgui::Ui, item: &Item, index: usize) -> bool {
    let words = item.name.split_whitespace();
    // Render first three lettes of each word
    let short_name = words
        .map(|word| word.chars().take(3).collect::<String>())
        .collect::<Vec<_>>()
        .join("\n");

    let background_color = item_rarity_color(&item.rarity);

    let style = ui.push_style_var(imgui::StyleVar::FrameBorderSize(1.0));
    let color = ui.push_style_color(imgui::StyleColor::Border, background_color);

    let clicked = ui.button_with_size(format!("{}##{}", short_name, index), [30.0, 30.0]);

    style.pop();
    color.pop();

    clicked
}

/// Opens the item's menu on right-click and renders it. Only returns the choice;
/// acting on it needs the `EngineState` mutably, which rendering doesn't have.
fn render_item_menu(
    ui: &imgui::Ui,
    popup_id: &str,
    interaction: Option<&InteractEvent>,
    choices: &[ItemMenuChoice],
) -> Option<ItemMenuChoice> {
    if let Some(InteractEvent {
        mode: InteractMode::RightClick,
        ..
    }) = interaction
    {
        ui.open_popup(popup_id);
    }

    let _popup = ui.begin_popup(popup_id)?;
    // Every choice is rendered, even after one is clicked
    choices
        .iter()
        .copied()
        .filter(|choice| {
            let label = match choice {
                ItemMenuChoice::Equip => "Equip",
                ItemMenuChoice::Unequip => "Unequip",
                ItemMenuChoice::Drop => "Drop",
            };
            ui.selectable(label)
        })
        .last()
}

static INVENTORY_ITEMS_PER_ROW: usize = 8;

pub fn render_inventory(ui: &imgui::Ui, world: &World, entity: Entity) -> Option<InteractEvent> {
    ui.separator_with_text("Inventory");

    let inventory = systems::helpers::get_component::<Inventory>(world, entity);
    inventory.money().render(ui);

    let mut event = None;
    let items = inventory.items();
    let rows = (items.len() + INVENTORY_ITEMS_PER_ROW) / INVENTORY_ITEMS_PER_ROW;
    let total_items = rows * INVENTORY_ITEMS_PER_ROW;
    for i in 0..total_items {
        let slot = ContainerSlot::Inventory(i);

        if i < items.len()
            && let Some(item) = ItemsRegistry::get(&items[i])
        {
            let item_name = item.item().name.clone();
            if render_item_button(ui, item.item(), i) {
                // Handle item click (don't think we need to do anything here)
                debug!("Clicked on item: {}", item_name);
            }

            if ui.is_item_hovered() {
                ui.tooltip(|| {
                    item.render_with_context(ui, (world, entity));
                });
            }

            let interaction = InteractEvent::from_ui(ui, entity, slot.clone());
            let choices = if item.is_equippable() {
                &[ItemMenuChoice::Equip, ItemMenuChoice::Drop][..]
            } else {
                &[ItemMenuChoice::Drop][..]
            };
            let choice = render_item_menu(
                ui,
                &format!("item_menu##inventory{}", i),
                interaction.as_ref(),
                choices,
            );

            if event.is_none() {
                event = choice
                    .map(|choice| InteractEvent {
                        entity,
                        slot,
                        mode: InteractMode::Menu(choice),
                    })
                    .or(interaction);
            }
        } else {
            // Render empty button for unused slots
            ui.button_with_size(format!("##{}", i), [30.0, 30.0]);

            if event.is_none() {
                event = InteractEvent::from_ui(ui, entity, slot);
            }
        }

        if (i + 1) % INVENTORY_ITEMS_PER_ROW != 0 && i + 1 < total_items {
            ui.same_line();
        }
    }

    event
}

pub fn render_loadout(ui: &imgui::Ui, world: &World, entity: Entity) -> Option<InteractEvent> {
    let loadout = systems::loadout::loadout(world, entity);
    let mut event = None;

    if let Some(table) = table_with_columns!(ui, "Loadout", "Slot", "Item") {
        for (i, slot) in EquipmentSlot::iter().enumerate() {
            // Slot column
            ui.table_next_column();
            ui.text(slot.to_string());
            // Item column
            ui.table_next_column();
            let item = loadout.item_in_slot(&slot);
            if let Some(item) = item
                && let Some(item) = ItemsRegistry::get(item)
            {
                if render_item_button(ui, item.item(), i) {
                    // Handle item click (don't think we need to do anything here)
                    debug!("Clicked on loadout item: {}", item.item().name);
                }

                if ui.is_item_hovered() {
                    ui.tooltip(|| {
                        item.render_with_context(ui, (world, entity));
                    });
                }

                let interaction =
                    InteractEvent::from_ui(ui, entity, ContainerSlot::Loadout(slot.clone()));
                let choice = render_item_menu(
                    ui,
                    &format!("item_menu##loadout{}", slot),
                    interaction.as_ref(),
                    &[ItemMenuChoice::Unequip, ItemMenuChoice::Drop],
                );

                if event.is_none() {
                    event = choice
                        .map(|choice| InteractEvent {
                            entity,
                            slot: ContainerSlot::Loadout(slot),
                            mode: InteractMode::Menu(choice),
                        })
                        .or(interaction);
                }
            } else {
                // Render empty button for unused slots
                ui.button_with_size(format!("##{}", slot), [30.0, 30.0]);
            }
        }

        table.end();
    } else {
        ui.text("No loadout available.");
    }

    event
}

pub fn render_loadout_inventory(
    ui: &imgui::Ui,
    engine_state: &EngineState,
    entity: Entity,
    commands: &mut Vec<Command>,
) {
    if let Some(event) = render_loadout(ui, &engine_state.world, entity) {
        // Handle loadout interaction event
        debug!("Loadout interaction: {:?}", event);

        let ContainerSlot::Loadout(slot) = event.slot else {
            return;
        };

        let loadout = systems::loadout::loadout(&engine_state.world, entity);

        if let Some(expected) = loadout.item_in_slot(&slot) {
            match event.mode {
                InteractMode::RightClick => {
                    // Handle right-click on loadout item
                    debug!("Right-clicked on loadout item: {:?}", event.slot);
                }

                InteractMode::DoubleClick | InteractMode::Menu(ItemMenuChoice::Unequip) => {
                    debug!("Unequipping loadout item: {:?}", event.slot);
                    commands.push(Command::Inventory(InventoryCommand::Unequip {
                        entity,
                        slot: slot.clone(),
                        expected: expected.clone(),
                    }));
                }

                InteractMode::Menu(ItemMenuChoice::Drop) => {
                    debug!("Dropping loadout item: {:?}", event.slot);
                    commands.push(Command::Inventory(InventoryCommand::Drop {
                        entity,
                        item: ItemLocation::Equipped(slot),
                        expected: expected.clone(),
                    }));
                }

                InteractMode::Menu(ItemMenuChoice::Equip) => {
                    error!("Can't equip an item that's already equipped: {:?}", slot);
                }

                InteractMode::Drag => {
                    // Handle drag on loadout item
                    debug!("Dragging loadout item: {:?}", event.slot);
                }
            }
        } else {
            debug!("No item found in loadout slot: {:?}", slot);
        }
    }

    if let Some(event) = render_inventory(ui, &engine_state.world, entity) {
        // Handle inventory interaction event
        debug!("Inventory interaction: {:?}", event);

        let ContainerSlot::Inventory(index) = event.slot else {
            return;
        };

        let item = systems::helpers::get_component::<Inventory>(&engine_state.world, entity)
            .items()
            .get(index)
            .cloned();

        if let Some(item) = item {
            match event.mode {
                InteractMode::RightClick => {
                    // Handle right-click on inventory item
                    debug!("Right-clicked on inventory item: {:?}", item);
                }

                InteractMode::DoubleClick | InteractMode::Menu(ItemMenuChoice::Equip) => {
                    debug!("Equipping inventory item: {:?}", item);
                    commands.push(Command::Inventory(InventoryCommand::Equip {
                        entity,
                        item: InventoryItemIdentifier::Index(index),
                        expected: item.clone(),
                    }));
                }

                InteractMode::Menu(ItemMenuChoice::Drop) => {
                    debug!("Dropping inventory item: {:?}", item);
                    commands.push(Command::Inventory(InventoryCommand::Drop {
                        entity,
                        item: ItemLocation::Inventory(InventoryItemIdentifier::Index(index)),
                        expected: item.clone(),
                    }));
                }

                InteractMode::Menu(ItemMenuChoice::Unequip) => {
                    error!("Can't unequip an item from the inventory: {:?}", item);
                }

                InteractMode::Drag => {
                    // Handle drag on inventory item
                    debug!("Dragging inventory item: {:?}", item);
                }
            }
        } else {
            match event.mode {
                InteractMode::RightClick => {
                    debug!("Right-clicked on empty inventory slot: {:?}", index);
                    ui.open_popup("spawn_item_popup");
                }
                InteractMode::DoubleClick => {
                    debug!("Double-clicked on empty inventory slot: {:?}", index);
                }
                InteractMode::Drag => {
                    debug!("Dragging empty inventory slot: {:?}", index);
                }
                InteractMode::Menu(choice) => {
                    error!("Empty inventory slots have no menu, got {:?}", choice);
                }
            }
        }
    }

    ui.popup("spawn_item_popup", || {
        let items = ItemsRegistry::keys().collect::<Vec<_>>();

        let strings = items
            .iter()
            .map(|item| item.to_string())
            .collect::<Vec<_>>();

        if let Some(selected_item) = render_uniform_buttons(ui, strings) {
            debug!("Giving entity {:?} item {:?}", entity, items[selected_item]);
            commands.push(Command::Debug(DebugCommand::GiveItem {
                entity,
                item: items[selected_item].clone(),
            }));
            ui.close_current_popup();
        }
    });
}

fn unequip(engine_state: &mut EngineState, entity: Entity, slot: &EquipmentSlot) {
    match systems::inventory::unequip(engine_state, entity, slot) {
        Ok(()) => info!("Unequipped item from slot: {:?}", slot),
        Err(err) => error!("Failed to unequip item: {:?}", err),
    }
}

fn drop_item(engine_state: &mut EngineState, entity: Entity, location: ItemLocation) {
    match systems::inventory::drop_item(engine_state, entity, &location) {
        Ok(dropped) => info!("Dropped {:?} from {:?}", dropped, location),
        Err(err) => error!("Failed to drop item: {:?}", err),
    }
}

impl ImguiRenderableWithContext<(&World, Entity)> for ItemInstance {
    fn render_with_context(&self, ui: &imgui::Ui, context: (&World, Entity)) {
        match self {
            ItemInstance::Weapon(weapon) => {
                weapon.render_with_context(ui, context);
            }
            ItemInstance::Armor(armor) => {
                armor.render_with_context(ui, context);
            }
            ItemInstance::Shield(shield) => {
                shield.render(ui);
            }
            _ => {
                ui.text("Placeholder tooltip :^)");
            }
        }
    }
}
