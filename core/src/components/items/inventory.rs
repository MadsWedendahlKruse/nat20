use hecs::{Entity, World};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

use crate::{
    components::{
        actions::action::{ActionMap, ActionProvider},
        id::{EffectId, IdProvider, ItemId},
        items::{
            equipment::{
                armor::{Armor, Shield},
                equipment::EquipmentItem,
                slots::{EquipmentSlot, SlotProvider},
                weapon::Weapon,
            },
            item::Item,
            money::{MonetaryValue, MonetaryValueError},
        },
    },
    registry::registry::rules,
    systems,
};

#[derive(Debug, Clone, PartialEq, Deserialize, JsonSchema)]
#[serde(untagged)]
pub enum ItemInstance {
    Item(Item),
    Armor(Armor),
    Shield(Shield),
    Weapon(Weapon),
    Equipment(EquipmentItem),
}

impl ItemInstance {
    pub fn is_equippable(&self) -> bool {
        matches!(
            self,
            ItemInstance::Armor(_)
                | ItemInstance::Shield(_)
                | ItemInstance::Weapon(_)
                | ItemInstance::Equipment(_)
        )
    }

    pub fn effects(&self) -> &[EffectId] {
        match self {
            ItemInstance::Armor(armor) => armor.effects(),
            ItemInstance::Shield(shield) => &shield.effects,
            ItemInstance::Weapon(weapon) => weapon.effects(),
            ItemInstance::Equipment(equipment) => &equipment.effects,
            _ => &[],
        }
    }
}

impl SlotProvider for ItemInstance {
    fn valid_slots(&self) -> &'static [EquipmentSlot] {
        match self {
            ItemInstance::Armor(armor) => armor.valid_slots(),
            ItemInstance::Shield(shield) => shield.valid_slots(),
            ItemInstance::Weapon(weapon) => weapon.valid_slots(),
            ItemInstance::Equipment(equipment) => equipment.valid_slots(),
            _ => &[],
        }
    }

    fn required_slots(&self) -> &'static [EquipmentSlot] {
        match self {
            ItemInstance::Armor(armor) => armor.required_slots(),
            ItemInstance::Shield(shield) => shield.required_slots(),
            ItemInstance::Weapon(weapon) => weapon.required_slots(),
            ItemInstance::Equipment(equipment) => equipment.required_slots(),
            _ => &[],
        }
    }
}

impl IdProvider for ItemInstance {
    type Id = ItemId;

    fn id(&self) -> &Self::Id {
        match self {
            ItemInstance::Item(item) => &item.id,
            ItemInstance::Armor(armor) => &armor.item.id,
            ItemInstance::Shield(shield) => &shield.item.id,
            ItemInstance::Weapon(weapon) => &weapon.item().id,
            ItemInstance::Equipment(equipment) => &equipment.item.id,
        }
    }
}

pub trait ItemContainer {
    fn item(&self) -> &Item;
}

impl ItemContainer for ItemInstance {
    fn item(&self) -> &Item {
        match self {
            ItemInstance::Item(item) => item,
            ItemInstance::Armor(armor) => &armor.item,
            ItemInstance::Shield(shield) => &shield.item,
            ItemInstance::Weapon(weapon) => weapon.item(),
            ItemInstance::Equipment(equipment) => &equipment.item,
        }
    }
}

macro_rules! impl_into_item_instance {
    ($($ty:ty => $variant:ident),* $(,)?) => {
        $(
            impl From<$ty> for ItemInstance {
                fn from(value: $ty) -> Self {
                    ItemInstance::$variant(value)
                }
            }
        )*
    };
}

impl_into_item_instance! {
    Item => Item,
    Armor => Armor,
    Shield => Shield,
    Weapon => Weapon,
    EquipmentItem => Equipment,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Inventory {
    items: Vec<ItemId>,
    money: MonetaryValue,
}

impl Default for Inventory {
    fn default() -> Self {
        Self::new()
    }
}

impl Inventory {
    pub fn new() -> Self {
        Self {
            items: Vec::new(),
            money: MonetaryValue::new(),
        }
    }

    pub fn add_item(&mut self, item: ItemId) -> usize {
        self.items.push(item);
        self.items.len() - 1
    }

    pub fn remove_item(&mut self, item: InventoryItemIdentifier) -> Vec<ItemId> {
        let mut removed_items = Vec::new();
        match item {
            InventoryItemIdentifier::Id { id, filter } => {
                let indices = self.find_item(&id, &filter);
                for &index in indices.iter().rev() {
                    removed_items.push(self.items.remove(index));
                }
            }
            InventoryItemIdentifier::Index(index) => {
                if index < self.items.len() {
                    removed_items.push(self.items.remove(index));
                }
            }
        }
        removed_items
    }

    pub fn items(&self) -> &[ItemId] {
        &self.items
    }

    pub fn find_item(&self, id: &ItemId, filter: &ItemIdFilter) -> Vec<usize> {
        let mut indices = Vec::new();

        match filter {
            ItemIdFilter::First => {
                if let Some(index) = self.items.iter().position(|item_id| item_id == id) {
                    indices.push(index);
                }
            }
            ItemIdFilter::Last => {
                if let Some(index) = self.items.iter().rposition(|item_id| item_id == id) {
                    indices.push(index);
                }
            }
            ItemIdFilter::All => {
                for (index, item_id) in self.items.iter().enumerate() {
                    if item_id == id {
                        indices.push(index);
                    }
                }
            }
            ItemIdFilter::FirstN(count) => {
                for (index, item_id) in self.items.iter().enumerate() {
                    if item_id == id {
                        indices.push(index);
                        if indices.len() == *count {
                            break;
                        }
                    }
                }
            }
            ItemIdFilter::LastN(count) => {
                for (index, item_id) in self.items.iter().enumerate().rev() {
                    if item_id == id {
                        indices.push(index);
                        if indices.len() == *count {
                            break;
                        }
                    }
                }
                indices.reverse();
            }
        }

        indices
    }

    pub fn money(&self) -> &MonetaryValue {
        &self.money
    }

    pub fn add_money(&mut self, amount: MonetaryValue) {
        for (currency, value) in amount.values.into_iter() {
            self.money.add(currency, value);
        }
    }

    pub fn remove_money(&mut self, amount: MonetaryValue) -> Result<(), MonetaryValueError> {
        for (currency, value) in amount.values.into_iter() {
            self.money.remove(currency, value)?;
        }
        Ok(())
    }
}

impl ActionProvider for Inventory {
    fn actions(&self, _world: &World, _entity: Entity) -> ActionMap {
        let mut action_map = ActionMap::new();
        for action_id in &rules().inventory_actions {
            let Some(action) = systems::actions::get_action(action_id) else {
                continue;
            };
            for context in &action.contexts {
                systems::actions::add_action_to_map(
                    &mut action_map,
                    action_id,
                    context,
                    &action.resource_cost,
                );
            }
        }
        action_map
    }
}

// TODO: Pretty long name?
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum InventoryItemIdentifier {
    Id { id: ItemId, filter: ItemIdFilter },
    Index(usize),
}

impl InventoryItemIdentifier {
    pub fn id(id: ItemId) -> Self {
        Self::Id {
            id,
            filter: ItemIdFilter::default(),
        }
    }
}

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub enum ItemIdFilter {
    #[default]
    First,
    Last,
    All,
    FirstN(usize),
    LastN(usize),
}
