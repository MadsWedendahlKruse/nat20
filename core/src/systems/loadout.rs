use hecs::{Entity, Ref, World};

use crate::{
    components::{
        ability::AbilityScoreMap,
        actions::{
            action::{ActionAttackKind, ActionContext},
            targeting::TargetingRange,
        },
        damage::DamageRoll,
        id::{EntityIdentifier, ItemId},
        items::{
            equipment::{
                armor::{ArmorClass, ArmorTrainingMap, ArmorType, UnarmoredArmorClass},
                loadout::{Loadout, TryEquipError},
                slots::EquipmentSlot,
                weapon::{MELEE_RANGE_DEFAULT, WeaponProficiencyMap},
            },
            inventory::ItemInstance,
        },
        modifier::{FlatModifiable, ModifierSource},
    },
    engine::{
        engine_state::EngineState,
        event::{Event, EventKind},
    },
    registry::registry::ItemsRegistry,
    systems,
};

/// Panics if the entity can't equip anything, like a monster without `gear`
pub fn loadout(world: &World, entity: Entity) -> Ref<'_, Loadout> {
    systems::helpers::get_component::<Loadout>(world, entity)
}

pub fn loadout_mut(world: &mut World, entity: Entity) -> &mut Loadout {
    systems::helpers::get_component_mut::<Loadout>(world, entity)
}

pub fn equip_in_slot(
    engine_state: &mut EngineState,
    entity: Entity,
    slot: &EquipmentSlot,
    item_id: &ItemId,
) -> Result<Vec<ItemId>, TryEquipError> {
    let unequipped_items =
        loadout_mut(&mut engine_state.world, entity).equip_in_slot(slot, item_id)?;

    update_equipment_effects(engine_state, entity, item_id, unequipped_items)
}

pub fn equip(
    engine_state: &mut EngineState,
    entity: Entity,
    item_id: &ItemId,
) -> Result<Vec<ItemId>, TryEquipError> {
    let unequipped_items = loadout_mut(&mut engine_state.world, entity).equip(item_id)?;

    update_equipment_effects(engine_state, entity, item_id, unequipped_items)
}

fn update_equipment_effects(
    engine_state: &mut EngineState,
    entity: Entity,
    equipped_item_id: &ItemId,
    unequipped_items: Vec<ItemId>,
) -> Result<Vec<ItemId>, TryEquipError> {
    for unequipped_item in &unequipped_items {
        systems::effects::remove_effects_by_source(
            engine_state,
            entity,
            &ModifierSource::Item(unequipped_item.clone()),
        );
        equipment_changed_event(engine_state, entity, unequipped_item.clone(), false);
    }

    if let Some(equipped_item) = ItemsRegistry::get(&equipped_item_id) {
        systems::effects::add_permanent_effects(
            engine_state,
            entity,
            equipped_item.effects(),
            &ModifierSource::Item(equipped_item_id.clone()),
            None,
        );
        equipment_changed_event(engine_state, entity, equipped_item_id.clone(), true);
    }

    Ok(unequipped_items)
}

pub fn unequip(
    engine_state: &mut EngineState,
    entity: Entity,
    slot: &EquipmentSlot,
) -> Option<ItemId> {
    let unequipped_item = loadout_mut(&mut engine_state.world, entity).unequip(slot);
    if let Some(item) = &unequipped_item {
        systems::effects::remove_effects_by_source(
            engine_state,
            entity,
            &ModifierSource::Item(item.clone()),
        );
        equipment_changed_event(engine_state, entity, item.clone(), false);
    }
    unequipped_item
}

fn equipment_changed_event(
    engine_state: &mut EngineState,
    entity: Entity,
    item: ItemId,
    equipped: bool,
) {
    engine_state.process_event(Event::new(EventKind::EquipmentChanged {
        entity: EntityIdentifier::from_world(&engine_state.world, entity),
        item,
        equipped,
    }));
}

/// Also for creatures without a `Loadout`, which are always unarmored
pub fn armor_class(engine_state: &EngineState, entity: Entity) -> ArmorClass {
    let world = &engine_state.world;
    let loadout = world.get::<&Loadout>(entity).ok();

    let mut armor_class = {
        let ability_scores = systems::helpers::get_component::<AbilityScoreMap>(world, entity);
        match loadout.as_ref().and_then(|loadout| loadout.armor()) {
            Some(armor) => armor.armor_class(&ability_scores),
            None => {
                let base = world
                    .get::<&UnarmoredArmorClass>(entity)
                    .map_or_else(|_| UnarmoredArmorClass::default(), |base| *base);
                ArmorClass::unarmored(base, &ability_scores)
            }
        }
    };

    if let Some(shield) = loadout.as_ref().and_then(|loadout| loadout.shield()) {
        armor_class.add_modifier(
            ModifierSource::Item(shield.item.id.clone()),
            shield.armor_class_bonus,
        );
    }

    systems::effects::effects(world, entity).armor_class(engine_state, entity, &mut armor_class);

    armor_class
}

pub fn can_equip(world: &World, entity: Entity, item: &ItemId) -> bool {
    loadout(world, entity).can_equip(item)
}

/// Whether the entity knows how to use the item, as opposed to whether there's room
/// for it (`can_equip`). Nothing stops them from equipping it anyway.
pub fn is_proficient_with(world: &World, entity: Entity, item: &ItemId) -> bool {
    match ItemsRegistry::get(item) {
        Some(ItemInstance::Armor(armor)) => {
            armor.armor_type == ArmorType::Clothing
                || systems::helpers::get_component::<ArmorTrainingMap>(world, entity)
                    .is_proficient(&armor.armor_type)
        }
        Some(ItemInstance::Shield(_)) => {
            systems::helpers::get_component::<ArmorTrainingMap>(world, entity)
                .is_proficient(&ArmorType::Shield)
        }
        Some(ItemInstance::Weapon(weapon)) => {
            systems::helpers::get_component::<WeaponProficiencyMap>(world, entity)
                .is_proficient(weapon.category())
        }
        Some(ItemInstance::Equipment(_)) => true,
        Some(ItemInstance::Item(_)) | None => false,
    }
}

pub fn weapon_damage_roll(world: &World, entity: Entity, slot: &EquipmentSlot) -> DamageRoll {
    loadout(world, entity).weapon_damage_roll(world, entity, slot)
}

pub fn attack_damage_roll(world: &World, entity: Entity, context: &ActionContext) -> DamageRoll {
    loadout(world, entity).damage_roll_from_context(world, entity, context)
}

pub fn attack_targeting_range(
    world: &World,
    entity: Entity,
    context: &ActionContext,
) -> TargetingRange {
    let loadout = loadout(world, entity);
    let attack = context
        .attack
        .as_ref()
        .expect("Attack targeting requires an attack context");

    match attack.kind {
        ActionAttackKind::MeleeWeapon | ActionAttackKind::RangedWeapon => {
            loadout.context_weapon(context).range().clone()
        }
        ActionAttackKind::Unarmed => MELEE_RANGE_DEFAULT.clone(),
    }
}
