use hecs::{Entity, World};

use crate::{
    components::{
        health::hit_points::HitPoints,
        id::{ActionId, ClassId, EffectId, ResourceId},
        level::CharacterLevels,
        resource::{ResourceBudgetKind, ResourceMergePolicy},
    },
    registry::registry::ClassesRegistry,
    systems,
};

pub struct LevelUpGains {
    pub hit_points: HitPoints,
    pub actions: Vec<ActionId>,
    pub effects: Vec<EffectId>,
    pub resources: Vec<(ResourceId, ResourceBudgetKind, ResourceMergePolicy)>,
}

pub fn level_up_gains(
    world: &World,
    entity: Entity,
    class_id: &ClassId,
    level: u8,
) -> LevelUpGains {
    let class = ClassesRegistry::get(class_id).expect("Class should exist in the registry");

    let hit_points = systems::helpers::get_component_clone::<HitPoints>(world, entity);
    let mut effects = class
        .base
        .effects_by_level
        .get(&level)
        .cloned()
        .unwrap_or_default();
    let mut resources = class
        .base
        .resources_by_level
        .get(&level)
        .cloned()
        .unwrap_or_default();
    let mut actions = class
        .base
        .actions_by_level
        .get(&level)
        .cloned()
        .unwrap_or_default();

    if let Some(subclass) =
        systems::helpers::get_component::<CharacterLevels>(world, entity).subclass(class_id)
        && let Some(subclass) = class.subclass(subclass)
    {
        if let Some(subclass_effects) = subclass.base.effects_by_level.get(&level) {
            effects.extend(subclass_effects.clone());
        }
        if let Some(subclass_resources) = subclass.base.resources_by_level.get(&level) {
            resources.extend(subclass_resources.clone());
        }
        if let Some(subclass_actions) = subclass.base.actions_by_level.get(&level) {
            actions.extend(subclass_actions.clone());
        }
    }

    LevelUpGains {
        hit_points,
        actions,
        effects,
        resources,
    }
}
