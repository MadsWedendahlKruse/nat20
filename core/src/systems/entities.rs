use hecs::Entity;
use serde::{Deserialize, Serialize};

use crate::{
    components::effects::effect_manager::EffectManager,
    engine::{engine_state::EngineState, event::ListenerSource},
    entities::{
        common::EntityUpdater,
        creature::{CharacterUpdater, MonsterUpdater},
        item::WorldItemUpdater,
        projectile::ProjectileUpdater,
        zone::{self, ZoneInstance, ZoneUpdater},
    },
    systems,
};

/// The different kinds of entities that can exist in the world.
///
/// Primarily used to differentiate between them, as well as defining how they should
/// be updated each tick (see [`self::update`]). Note that the order of the variants
/// is important, as it defines the order in which they will be updated, e.g. projectiles
/// are updated before creatures, so that they can hit them in the same tick.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum EntityKind {
    Projectile,
    WorldItem,
    Character,
    Monster,
    Zone,
}

impl EntityKind {
    pub fn is_creature(&self) -> bool {
        matches!(self, EntityKind::Character | EntityKind::Monster)
    }

    pub fn updater(&self) -> &'static dyn EntityUpdater {
        match self {
            EntityKind::Projectile => &ProjectileUpdater,
            EntityKind::WorldItem => &WorldItemUpdater,
            EntityKind::Character => &CharacterUpdater,
            EntityKind::Monster => &MonsterUpdater,
            EntityKind::Zone => &ZoneUpdater,
        }
    }
}

pub fn update(engine_state: &mut EngineState, delta_time: f32) {
    for (entity, kind) in get_entities_to_update(engine_state) {
        // An earlier update can have despawned it
        if engine_state.world.contains(entity) {
            kind.updater().update(engine_state, delta_time, entity);
        }
    }
}

fn get_entities_to_update(engine_state: &EngineState) -> Vec<(Entity, EntityKind)> {
    let mut entities = engine_state
        .world
        .query::<&EntityKind>()
        .iter()
        .filter_map(|(entity, kind)| {
            if kind.updater().should_update(engine_state, entity) {
                Some((entity, *kind))
            } else {
                None
            }
        })
        .collect::<Vec<_>>();

    entities.sort_by_key(|(_, kind)| *kind);

    entities
}

/// Listeners are closures, so an entity that wasn't spawned but loaded or restored needs
/// its listeners registered again
pub fn register_listeners(engine_state: &mut EngineState, entity: Entity) {
    if engine_state.world.get::<&EffectManager>(entity).is_ok() {
        systems::effects::register_all_end_conditions(engine_state, entity);
    }
    if engine_state.world.get::<&ZoneInstance>(entity).is_ok() {
        zone::register_listener(engine_state, entity);
    }
}

pub fn unregister_listeners(engine_state: &mut EngineState, entity: Entity) {
    systems::effects::unregister_all_end_conditions(engine_state, entity);
    engine_state
        .event_dispatcher
        .remove_listeners_by_source(&ListenerSource::Entity(entity));
}

pub fn should_update(engine_state: &EngineState, entity: Entity) -> bool {
    if let Ok(kind) = engine_state.world.get::<&EntityKind>(entity) {
        return kind.updater().should_update(engine_state, entity);
    }
    false
}
