use hecs::{DynamicBundle, Entity};

use crate::engine::engine_state::EngineState;

pub trait EntityUpdater {
    fn should_update(&self, engine_state: &EngineState, entity: Entity) -> bool;
    fn update(&self, engine_state: &mut EngineState, delta_time: f32, entity: Entity);
}

pub trait EntityTemplate {
    type TemplateError;

    fn spawn(
        &self,
        engine_state: &mut EngineState,
        id: Option<Entity>,
    ) -> Result<Entity, Self::TemplateError>;
}

/// Spawns a new entity, which always gets a new `EntityUid`, even if `bundle` is a
/// snapshot carrying another one. To put an entity back as it was (same uid), use
/// `world.spawn_at` with its snapshot instead.
pub fn spawn_bundle(
    engine_state: &mut EngineState,
    bundle: impl DynamicBundle,
    entity: Option<Entity>,
) -> Entity {
    let entity = if let Some(entity) = entity {
        engine_state.world.spawn_at(entity, bundle);
        entity
    } else {
        engine_state.world.spawn(bundle)
    };
    let uid = engine_state.entity_census.next_uid();
    engine_state
        .world
        .insert_one(entity, uid)
        .expect("Entity was just spawned");
    entity
}
