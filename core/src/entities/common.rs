use hecs::{DynamicBundle, Entity};
use parry3d::na::Point3;
use serde::{Deserialize, Serialize};

use crate::{
    engine::engine_state::EngineState,
    entities::{
        creature::{CharacterTemplate, MonsterTemplate, MonsterTemplateError},
        item::WorldItemTemplate,
    },
    systems::{self, geometry::Pose, level_up::session::ApplyLevelUpError, time::RestKind},
};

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

/// The entities a command may spawn. Projectiles are deliberately missing: they
/// only ever come out of an action's execution.
///
/// Creatures are put on the ground below `pose` and start fully rested.
// TODO: Pose could also be a field on the templates?
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum SpawnTemplate {
    Character {
        template: CharacterTemplate,
        pose: Pose,
    },
    Monster {
        template: MonsterTemplate,
        pose: Pose,
    },
    WorldItem(WorldItemTemplate),
}

#[derive(Debug)]
pub enum SpawnError {
    Character(ApplyLevelUpError),
    Monster(MonsterTemplateError),
}

impl EntityTemplate for SpawnTemplate {
    type TemplateError = SpawnError;

    fn spawn(
        &self,
        engine_state: &mut EngineState,
        id: Option<Entity>,
    ) -> Result<Entity, Self::TemplateError> {
        match self {
            SpawnTemplate::Character { template, pose } => {
                let entity = template
                    .spawn(engine_state, id)
                    .map_err(SpawnError::Character)?;
                place_creature(engine_state, entity, pose);
                Ok(entity)
            }
            SpawnTemplate::Monster { template, pose } => {
                let entity = template
                    .spawn(engine_state, id)
                    .map_err(SpawnError::Monster)?;
                place_creature(engine_state, entity, pose);
                Ok(entity)
            }
            SpawnTemplate::WorldItem(template) => template
                .spawn(engine_state, id)
                .map_err(|never| match never {}),
        }
    }
}

fn place_creature(engine_state: &mut EngineState, entity: Entity, pose: &Pose) {
    *systems::helpers::get_component_mut::<Pose>(&mut engine_state.world, entity) = *pose;
    systems::geometry::teleport_to_ground(
        &mut engine_state.world,
        &engine_state.geometry,
        entity,
        &Point3::from(pose.translation.vector),
    );
    systems::time::on_rest_end(engine_state, &[entity], &RestKind::Long, None);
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
