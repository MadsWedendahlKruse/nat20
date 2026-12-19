use std::convert::Infallible;

use hecs::{Bundle, Entity};
use parry3d::na::Point3;
use serde::{Deserialize, Serialize};

use crate::{
    components::id::ItemId,
    engine::engine_state::EngineState,
    entities::{
        self,
        common::{EntityTemplate, EntityUpdater},
    },
    systems::{self, entities::EntityKind, geometry::Pose},
};

/// An item lying in the world, e.g. a dropped or thrown weapon
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct WorldItem {
    pub item: ItemId,
}

#[derive(Bundle, Debug, Clone)]
pub struct WorldItemBundle {
    entity_kind: EntityKind,
    pose: Pose,
    world_item: WorldItem,
}

pub struct WorldItemUpdater;

impl EntityUpdater for WorldItemUpdater {
    fn should_update(&self, _engine_state: &EngineState, _entity: Entity) -> bool {
        false
    }

    fn update(&self, _engine_state: &mut EngineState, _delta_time: f32, _entity: Entity) {}
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WorldItemTemplate {
    pub item: ItemId,
    /// Dropped onto the ground below this point (or left here if there is none)
    pub position: Point3<f32>,
}

impl EntityTemplate for WorldItemTemplate {
    type TemplateError = Infallible;

    fn spawn(
        &self,
        engine_state: &mut EngineState,
        id: Option<Entity>,
    ) -> Result<Entity, Self::TemplateError> {
        let position = systems::geometry::ground_position(&engine_state.geometry, &self.position)
            .unwrap_or(self.position);

        Ok(entities::common::spawn_bundle(
            engine_state,
            WorldItemBundle {
                entity_kind: EntityKind::WorldItem,
                pose: Pose::translation(position.x, position.y, position.z),
                world_item: WorldItem {
                    item: self.item.clone(),
                },
            },
            id,
        ))
    }
}
