use hecs::{Entity, World};

use crate::{components::ai::ControlledBy, engine::command::PlayerId};

/// The player who gets to command the entity right now, if any
// TODO: Effects like mind control should take precedence over `ControlledBy` here
pub fn controller(world: &World, entity: Entity) -> Option<PlayerId> {
    world
        .get::<&ControlledBy>(entity)
        .ok()
        .map(|controlled_by| controlled_by.0)
}
