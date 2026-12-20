use hecs::{Entity, World};

use crate::{components::ownership::OwnedBy, engine::command::PlayerId};

/// The player who gets to command the entity right now. If there is none, it's up to
/// the AI. This is worked out rather than stored, so there's nothing to restore when
/// someone gets control of their creature back.
// TODO: Effects that take control of a creature (e.g. Dominate Person) should take
// precedence over the owner here
pub fn controller(world: &World, entity: Entity) -> Option<PlayerId> {
    owner(world, entity)
}

/// The player the entity belongs to, no matter who controls it right now
pub fn owner(world: &World, entity: Entity) -> Option<PlayerId> {
    world
        .get::<&OwnedBy>(entity)
        .ok()
        .map(|owned_by| owned_by.0)
}
