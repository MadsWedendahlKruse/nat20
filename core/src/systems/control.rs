use hecs::{Entity, NoSuchEntity, World};

use crate::{
    components::ownership::OwnedBy,
    engine::{command::PlayerId, engine_state::EngineState},
};

/// The player who gets to command the entity right now. If there is none, it's up to
/// the AI. The host stands in for an owner who isn't connected. This is worked out
/// rather than stored, so there's nothing to restore when someone gets control of
/// their creature back.
// TODO: Effects that take control of a creature (e.g. Dominate Person) should take
// precedence over the owner here
pub fn controller(engine_state: &EngineState, entity: Entity) -> Option<PlayerId> {
    let owner = owner(&engine_state.world, entity)?;
    let session = &engine_state.session;
    if session.players.contains(&owner) {
        Some(owner)
    } else {
        Some(session.host.unwrap_or(owner))
    }
}

/// The player the entity belongs to, no matter who controls it right now
pub fn owner(world: &World, entity: Entity) -> Option<PlayerId> {
    world
        .get::<&OwnedBy>(entity)
        .ok()
        .map(|owned_by| owned_by.0)
}

/// Without an owner the entity is left to the AI
pub fn set_owner(
    world: &mut World,
    entity: Entity,
    player: Option<PlayerId>,
) -> Result<(), NoSuchEntity> {
    match player {
        Some(player) => world.insert_one(entity, OwnedBy(player)),
        None => {
            // Only fails if no one owned it, which is fine
            let _ = world.remove_one::<OwnedBy>(entity);
            world.entity(entity).map(|_| ())
        }
    }
}
