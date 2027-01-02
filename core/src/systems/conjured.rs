use hecs::{Entity, World};

use crate::{
    components::{
        conjured::Conjured,
        health::life_state::LifeState,
        id::EntityIdentifier,
        spells::{concentration::ConcentrationInstance, spellbook::Spellbook},
    },
    engine::engine_state::EngineState,
    systems,
};

/// Who conjured the entity, if anyone did and they're still around
pub fn conjurer(world: &World, entity: Entity) -> Option<Entity> {
    world
        .get::<&Conjured>(entity)
        .ok()?
        .action
        .actor
        .live_entity(world)
}

/// Whether it's time for the entity to disappear. Always false if it wasn't conjured.
pub fn has_ended(world: &World, entity: Entity) -> bool {
    let Ok(conjured) = world.get::<&Conjured>(entity) else {
        return false;
    };
    let Some(conjurer) = conjured.action.actor.live_entity(world) else {
        return true;
    };

    conjured.lifetime.is_expired(world)
        || world
            .get::<&LifeState>(entity)
            .is_ok_and(|life_state| *life_state == LifeState::Dead)
        || systems::spells::requires_concentration(&conjured.action.context)
            && !is_concentrating_on(world, conjurer, entity)
}

fn is_concentrating_on(world: &World, conjurer: Entity, entity: Entity) -> bool {
    let instance = ConcentrationInstance::Entity(EntityIdentifier::from_world(world, entity));
    world.get::<&Spellbook>(conjurer).is_ok_and(|spellbook| {
        spellbook
            .concentration_tracker()
            .instances()
            .contains(&instance)
    })
}

/// Call before despawning it, in case its conjurer was still concentrating on it
pub fn release_concentration(engine_state: &EngineState, entity: Entity) {
    let world = &engine_state.world;
    if let Some(conjurer) = conjurer(world, entity) {
        let instance = ConcentrationInstance::Entity(EntityIdentifier::from_world(world, entity));
        systems::spells::release_concentration(world, conjurer, |concentration| {
            *concentration == instance
        });
    }
}
