use std::collections::HashMap;

use hecs::{Entity, World};
use serde::{Deserialize, Serialize};
use serde_with::serde_as;

use crate::components::id::{EntityIdentifier, EntityUid, Name};

/// Hands out `EntityUid`s and remembers the names of despawned entities, so
/// events about them can still be rendered. Saved with the event log that
/// refers to them.
#[serde_as]
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct EntityCensus {
    next_uid: u64,
    #[serde_as(as = "Vec<(_, _)>")]
    departed: HashMap<EntityUid, Name>,
}

impl EntityCensus {
    pub fn next_uid(&mut self) -> EntityUid {
        let uid = EntityUid(self.next_uid);
        self.next_uid += 1;
        uid
    }

    /// Call before despawning `entity`
    pub fn record_departure(&mut self, world: &World, entity: Entity) {
        let Ok(uid) = world.get::<&EntityUid>(entity).map(|uid| *uid) else {
            return;
        };
        self.departed.insert(uid, display_name(world, entity));
    }

    pub fn name(&self, world: &World, identifier: &EntityIdentifier) -> Name {
        let alive = world
            .get::<&EntityUid>(identifier.id())
            .is_ok_and(|uid| *uid == identifier.uid());
        if alive {
            return display_name(world, identifier.id());
        }
        self.departed
            .get(&identifier.uid())
            .cloned()
            .unwrap_or_else(|| Name::new(format!("Unknown entity {}", identifier.uid())))
    }
}

fn display_name(world: &World, entity: Entity) -> Name {
    world
        .get::<&Name>(entity)
        .map(|name| (*name).clone())
        .unwrap_or_else(|_| Name::new("Unnamed Entity"))
}
