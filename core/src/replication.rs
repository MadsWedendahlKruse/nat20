//! Keeps a copy of an `EngineState` (a replica) up to date by sending only what
//! changed. A replica starts out empty or from a [`Snapshot`]. It's never `update()`d,
//! the only thing that writes to it is [`Changes::apply`], and the client smoothing the
//! poses in between.

use std::{
    collections::{HashMap, HashSet, hash_map::DefaultHasher},
    hash::Hasher,
    io::{self, Write},
};

use hecs::{Entity, EntityBuilder};
use serde::{Deserialize, Serialize};
use serde_json::Serializer;

use crate::{
    components::id::{EntityUid, Name},
    engine::{
        encounter::{Encounter, EncounterId},
        engine_state::EngineState,
        event::Event,
        prompt::PromptManager,
        session::Session,
    },
    persistence::{
        self,
        engine::EngineLoadBlocker,
        world::{SavedComponent, SavedComponentKey, transient_components},
    },
    systems::entities::EntityKind,
};

/// What's different from the last time, or everything if there was no last time
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct Changes {
    pub despawned: Vec<Entity>,
    /// An entity the replica doesn't have yet is spawned
    pub updated: Vec<(Entity, Vec<SavedComponent>)>,
    pub removed: Vec<(Entity, Vec<SavedComponentKey>)>,
    /// So events about entities that are gone can still name them, including those
    /// that came and went between two `Changes`
    pub departed: Vec<(EntityUid, Name)>,
    pub encounters: Option<HashMap<EncounterId, Encounter>>,
    pub prompts: Option<PromptManager>,
    pub session: Option<Session>,
    /// Without their `children`: the event log adds an event to its parent when it's
    /// pushed, so a replica ends up with the same ones
    pub events: Vec<Event>,
}

impl Changes {
    pub fn is_empty(&self) -> bool {
        // So a new field can't be forgotten here
        let Self {
            despawned,
            updated,
            removed,
            departed,
            encounters,
            prompts,
            session,
            events,
        } = self;
        despawned.is_empty()
            && updated.is_empty()
            && removed.is_empty()
            && departed.is_empty()
            && encounters.is_none()
            && prompts.is_none()
            && session.is_none()
            && events.is_empty()
    }

    /// Has to be called on every `Changes` in the order they were made, starting from
    /// an empty engine state or the `Snapshot` that was taken with the previous one
    pub fn apply(self, replica: &mut EngineState) {
        let world = &mut replica.world;

        for entity in self.despawned {
            world
                .despawn(entity)
                .unwrap_or_else(|_| panic!("Replica is out of sync, it has no {entity:?}"));
        }

        for (entity, components) in self.updated {
            if world.contains(entity) {
                for component in components {
                    component.insert(world, entity).expect("just checked");
                }
            } else {
                let mut builder = EntityBuilder::new();
                for component in components {
                    component.add_to(&mut builder);
                }
                if let Some(transient) = transient_components(builder.get::<&EntityKind>()) {
                    builder.add_bundle(transient);
                }
                world.spawn_at(entity, builder.build());
            }
        }

        for (entity, keys) in self.removed {
            for key in keys {
                key.remove(world, entity);
            }
        }

        replica.entity_census.add_departed(self.departed);
        if let Some(encounters) = self.encounters {
            replica.encounters = encounters;
        }
        if let Some(prompts) = self.prompts {
            replica.prompts = prompts;
        }
        if let Some(session) = self.session {
            replica.session = session;
        }
        for event in self.events {
            replica.event_log.push(event);
        }
    }
}

/// Remembers what was sent already. Belongs to one `EngineState`, so if that's
/// replaced (e.g. by loading a save) it takes a new one, and new replicas.
#[derive(Debug, Default)]
pub struct Replicator {
    components: HashMap<Entity, HashMap<SavedComponentKey, u64>>,
    departed: HashSet<EntityUid>,
    encounters: Option<u64>,
    prompts: Option<u64>,
    session: Option<u64>,
    events: usize,
}

impl Replicator {
    /// Everything that changed since the last call. The first time that's everything
    /// there is.
    pub fn changes(&mut self, engine_state: &EngineState) -> Changes {
        let mut changes = Changes::default();

        self.components.retain(|entity, _| {
            let exists = engine_state.world.contains(*entity);
            if !exists {
                changes.despawned.push(*entity);
            }
            exists
        });

        for entity_ref in engine_state.world.iter() {
            let entity = entity_ref.entity();
            let is_new = !self.components.contains_key(&entity);
            let sent = self.components.entry(entity).or_default();
            let mut updated = Vec::new();
            let mut removed = Vec::new();

            for key in SavedComponentKey::ALL {
                match hash(|serializer| key.serialize_from(entity_ref, serializer)) {
                    Some(hash) => {
                        if sent.insert(*key, hash) != Some(hash) {
                            updated.extend(key.get(entity_ref));
                        }
                    }
                    None => {
                        if sent.remove(key).is_some() {
                            removed.push(*key);
                        }
                    }
                }
            }

            if is_new || !updated.is_empty() {
                changes.updated.push((entity, updated));
            }
            if !removed.is_empty() {
                changes.removed.push((entity, removed));
            }
        }

        for (uid, name) in engine_state.entity_census.departed() {
            if self.departed.insert(*uid) {
                changes.departed.push((*uid, name.clone()));
            }
        }

        if has_changed(&mut self.encounters, &engine_state.encounters) {
            changes.encounters = Some(engine_state.encounters.clone());
        }
        if has_changed(&mut self.prompts, &engine_state.prompts) {
            changes.prompts = Some(engine_state.prompts.clone());
        }
        if has_changed(&mut self.session, &engine_state.session) {
            changes.session = Some(engine_state.session.clone());
        }

        let events = &engine_state.event_log.events;
        changes.events = events[self.events..]
            .iter()
            .map(|event| Event {
                // EventLog::push automatically sets children, so we clear it here
                // to avoid duplicating children when reconstructing the event log
                // See `Changes::events`
                children: Vec::new(),
                ..event.clone()
            })
            .collect();
        self.events = events.len();

        changes
    }

    /// The changes are for the existing replicas, the snapshot is for new ones. From
    /// then on they all need the same changes, which only works if both are from the
    /// same moment.
    pub fn changes_and_snapshot(&mut self, engine_state: &EngineState) -> (Changes, Snapshot) {
        let changes = self.changes(engine_state);
        let snapshot = Snapshot {
            world: persistence::engine::serialize_unchecked(engine_state)
                .expect("everything in the engine state can be serialized"),
            session: engine_state.session.clone(),
        };
        (changes, snapshot)
    }
}

/// Everything there is at some moment, which can be in the middle of an action. That
/// action can't be resumed, so this is not a save, but a replica doesn't have to.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Snapshot {
    /// In the save format
    world: String,
    session: Session,
}

impl Snapshot {
    pub fn into_replica(self) -> Result<EngineState, EngineLoadBlocker> {
        let mut replica = persistence::engine::load_unchecked(&self.world)?;
        replica.session = self.session;
        Ok(replica)
    }
}

fn has_changed(sent: &mut Option<u64>, value: &impl Serialize) -> bool {
    let hash = hash(|serializer| Some(value.serialize(serializer)));
    let changed = *sent != hash;
    *sent = hash;
    changed
}

/// Maps and sets have a random order, but an untouched one keeps it. So this can tell
/// two equal values apart, which only means that one is sent again for nothing.
fn hash(
    serialize: impl FnOnce(&mut Serializer<HashWriter>) -> Option<serde_json::Result<()>>,
) -> Option<u64> {
    let mut serializer = Serializer::new(HashWriter(DefaultHasher::new()));
    serialize(&mut serializer)?.expect("everything that's replicated can be serialized");
    Some(serializer.into_inner().0.finish())
}

struct HashWriter(DefaultHasher);

impl Write for HashWriter {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        self.0.write(bytes);
        Ok(bytes.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}
