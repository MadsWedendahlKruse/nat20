use std::{collections::BTreeSet, convert::Infallible, mem, ops::Deref, sync::Arc};

use hecs::{Bundle, Entity, World};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use tracing::debug;

use crate::{
    components::{
        actions::{
            action::{ActionContext, ActionPhaseSpec},
            execution::{ActionExecutor, Executing, PhaseState},
            targeting::{AreaShape, EntityFilter, TargetInstance},
        },
        id::{EntityIdentifier, IdProvider, ZoneId},
        time::{Lifetime, TimeDuration, TurnBoundary},
    },
    engine::{
        action_prompt::ActionData,
        engine_state::EngineState,
        event::{
            CallbackResult, Event, EventCallback, EventFilter, EventKind, EventKindTag,
            EventListener, EventScope, ListenerSource,
        },
    },
    entities::{
        self,
        common::{EntityTemplate, EntityUpdater},
    },
    registry::registry::ZonesRegistry,
    systems::{
        self,
        entities::EntityKind,
        geometry::{Pose, ShapeTransform},
    },
};

pub type ShapeFunction = dyn Fn(&World, Entity, &ActionContext) -> AreaShape + Send + Sync;

pub struct Zone {
    pub id: ZoneId,
    pub shape: Arc<ShapeFunction>,
    pub allowed_entities: Vec<EntityFilter>,
    pub trigger: ActionPhaseSpec,
    /// Which events trigger the zone, if their actor is inside. However many of them
    /// happen, a creature only triggers it once per turn.
    pub trigger_events: Vec<EventKindTag>,
}

impl IdProvider for Zone {
    type Id = ZoneId;

    fn id(&self) -> &Self::Id {
        &self.id
    }
}

/// What a zone is, which doesn't change after it's spawned. Where it is and who's in it
/// are components of their own.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ZoneInstance {
    pub(crate) id: ZoneId,
    /// The cast that created the zone, so its actor is the zone's owner. The trigger is
    /// executed as part of it, which is where it gets e.g. the spell save DC and slot
    /// level from.
    action: ActionData,
    /// `None`: stays where it was created
    follows: Option<EntityIdentifier>,
    /// Follows its owner's clock
    lifetime: Lifetime,
}

impl ZoneInstance {
    pub(crate) fn owner(&self) -> Entity {
        self.action.actor.id()
    }
}

/// Every creature inside the zone, whether the zone affects them or not. Otherwise e.g.
/// being revived in there would look like entering it.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
pub struct ZoneOccupants(BTreeSet<Entity>);

impl Deref for ZoneOccupants {
    type Target = BTreeSet<Entity>;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct ZoneTriggers {
    /// Who the zone still has to deal with, once it's done waiting for reactions to the
    /// last trigger
    queue: Vec<EntityIdentifier>,
    /// Who has already triggered the zone on the current turn
    triggered: Vec<EntityIdentifier>,
}

/// The area a zone covers. Not part of [`systems::geometry::get_shape`], since zones
/// shouldn't e.g. block line of sight.
pub fn get_zone_shape(world: &World, entity: Entity) -> Option<ShapeTransform> {
    let instance = world.get::<&ZoneInstance>(entity).ok()?;
    let pose = world.get::<&Pose>(entity).ok()?;
    let zone = ZonesRegistry::get(&instance.id)?;

    // An emanation starts at the edge of the creature it follows
    let center = instance
        .follows
        .as_ref()
        .and_then(|followed| followed.live_entity(world))
        .unwrap_or(instance.owner());
    systems::geometry::get_shape(world, center)?;

    let shape = (zone.shape)(world, instance.owner(), &instance.action.context);
    // TODO: Cones and lines also need a direction
    Some(shape.parry3d_shape(world, center, false, &pose.translation.vector.into()))
}

#[derive(Bundle, Debug, Clone)]
pub struct ZoneBundle {
    entity_kind: EntityKind,
    zone: ZoneInstance,
    pose: Pose,
    occupants: ZoneOccupants,
    triggers: ZoneTriggers,
    /// To execute the zone's trigger on behalf of its owner
    action_executor: ActionExecutor,
}

pub struct ZoneUpdater;

impl EntityUpdater for ZoneUpdater {
    fn should_update(&self, engine_state: &EngineState, entity: Entity) -> bool {
        if let Ok(zone) = engine_state.world.get::<&ZoneInstance>(entity) {
            systems::entities::should_update(engine_state, zone.owner())
        } else {
            false
        }
    }

    fn update(&self, engine_state: &mut EngineState, _delta_time: f32, entity: Entity) {
        let world = &engine_state.world;
        let is_expired = systems::helpers::get_component::<ZoneInstance>(world, entity)
            .lifetime
            .is_expired(world);
        if is_expired {
            let _ = engine_state.despawn(entity);
            return;
        }

        refresh(engine_state, entity);
        trigger_queued(engine_state, entity);
    }
}

pub fn register_listener(engine_state: &mut EngineState, entity: Entity) {
    let zone = {
        let instance = systems::helpers::get_component::<ZoneInstance>(&engine_state.world, entity);
        ZonesRegistry::get(&instance.id)
    };
    let Some(zone) = zone else {
        return;
    };

    let mut kinds = zone.trigger_events.clone();
    // Every zone has to know when it's a new turn to clear who has triggered it
    if !kinds.contains(&EventKindTag::TurnStarted) {
        kinds.push(EventKindTag::TurnStarted);
    }

    engine_state.event_dispatcher.register_listener(
        EventListener::new(
            EventFilter::new(move |event| match &event.kind {
                EventKind::ZoneEntered { zone, .. } => zone.id() == entity,
                _ => true,
            }),
            EventCallback::new(move |engine_state, event, _| {
                on_event(engine_state, entity, zone, event);
                CallbackResult::None
            }),
            ListenerSource::Entity(entity),
            false,
        )
        .with_kinds(kinds),
    );
}

fn on_event(engine_state: &mut EngineState, entity: Entity, zone: &Zone, event: &Event) {
    if let EventKind::TurnStarted { entity: creature } = &event.kind {
        forget_triggered(engine_state, entity, creature.id(), event.scope);
    }

    let Some(actor) = event.actor() else {
        return;
    };
    if !zone
        .trigger_events
        .contains(&EventKindTag::from(&event.kind))
    {
        return;
    }

    // Whoever announces it waits until everyone has entered before triggering the zone,
    // so that it affects them all at once
    if matches!(event.kind, EventKind::ZoneEntered { .. }) {
        queue_trigger(&mut engine_state.world, entity, zone, actor);
        return;
    }

    // Either of them could have moved since the last update
    refresh(engine_state, entity);
    let is_inside = systems::helpers::get_component::<ZoneOccupants>(&engine_state.world, entity)
        .contains(&actor);
    if is_inside {
        queue_trigger(&mut engine_state.world, entity, zone, actor);
    }
    trigger_queued(engine_state, entity);
}

/// In an encounter it's a new turn for everyone in it, no matter whose it is
fn forget_triggered(
    engine_state: &mut EngineState,
    zone: Entity,
    creature: Entity,
    scope: EventScope,
) {
    let mut triggers =
        systems::helpers::get_component_clone::<ZoneTriggers>(&engine_state.world, zone);
    triggers.triggered.retain(|triggered| {
        triggered
            .live_entity(&engine_state.world)
            .is_some_and(|triggered| {
                let is_new_turn = triggered == creature
                    || scope != EventScope::Global
                        && engine_state.scope_id_for_entity(triggered) == scope;
                !is_new_turn
            })
    });
    *systems::helpers::get_component_mut::<ZoneTriggers>(&mut engine_state.world, zone) = triggers;
}

/// Announces everyone who entered. Doesn't trigger the zone yet.
fn refresh(engine_state: &mut EngineState, entity: Entity) {
    follow(&mut engine_state.world, entity);

    for creature in update_occupants(&mut engine_state.world, entity) {
        let world = &engine_state.world;
        engine_state.process_event(Event::new(EventKind::ZoneEntered {
            zone: EntityIdentifier::from_world(world, entity),
            entity: EntityIdentifier::from_world(world, creature),
        }));
    }
}

/// Stays put if the creature it follows is gone
fn follow(world: &mut World, entity: Entity) {
    let position = systems::helpers::get_component::<ZoneInstance>(world, entity)
        .follows
        .as_ref()
        .and_then(|followed| followed.live_entity(world))
        .and_then(|followed| systems::geometry::get_shape(world, followed))
        .map(|shape| shape.position());

    if let Some(position) = position {
        systems::geometry::teleport_to(world, entity, &position.into());
    }
}

/// Returns who entered
fn update_occupants(world: &mut World, entity: Entity) -> Vec<Entity> {
    let Some(shape) = get_zone_shape(world, entity) else {
        return Vec::new();
    };
    let inside = systems::geometry::entities_in_shape(
        world,
        shape.shape.as_ref(),
        &shape.transform,
        &[EntityFilter::Creatures],
        None,
    );

    let occupants = systems::helpers::get_component_mut::<ZoneOccupants>(world, entity);
    let entered = inside
        .iter()
        .copied()
        .filter(|creature| !occupants.contains(creature))
        .collect();
    occupants.0 = inside.into_iter().collect();
    entered
}

/// Does nothing if the zone doesn't affect the creature, or if it has already triggered it
/// this turn
fn queue_trigger(world: &mut World, entity: Entity, zone: &Zone, creature: Entity) {
    let owner = systems::helpers::get_component::<ZoneInstance>(world, entity).owner();
    let is_affected = zone
        .allowed_entities
        .iter()
        .all(|filter| filter.matches(world, creature, Some(owner)));
    if !is_affected {
        return;
    }

    let identifier = EntityIdentifier::from_world(world, creature);
    let triggers = systems::helpers::get_component_mut::<ZoneTriggers>(world, entity);
    if !triggers.triggered.contains(&identifier) {
        debug!("{:?} triggers zone {:?}", creature, entity);
        triggers.triggered.push(identifier);
        triggers.queue.push(identifier);
    }
}

/// Affects everyone in the queue at once, unless the last trigger is still waiting for
/// reactions
fn trigger_queued(engine_state: &mut EngineState, entity: Entity) {
    // Unlike the execution itself, this is also there while the execution is running
    if engine_state.world.get::<&Executing>(entity).is_ok() {
        return;
    }

    let queue = {
        let triggers =
            systems::helpers::get_component_mut::<ZoneTriggers>(&mut engine_state.world, entity);
        if triggers.queue.is_empty() {
            return;
        }
        mem::take(&mut triggers.queue)
    };

    let world = &engine_state.world;
    let instance = systems::helpers::get_component_clone::<ZoneInstance>(world, entity);
    let Some(zone) = ZonesRegistry::get(&instance.id) else {
        return;
    };
    let creatures: Vec<Entity> = queue
        .iter()
        .filter_map(|creature| creature.live_entity(world))
        .collect();
    if creatures.is_empty() {
        return;
    }

    // The zone is the only target, so there's a single phase with everyone in it
    let position = systems::helpers::get_component::<Pose>(world, entity)
        .translation
        .vector
        .into();
    let mut action_data = instance.action;
    action_data.targets = vec![TargetInstance::Point(position)];
    let phases = PhaseState::from_specs(&action_data, &[&zone.trigger], |_, _| creatures.clone());

    systems::actions::start_execution(engine_state, entity, action_data, phases);
    systems::actions::advance_execution(engine_state, entity);
}

/// Creates a zone as part of an action
#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
#[serde(deny_unknown_fields)]
pub struct ZonePayload {
    pub zone_id: ZoneId,
    /// Ends at the start of the caster's turn
    pub duration: TimeDuration,
}

pub struct ZoneTemplate {
    pub payload: ZonePayload,
    pub action: ActionData,
    pub anchor: TargetInstance,
}

impl EntityTemplate for ZoneTemplate {
    type TemplateError = Infallible;

    fn spawn(
        &self,
        engine_state: &mut EngineState,
        id: Option<Entity>,
    ) -> Result<Entity, Self::TemplateError> {
        let pose = self
            .anchor
            .position(&engine_state.world)
            .map_or_else(Pose::default, Pose::from);
        let follows = match &self.anchor {
            TargetInstance::Entity { entity, .. } => Some(entity.clone()),
            TargetInstance::Point(_) => None,
        };
        let lifetime = Lifetime::until_turn_boundary(
            &engine_state.world,
            self.action.actor.id(),
            TurnBoundary::Start,
            self.payload.duration,
        );

        let entity = entities::common::spawn_bundle(
            engine_state,
            ZoneBundle {
                entity_kind: EntityKind::Zone,
                zone: ZoneInstance {
                    id: self.payload.zone_id.clone(),
                    action: self.action.clone(),
                    follows,
                    lifetime,
                },
                pose,
                occupants: ZoneOccupants::default(),
                triggers: ZoneTriggers::default(),
                action_executor: ActionExecutor::default(),
            },
            id,
        );
        register_listener(engine_state, entity);
        Ok(entity)
    }
}
