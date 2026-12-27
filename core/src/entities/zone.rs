use std::{collections::HashSet, convert::Infallible, sync::Arc};

use hecs::{Bundle, Entity, World};
use serde::{Deserialize, Serialize};
use tracing::debug;

use crate::{
    components::{
        actions::{
            action::{ActionContext, ActionPhaseSpec, PhaseTargets},
            execution::{ActionExecutor, Executing, PhaseState},
            targeting::{AreaShape, EntityFilter, TargetInstance},
        },
        id::{EntityIdentifier, IdProvider, ZoneId},
    },
    engine::{action_prompt::ActionData, engine_state::EngineState},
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
    pub phases: Vec<ActionPhaseSpec>,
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
    /// The cast that created the zone, so its actor is the zone's owner. The phases are
    /// executed as part of it, which is where they get e.g. the spell save DC and slot
    /// level from.
    action: ActionData,
    /// `None`: stays where it was created
    follows: Option<EntityIdentifier>,
}

impl ZoneInstance {
    fn owner(&self) -> Entity {
        self.action.actor.id()
    }
}

#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
pub struct ZoneOccupants(HashSet<Entity>);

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
    /// To execute the zone's phases on behalf of its owner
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
        follow(&mut engine_state.world, entity);

        // Leave the occupants alone until the last trigger is finished, so anyone
        // entering or leaving in the meantime is noticed afterwards
        if engine_state.world.get::<&Executing>(entity).is_ok() {
            systems::actions::advance_execution(engine_state, entity);
            return;
        }

        if update_occupants(&mut engine_state.world, entity) {
            trigger(engine_state, entity);
        }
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

/// Returns whether anyone entered or left
fn update_occupants(world: &mut World, entity: Entity) -> bool {
    let Some(shape) = get_zone_shape(world, entity) else {
        return false;
    };
    let occupants = {
        let instance = systems::helpers::get_component::<ZoneInstance>(world, entity);
        let Some(zone) = ZonesRegistry::get(&instance.id) else {
            return false;
        };
        let entities = systems::geometry::entities_in_shape(
            world,
            shape.shape.as_ref(),
            &shape.transform,
            &zone.allowed_entities,
            Some(instance.owner()),
        );
        ZoneOccupants(entities.into_iter().collect())
    };

    let current = systems::helpers::get_component_mut::<ZoneOccupants>(world, entity);
    if *current == occupants {
        return false;
    }
    debug!("Zone occupants updated: {:?}", occupants);
    *current = occupants;
    true
}

/// Zones don't have a timeline, so the first phase is executed right away and the rest
/// one per update
fn trigger(engine_state: &mut EngineState, entity: Entity) {
    let world = &engine_state.world;
    let instance = systems::helpers::get_component_clone::<ZoneInstance>(world, entity);
    let Some(zone) = ZonesRegistry::get(&instance.id) else {
        return;
    };
    let mut action_data = instance.action;
    action_data.targets = systems::helpers::get_component::<ZoneOccupants>(world, entity)
        .0
        .iter()
        .map(|occupant| TargetInstance::entity(EntityIdentifier::from_world(world, *occupant)))
        .collect();

    let specs: Vec<_> = zone.phases.iter().collect();
    let phases = PhaseState::from_specs(&action_data, &specs, |phase_targets, target| {
        match (phase_targets, target) {
            (PhaseTargets::Inherited, TargetInstance::Entity { entity, .. }) => vec![entity.id()],
            (PhaseTargets::Actor, _) => vec![action_data.actor.id()],
            (PhaseTargets::Shape(_), _) => unreachable!("checked when loading the zone"),
            (_, TargetInstance::Point(_)) => unreachable!("occupants are entities"),
        }
    });
    if phases.is_empty() {
        return;
    }

    systems::actions::start_execution(engine_state, entity, action_data, phases);
    systems::actions::advance_execution(engine_state, entity);
}

pub struct ZoneTemplate {
    pub id: ZoneId,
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

        Ok(entities::common::spawn_bundle(
            engine_state,
            ZoneBundle {
                entity_kind: EntityKind::Zone,
                zone: ZoneInstance {
                    id: self.id.clone(),
                    action: self.action.clone(),
                    follows,
                },
                pose,
                occupants: ZoneOccupants::default(),
                action_executor: ActionExecutor::default(),
            },
            id,
        ))
    }
}
