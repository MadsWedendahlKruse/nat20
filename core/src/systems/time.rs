use std::collections::HashMap;

use hecs::{Entity, World};
use serde::{Deserialize, Serialize};
use tracing::{debug, error, info};

use crate::{
    components::{
        health::hit_points::HitPoints,
        id::EntityIdentifier,
        resource::RechargeRule,
        time::{EntityClock, TimeMode, TimeStep, TurnBoundary},
    },
    engine::{
        engine_state::EngineState,
        event::{Event, EventId, EventKind},
    },
    systems,
};

pub fn set_time_mode(world: &mut World, entity: Entity, mode: TimeMode) {
    let clock = systems::helpers::get_component_mut::<EntityClock>(world, entity);
    clock.set_mode(mode);
}

/// Turn boundaries are those of the entity's own turns
pub fn advance_time(engine_state: &mut EngineState, entity: Entity, time_step: TimeStep) {
    let clock = systems::helpers::get_component_mut::<EntityClock>(&mut engine_state.world, entity);
    let turns_before = clock.turns();
    if !clock.advance(time_step) {
        return;
    }

    match time_step {
        TimeStep::TurnBoundary(boundary) => on_turn_boundary(engine_state, entity, boundary),
        // Nobody ends their turn out of combat, so it's up to the clock
        TimeStep::RealTime { .. } => {
            for _ in turns_before..clock.turns() {
                on_turn_boundary(engine_state, entity, TurnBoundary::End);
                on_turn_boundary(engine_state, entity, TurnBoundary::Start);
            }
        }
    }
}

fn on_turn_boundary(engine_state: &mut EngineState, entity: Entity, boundary: TurnBoundary) {
    debug!("Turn boundary {:?} for entity {:?}", boundary, entity);

    let identifier = EntityIdentifier::from_world(&engine_state.world, entity);
    match boundary {
        TurnBoundary::Start => {
            engine_state.process_event(Event::new(EventKind::TurnStarted { entity: identifier }));
            systems::time::on_turn_start(engine_state, entity);
        }
        TurnBoundary::End => {
            engine_state.process_event(Event::new(EventKind::TurnEnded { entity: identifier }));
            systems::time::on_turn_end(&mut engine_state.world, entity);
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum RestKind {
    Short,
    Long,
}

impl RestKind {
    pub fn as_str(&self) -> &'static str {
        match self {
            RestKind::Short => "short",
            RestKind::Long => "long",
        }
    }
}

#[derive(Debug, Clone)]
pub enum RestError {
    InCombat { entities: Vec<Entity> },
    AlreadyResting { entities: Vec<Entity> },
    NotResting { entities: Vec<Entity> },
    DifferentRestKinds { entities: HashMap<Entity, RestKind> },
}

pub fn on_turn_start(engine_state: &mut EngineState, entity: Entity) {
    debug!("Starting turn for entity {:?}", entity);
    systems::resources::recharge(&mut engine_state.world, entity, &RechargeRule::Turn);
    systems::movement::recharge_movement(&mut engine_state.world, entity);

    let hooks = systems::effects::effects(&engine_state.world, entity)
        .collect_hooks(|effect| effect.on_turn_start.as_ref());
    for hook in hooks {
        hook(engine_state, entity);
    }

    systems::health::death_saving_throw(engine_state, entity);
}

pub fn on_turn_end(_world: &mut World, _entity: Entity) {
    debug!("Ending turn for entity {:?}", _entity);
    // Currently nothing happens at turn end
}

pub fn start_rest(
    engine_state: &mut EngineState,
    participants: Vec<Entity>,
    kind: &RestKind,
) -> Result<(), RestError> {
    info!("Starting {:?} rest for entities {:?}", kind, participants);

    let entities_in_combat = entities_in_combat(engine_state, &participants);
    if !entities_in_combat.is_empty() {
        error!("Entities in combat cannot rest: {:?}", entities_in_combat);
        return Err(RestError::InCombat {
            entities: entities_in_combat,
        });
    }

    let already_resting_entities: Vec<Entity> = participants
        .iter()
        .cloned()
        .filter(|entity| {
            systems::helpers::get_component::<Option<RestKind>>(&engine_state.world, *entity)
                .is_some()
        })
        .collect();
    if !already_resting_entities.is_empty() {
        error!("Entities already resting: {:?}", already_resting_entities);
        return Err(RestError::AlreadyResting {
            entities: already_resting_entities,
        });
    }

    participants.iter().for_each(|&entity| {
        systems::helpers::get_component_mut::<Option<RestKind>>(&mut engine_state.world, entity)
            .replace(*kind);
    });

    let event = Event::new(EventKind::RestStarted {
        kind: *kind,
        participants: participants
            .iter()
            .map(|&entity| EntityIdentifier::from_world(&engine_state.world, entity))
            .collect(),
    });
    engine_state.process_event(event);

    Ok(())
}

pub fn finish_rest(
    engine_state: &mut EngineState,
    participants: Vec<Entity>,
) -> Result<(), RestError> {
    info!("Finishing rest for entities {:?}", participants);

    // Check that all participants are actually resting and of the same kind
    let mut not_resting_entities: Vec<Entity> = Vec::new();
    let mut rest_kinds = HashMap::new();
    for &entity in &participants {
        if let Some(kind) =
            systems::helpers::get_component_mut::<Option<RestKind>>(&mut engine_state.world, entity)
                .take()
        {
            rest_kinds.insert(entity, kind);
        } else {
            not_resting_entities.push(entity);
        }
    }

    if !not_resting_entities.is_empty() {
        error!("Entities not resting: {:?}", not_resting_entities);
        return Err(RestError::NotResting {
            entities: not_resting_entities,
        });
    }

    let first_kind = rest_kinds
        .values()
        .next()
        .expect("At least one participant should be present");

    if rest_kinds.values().any(|kind| kind != first_kind) {
        error!("Entities with different rest kinds: {:#?}", rest_kinds);
        return Err(RestError::DifferentRestKinds {
            entities: rest_kinds,
        });
    }

    let rest_finished = Event::new(EventKind::RestFinished {
        kind: *first_kind,
        participants: participants
            .iter()
            .map(|&entity| EntityIdentifier::from_world(&engine_state.world, entity))
            .collect(),
    });
    let rest_finished_id = rest_finished.id;
    engine_state.process_event(rest_finished);

    on_rest_end(
        engine_state,
        &participants,
        first_kind,
        Some(&rest_finished_id),
    );

    Ok(())
}

fn entities_in_combat(engine_state: &EngineState, participants: &[Entity]) -> Vec<Entity> {
    // Can only rest if no one is in combat
    participants
        .iter()
        .cloned()
        .filter(|entity| systems::combat::is_in_combat(&engine_state, *entity))
        .collect()
}

pub fn on_rest_end(
    engine_state: &mut EngineState,
    participants: &[Entity],
    kind: &RestKind,
    parent: Option<&EventId>,
) {
    for &entity in participants {
        let world = &mut engine_state.world;
        let new_life_state = match kind {
            RestKind::Short => {
                systems::resources::recharge(world, entity, &RechargeRule::Rest(RestKind::Short));
                // SRD says we should spend Hit Dice here, but for now it's easier
                // to just heal half our max HP
                let half_max_hp =
                    systems::helpers::get_component::<HitPoints>(world, entity).max() / 2;
                systems::health::heal(world, entity, half_max_hp)
            }

            RestKind::Long => {
                systems::resources::recharge(world, entity, &RechargeRule::Rest(RestKind::Long));
                // TODO: Remove non-permanent effects?
                systems::health::heal_full(world, entity)
            }
        };

        if let Some(new_state) = new_life_state {
            engine_state.process_event(
                Event::new(EventKind::LifeStateChanged {
                    entity: EntityIdentifier::from_world(&engine_state.world, entity),
                    new_state,
                    actor: None,
                })
                .with_parent(parent),
            );
        }

        // Hooks run last so they see the recharged, healed-up creature
        let rest_hooks = systems::effects::effects(&engine_state.world, entity)
            .collect_hooks(|effect| effect.on_rest.as_ref());
        for hook in rest_hooks {
            hook(engine_state, entity, kind);
        }
    }
}
