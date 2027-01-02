use std::collections::HashSet;

use hecs::{Entity, World};
use serde::{Deserialize, Serialize};
use tracing::warn;

use crate::{
    components::{
        actions::targeting::EntityFilter,
        activity::ActivityState,
        d20::D20CheckResult,
        health::life_state::LifeState,
        id::EntityIdentifier,
        skill::{Skill, SkillSet},
        time::{TimeMode, TimeStep, TurnBoundary},
    },
    engine::{
        action_prompt::{ActionPrompt, ActionPromptKind},
        encounter::{Encounter, EncounterId, TurnPhase},
        engine_state::EngineState,
        event::{EncounterEvent, Event, EventId, EventScope},
    },
    registry::registry::rules,
    systems,
};

// TODO: Not sure where this should live
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum CombatState {
    #[default]
    OutOfCombat,
    InCombat(EncounterId),
}

impl CombatState {
    pub fn enter_combat(&mut self, encounter_id: EncounterId) {
        *self = CombatState::InCombat(encounter_id);
    }

    pub fn leave_combat(&mut self) {
        *self = CombatState::OutOfCombat;
    }

    pub fn is_in_combat(&self) -> bool {
        matches!(self, CombatState::InCombat(_))
    }
}

/// Used often enough to warrant a helper function
pub fn is_in_combat(engine_state: &EngineState, entity: Entity) -> bool {
    if let Ok(combat_state) = engine_state.world.get::<&CombatState>(entity) {
        combat_state.is_in_combat()
    } else {
        false
    }
}

pub fn start_encounter(
    engine_state: &mut EngineState,
    participants: HashSet<Entity>,
) -> EncounterId {
    start_encounter_with_id(engine_state, participants, EncounterId::new_v4())
}

pub fn start_encounter_with_id(
    engine_state: &mut EngineState,
    participants: HashSet<Entity>,
    encounter_id: EncounterId,
) -> EncounterId {
    // Summoned creatures don't have an initiative of their own
    let (mut summons, others): (Vec<Entity>, Vec<Entity>) =
        participants.iter().partition(|&&entity| {
            systems::conjured::conjurer(&engine_state.world, entity)
                .is_some_and(|summoner| participants.contains(&summoner))
        });
    // Summoners first, in case they were summoned themselves
    summons.sort_by_key(|entity| EntityIdentifier::from_world(&engine_state.world, *entity).uid());

    for entity in &others {
        enter_combat(&mut engine_state.world, *entity, encounter_id);
    }

    engine_state
        .event_log
        .push(Event::encounter_event(EncounterEvent::EncounterStarted(
            encounter_id,
        )));

    let mut initiative_order: Vec<_> = others
        .into_iter()
        .map(|entity| (entity, roll_initiative(engine_state, entity)))
        .collect();
    initiative_order.sort_by_key(|(_, roll)| -roll.total());
    let encounter = Encounter::new(encounter_id, initiative_order);
    log_new_round(engine_state, encounter_id, encounter.round());

    // The encounter has to be in the engine state before the first turn starts,
    // otherwise nothing that happens during that turn can find it
    engine_state.encounters.insert(encounter_id, encounter);
    for summon in summons {
        join_encounter(engine_state, encounter_id, summon);
    }
    start_turn(engine_state, encounter_id);

    encounter_id
}

fn enter_combat(world: &mut World, entity: Entity, encounter_id: EncounterId) {
    systems::helpers::get_component_mut::<CombatState>(world, entity).enter_combat(encounter_id);
    systems::time::set_time_mode(
        world,
        entity,
        TimeMode::TurnBased {
            encounter_id: Some(encounter_id),
        },
    );
}

/// Adds someone to an encounter that has already started. Summoned creatures take their
/// turn right after their summoner, everyone else rolls initiative. Does nothing if
/// they're already in an encounter.
pub fn join_encounter(engine_state: &mut EngineState, encounter_id: EncounterId, entity: Entity) {
    if is_in_combat(engine_state, entity) || engine_state.encounter(&encounter_id).is_none() {
        return;
    }
    enter_combat(&mut engine_state.world, entity, encounter_id);

    let summoner = systems::conjured::conjurer(&engine_state.world, entity).filter(|summoner| {
        let combat_state =
            systems::helpers::get_component::<CombatState>(&engine_state.world, *summoner);
        *combat_state == CombatState::InCombat(encounter_id)
    });
    const NOT_FOUND: &str = "Inconsistent state: encounter not found";
    match summoner {
        Some(summoner) => engine_state
            .encounter_mut(&encounter_id)
            .expect(NOT_FOUND)
            .add_participant_after(entity, summoner),
        None => {
            let initiative = roll_initiative(engine_state, entity);
            engine_state
                .encounter_mut(&encounter_id)
                .expect(NOT_FOUND)
                .add_participant(entity, initiative);
        }
    }
}

fn roll_initiative(engine_state: &EngineState, entity: Entity) -> D20CheckResult {
    systems::helpers::get_component::<SkillSet>(&engine_state.world, entity).check(
        &Skill::Initiative,
        engine_state,
        entity,
    )
}

fn log_new_round(engine_state: &mut EngineState, encounter_id: EncounterId, round: usize) {
    engine_state.event_log.push(
        Event::encounter_event(EncounterEvent::NewRound(encounter_id, round))
            .with_scope(EventScope::Encounter(encounter_id)),
    );
}

pub fn end_encounter(engine_state: &mut EngineState, encounter_id: &EncounterId) {
    if let Some(encounter) = engine_state.encounters.remove(encounter_id) {
        for entity in encounter.participants(&engine_state.world, &[EntityFilter::All]) {
            systems::helpers::get_component_mut::<CombatState>(&mut engine_state.world, entity)
                .leave_combat();
            systems::time::set_time_mode(&mut engine_state.world, entity, TimeMode::RealTime);
        }
        engine_state
            .event_log
            .push(Event::encounter_event(EncounterEvent::EncounterEnded(
                *encounter_id,
            )));
    }
}

#[derive(Debug)]
pub enum EndTurnError {
    NotCurrentEntity {
        entity: Entity,
        current_entity: Entity,
    },
    PendingEvents {
        entity: Entity,
        events: Vec<EventId>,
    },
}

pub fn end_turn(engine_state: &mut EngineState, entity: Entity) -> Result<(), EndTurnError> {
    let Some(encounter) = engine_state.encounter_for_entity(entity) else {
        // TODO: Not in an encounter, should this be an error?
        return Ok(());
    };
    let encounter_id = *encounter.id();

    if entity != encounter.current_entity() {
        return Err(EndTurnError::NotCurrentEntity {
            entity,
            current_entity: encounter.current_entity(),
        });
    }

    let scope = engine_state
        .prompts
        .scope_mut(EventScope::Encounter(encounter_id));
    if !scope.pending_events().is_empty() {
        return Err(EndTurnError::PendingEvents {
            entity,
            events: scope
                .pending_events()
                .iter()
                .map(|pending| pending.event.id)
                .collect(),
        });
    }
    // With nothing pending this is only the prompt to act, which they're now done with
    scope.clear_prompts();

    advance_time(engine_state, encounter_id, TurnBoundary::End);

    // Leaving the encounter also hands over the turn, so whatever happened at the
    // boundary might already have moved it on
    if let Some(encounter) = engine_state.encounter_mut(&encounter_id)
        && encounter.current_entity() == entity
    {
        encounter.set_turn_ending();
        engine_state.resume_pending_events_if_ready(EventScope::Encounter(encounter_id));
    }

    Ok(())
}

/// Those who can't act still get a turn, it just doesn't last longer than a tick. Ending
/// it as soon as it starts would never stop if nobody in the encounter can act.
pub fn end_turn_if_unable_to_act(engine_state: &mut EngineState, entity: Entity) {
    let Some(encounter) = engine_state.encounter_for_entity(entity) else {
        return;
    };
    if encounter.current_entity() != entity
        || encounter.turn_phase() == TurnPhase::Ending
        || !should_auto_end_turn(engine_state, entity)
        || !systems::helpers::get_component::<ActivityState>(&engine_state.world, entity).is_idle()
        || engine_state
            .scope_for_entity(entity)
            .is_some_and(|scope| !scope.pending_events().is_empty())
    {
        return;
    }

    // With only the dead and the stable left, another round doesn't change anything
    let anyone_left = encounter
        .participants(&engine_state.world, &[EntityFilter::All])
        .into_iter()
        .any(|participant| {
            matches!(
                *systems::helpers::get_component::<LifeState>(&engine_state.world, participant),
                LifeState::Normal | LifeState::Unconscious(_)
            )
        });
    if !anyone_left {
        return;
    }

    if let Err(error) = end_turn(engine_state, entity) {
        warn!("Failed to end the turn of {:?}: {:?}", entity, error);
    }
}

fn should_auto_end_turn(engine_state: &EngineState, entity: Entity) -> bool {
    let world = &engine_state.world;
    if *systems::helpers::get_component::<LifeState>(world, entity) != LifeState::Normal {
        return true;
    }
    !systems::resources::can_act(world, entity)
        && (rules().auto_end_turn || systems::control::controller(engine_state, entity).is_none())
}

/// Does nothing unless the current turn has ended and there's nothing left to wait for
pub(crate) fn start_next_turn_if_ready(engine_state: &mut EngineState, encounter_id: EncounterId) {
    let is_ending = engine_state
        .encounter(&encounter_id)
        .is_some_and(|encounter| encounter.turn_phase() == TurnPhase::Ending);
    let is_waiting = engine_state
        .prompts
        .scope(&EventScope::Encounter(encounter_id))
        .is_some_and(|scope| !scope.pending_events().is_empty());
    if !is_ending || is_waiting {
        return;
    }

    advance_turn(engine_state, encounter_id);
    start_turn(engine_state, encounter_id);
}

/// Hands the turn to the next participant, without starting it
fn advance_turn(engine_state: &mut EngineState, encounter_id: EncounterId) {
    let encounter = engine_state
        .encounter_mut(&encounter_id)
        .expect("Inconsistent state: encounter not found");

    if encounter.advance_turn() {
        let round = encounter.round();
        log_new_round(engine_state, encounter_id, round);
    }
}

fn start_turn(engine_state: &mut EngineState, encounter_id: EncounterId) {
    advance_time(engine_state, encounter_id, TurnBoundary::Start);

    let current_entity = current_entity(engine_state, encounter_id);

    engine_state
        .prompts
        .scope_mut(EventScope::Encounter(encounter_id))
        .queue_prompt(
            ActionPrompt::new(ActionPromptKind::Action {
                actor: current_entity,
            }),
            false,
        );
}

fn current_entity(engine_state: &EngineState, encounter_id: EncounterId) -> Entity {
    engine_state
        .encounter(&encounter_id)
        .expect("Inconsistent state: encounter not found")
        .current_entity()
}

fn advance_time(engine_state: &mut EngineState, encounter_id: EncounterId, boundary: TurnBoundary) {
    let entity = current_entity(engine_state, encounter_id);
    systems::time::advance_time(engine_state, entity, TimeStep::TurnBoundary(boundary));
}

pub fn remove_participant(
    engine_state: &mut EngineState,
    encounter_id: EncounterId,
    entity: Entity,
) {
    let Some(encounter) = engine_state.encounter(&encounter_id) else {
        return;
    };

    // If the current participant is removed make sure their turn actually ends
    // and is advanced to the next participant
    let was_current = encounter.current_entity() == entity;
    let next_entity = encounter.next_in_initiative(entity);

    let scope_id = EventScope::Encounter(encounter_id);
    engine_state
        .prompts
        .scope_mut(scope_id)
        .remove_entity(entity);

    // If the current participant is removed, effect lifetimes keyed on their turn
    // will never fire.
    // As a little trick, we therefore hand over the lifetimes to the next participant
    // in the encounter, which allows the effect lifetimes to continue progressing
    // as before, even though the original participant is no longer active.
    if let Some(next_entity) = next_entity {
        handover_lifetimes(
            engine_state,
            encounter_id,
            entity,
            TurnBoundary::End,
            next_entity,
        );
    }

    if was_current {
        advance_turn(engine_state, encounter_id);
    }

    let encounter = engine_state
        .encounter_mut(&encounter_id)
        .expect("Inconsistent state: encounter not found");
    encounter.remove_participant(entity);

    if encounter.is_empty() {
        end_encounter(engine_state, &encounter_id);
        return;
    }

    if was_current {
        start_turn(engine_state, encounter_id);
    }

    if let Some(next_entity) = next_entity {
        handover_lifetimes(
            engine_state,
            encounter_id,
            entity,
            TurnBoundary::Start,
            next_entity,
        );
    }

    engine_state.settle_after_departure(scope_id);
}

fn handover_lifetimes(
    engine_state: &mut EngineState,
    encounter_id: EncounterId,
    from: Entity,
    boundary: TurnBoundary,
    to: Entity,
) {
    let Some(encounter) = engine_state.encounter(&encounter_id) else {
        return;
    };
    for participant in encounter.participants(&engine_state.world, &[EntityFilter::All]) {
        if participant != from {
            systems::effects::handover_lifetimes(
                &mut engine_state.world,
                participant,
                (from, boundary),
                (to, TurnBoundary::Start),
            );
        }
    }
}
