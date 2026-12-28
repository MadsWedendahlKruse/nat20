use std::collections::HashSet;

use hecs::{Entity, World};
use serde::{Deserialize, Serialize};
use uuid::Uuid;

use crate::components::{actions::targeting::EntityFilter, d20::D20CheckResult};

pub type EncounterId = Uuid;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum TurnPhase {
    #[default]
    Active,
    /// The turn is over, but the next one can't start until everything pending in the
    /// encounter has resolved, e.g. reactions to a save at the end of the turn
    Ending,
}

/// Represents a turn-based combat encounter. Primarily responsible for tracking
/// the turn order and round number
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Encounter {
    id: EncounterId,
    participants: HashSet<Entity>,
    round: usize,
    turn_index: usize,
    turn_phase: TurnPhase,
    initiative_order: Vec<(Entity, D20CheckResult)>,
}

impl Encounter {
    pub fn new(
        id: EncounterId,
        participants: HashSet<Entity>,
        initiative_order: Vec<(Entity, D20CheckResult)>,
    ) -> Self {
        Self {
            id,
            participants,
            round: 1,
            turn_index: 0,
            turn_phase: TurnPhase::default(),
            initiative_order,
        }
    }

    pub fn id(&self) -> &EncounterId {
        &self.id
    }

    pub fn initiative_order(&self) -> &Vec<(Entity, D20CheckResult)> {
        &self.initiative_order
    }

    pub fn current_entity(&self) -> Entity {
        let (idx, _) = self.initiative_order[self.turn_index];
        idx
    }

    pub fn turn_phase(&self) -> TurnPhase {
        self.turn_phase
    }

    pub(crate) fn set_turn_ending(&mut self) {
        self.turn_phase = TurnPhase::Ending;
    }

    pub fn participants(&self, world: &World, filters: &[EntityFilter]) -> Vec<Entity> {
        self.participants
            .iter()
            .filter(|entity| {
                filters
                    .iter()
                    .all(|filter| filter.matches(world, **entity, None))
            })
            .cloned()
            .collect()
    }

    pub fn next_in_initiative(&self, entity: Entity) -> Option<Entity> {
        let index = self
            .initiative_order
            .iter()
            .position(|(e, _)| *e == entity)?;
        let (next, _) = self.initiative_order[(index + 1) % self.initiative_order.len()];
        (next != entity).then_some(next)
    }

    pub fn is_empty(&self) -> bool {
        self.participants.is_empty()
    }

    pub fn round(&self) -> usize {
        self.round
    }

    /// Returns true if this was the last turn of the round
    pub(crate) fn advance_turn(&mut self) -> bool {
        self.turn_index = (self.turn_index + 1) % self.participants.len();
        self.turn_phase = TurnPhase::Active;
        let new_round = self.turn_index == 0;
        if new_round {
            self.round += 1;
        }
        new_round
    }

    /// The turn stays with whoever has it, so if that's the entity being
    /// removed, move the turn on first
    pub(crate) fn remove_participant(&mut self, entity: Entity) {
        let current_entity = self.current_entity();
        self.participants.remove(&entity);
        self.initiative_order.retain(|(e, _)| *e != entity);
        self.turn_index = self
            .initiative_order
            .iter()
            .position(|(e, _)| *e == current_entity)
            .unwrap_or(0);
    }
}
