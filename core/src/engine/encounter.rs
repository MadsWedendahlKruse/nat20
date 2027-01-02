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
    pub fn new(id: EncounterId, initiative_order: Vec<(Entity, D20CheckResult)>) -> Self {
        Self {
            id,
            participants: initiative_order.iter().map(|(entity, _)| *entity).collect(),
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

    /// Goes after everyone with the same initiative
    pub(crate) fn add_participant(&mut self, entity: Entity, initiative: D20CheckResult) {
        let index = self
            .initiative_order
            .partition_point(|(_, other)| other.total() >= initiative.total());
        self.insert_participant(index, entity, initiative);
    }

    /// Shares the initiative of `leader`, who has to be in the encounter
    pub(crate) fn add_participant_after(&mut self, entity: Entity, leader: Entity) {
        let index = self
            .initiative_order
            .iter()
            .position(|(participant, _)| *participant == leader)
            .expect("Inconsistent state: leader not in the encounter");
        let initiative = self.initiative_order[index].1.clone();
        self.insert_participant(index + 1, entity, initiative);
    }

    /// The turn stays with whoever has it
    fn insert_participant(&mut self, index: usize, entity: Entity, initiative: D20CheckResult) {
        self.participants.insert(entity);
        self.initiative_order.insert(index, (entity, initiative));
        if index <= self.turn_index {
            self.turn_index += 1;
        }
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
