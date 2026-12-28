use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

use crate::components::d20::{D20CheckDC, D20CheckOutcome, D20CheckResult};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum LifeState {
    // TODO: Conscious instead of 'Normal'?
    Normal,
    Unconscious(DeathSavingThrows), // at 0 HP and making saves
    Stable,                         // at 0 HP but not making saves
    Dead,                           // dead but still an entity (corpse)
}

impl LifeState {
    pub fn unconscious() -> Self {
        Self::Unconscious(DeathSavingThrows::new())
    }
}

pub const DEATH_SAVING_THROW_DC: u8 = 10;
pub const DEATH_SAVING_THROW_SUCCESS_THRESHOLD: u8 = 3;
pub const DEATH_SAVING_THROW_FAILURE_THRESHOLD: u8 = 3;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub struct DeathSavingThrows {
    successes: u8,
    failures: u8,
}

impl Default for DeathSavingThrows {
    fn default() -> Self {
        Self::new()
    }
}

impl DeathSavingThrows {
    pub fn new() -> Self {
        Self {
            successes: 0,
            failures: 0,
        }
    }

    pub fn successes(&self) -> u8 {
        self.successes
    }

    pub fn failures(&self) -> u8 {
        self.failures
    }

    pub fn record_success(&mut self, count: u8) {
        self.successes = (self.successes + count).min(DEATH_SAVING_THROW_SUCCESS_THRESHOLD);
    }

    pub fn record_failure(&mut self, count: u8) {
        self.failures = (self.failures + count).min(DEATH_SAVING_THROW_FAILURE_THRESHOLD);
    }

    pub fn is_defeated(&self) -> bool {
        self.failures >= DEATH_SAVING_THROW_FAILURE_THRESHOLD
    }

    pub fn is_stable(&self) -> bool {
        self.successes >= DEATH_SAVING_THROW_SUCCESS_THRESHOLD
    }

    pub fn reset(&mut self) {
        self.successes = 0;
        self.failures = 0;
    }

    /// Returns the state the roll leads to. If that's `Normal` they also regain 1 HP,
    /// which is up to the caller
    #[must_use]
    pub fn update(&mut self, result: &D20CheckResult, dc: &D20CheckDC) -> LifeState {
        match result.outcome {
            Some(D20CheckOutcome::CriticalSuccess) => return LifeState::Normal,
            Some(D20CheckOutcome::CriticalFailure) => self.record_failure(2),
            _ if result.is_success(dc) => self.record_success(1),
            _ => self.record_failure(1),
        }
        self.next_state()
    }

    pub fn next_state(&self) -> LifeState {
        if self.is_defeated() {
            LifeState::Dead
        } else if self.is_stable() {
            LifeState::Stable
        } else {
            LifeState::Unconscious(*self)
        }
    }
}

/// Represents what happens when a creature reaches 0 HP.
/// Typically for player characters they will fall unconscious and make death saving
/// throws, while monsters die immediately.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum DeathPolicy {
    Die,
    Unconscious,
}

impl DeathPolicy {
    pub fn state_when_killed(&self) -> LifeState {
        match self {
            DeathPolicy::Die => LifeState::Dead,
            DeathPolicy::Unconscious => LifeState::unconscious(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn death_saving_throws_new() {
        let dst = DeathSavingThrows::new();
        assert_eq!(dst.successes(), 0);
        assert_eq!(dst.failures(), 0);
    }

    #[test]
    fn record_success_and_failure() {
        let mut dst = DeathSavingThrows::new();
        dst.record_success(1);
        assert_eq!(dst.successes(), 1);
        dst.record_success(2);
        assert_eq!(dst.successes(), DEATH_SAVING_THROW_SUCCESS_THRESHOLD);

        dst.record_failure(1);
        assert_eq!(dst.failures(), 1);
        dst.record_failure(3);
        assert_eq!(dst.failures(), DEATH_SAVING_THROW_FAILURE_THRESHOLD);
    }

    #[test]
    fn is_dead_and_is_stable() {
        let mut dst = DeathSavingThrows::new();
        assert!(!dst.is_defeated());
        assert!(!dst.is_stable());

        dst.record_failure(DEATH_SAVING_THROW_FAILURE_THRESHOLD);
        assert!(dst.is_defeated());

        dst.reset();
        dst.record_success(DEATH_SAVING_THROW_SUCCESS_THRESHOLD);
        assert!(dst.is_stable());
    }

    #[test]
    fn reset() {
        let mut dst = DeathSavingThrows::new();
        dst.record_success(2);
        dst.record_failure(2);
        dst.reset();
        assert_eq!(dst.successes(), 0);
        assert_eq!(dst.failures(), 0);
    }
}
