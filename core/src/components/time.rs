use std::time::Duration;

use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

use crate::{
    engine::encounter::EncounterId,
    registry::serialize::{effect::TimeDurationDefinition, schema::impl_schema_via},
};

pub const TURN_DURATION: Duration = Duration::from_secs(6);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum TimeMode {
    RealTime,
    TurnBased { encounter_id: Option<EncounterId> },
    Paused,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum TurnBoundary {
    Start,
    End,
}

#[derive(Debug, Clone, Copy, PartialEq, Serialize, Deserialize)]
pub enum TimeStep {
    // TODO: uom time?
    RealTime { delta_seconds: f32 },
    TurnBoundary(TurnBoundary),
}

impl_schema_via!(TimeDuration, TimeDurationDefinition);

#[derive(Debug, Clone, Copy, PartialEq, Serialize, Deserialize)]
#[serde(from = "TimeDurationDefinition")]
pub struct TimeDuration(Duration);

impl TimeDuration {
    pub fn from_seconds(seconds: f32) -> Self {
        Self(Duration::from_secs_f32(seconds))
    }

    pub fn from_turns(turns: u32) -> Self {
        Self(TURN_DURATION * turns)
    }

    pub fn as_seconds(&self) -> f32 {
        self.0.as_secs_f32()
    }

    /// Rounded up, so it's only 0 once there's no time left
    pub fn as_turns(&self) -> u32 {
        let turns = self.0.as_nanos().div_ceil(TURN_DURATION.as_nanos());
        u32::try_from(turns).unwrap_or(u32::MAX)
    }

    pub fn permanent() -> Self {
        Self(Duration::MAX)
    }
}

impl From<TimeDuration> for Duration {
    fn from(value: TimeDuration) -> Self {
        value.0
    }
}

impl From<Duration> for TimeDuration {
    fn from(value: Duration) -> Self {
        Self(value)
    }
}

/// How much time has passed for an entity. Anything else that has to keep track of time
/// should compare against this instead of counting for itself.
///
/// In combat time passes one turn at a time, but "one turn from now" isn't the same moment
/// for something that ends at the start of a turn and something that ends at the end of
/// one. The clock therefore counts both. Outside of combat they pass at the same rate.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EntityClock {
    mode: TimeMode,
    turn_starts: Duration,
    turn_ends: Duration,
}

impl Default for EntityClock {
    fn default() -> Self {
        Self::new()
    }
}

impl EntityClock {
    pub fn new() -> Self {
        Self {
            mode: TimeMode::RealTime,
            turn_starts: Duration::ZERO,
            turn_ends: Duration::ZERO,
        }
    }

    pub fn mode(&self) -> TimeMode {
        self.mode
    }

    pub fn set_mode(&mut self, mode: TimeMode) {
        self.mode = mode;
    }

    /// The time that has passed, as counted at this boundary of the entity's turns
    pub fn time(&self, boundary: TurnBoundary) -> Duration {
        match boundary {
            TurnBoundary::Start => self.turn_starts,
            TurnBoundary::End => self.turn_ends,
        }
    }

    /// How many turns the entity has started. Outside of combat there's a new one every
    /// [`TURN_DURATION`].
    pub fn turns(&self) -> u32 {
        (self.turn_starts.as_nanos() / TURN_DURATION.as_nanos()) as u32
    }

    /// Boundaries are those of the entity's own turns. Returns whether any time passed,
    /// which depends on the mode.
    pub fn advance(&mut self, time_step: TimeStep) -> bool {
        match (self.mode, time_step) {
            (TimeMode::Paused, _) | (TimeMode::TurnBased { .. }, TimeStep::RealTime { .. }) => {
                return false;
            }
            (TimeMode::RealTime, TimeStep::RealTime { delta_seconds }) => {
                let delta = Duration::from_secs_f32(delta_seconds);
                self.turn_starts += delta;
                self.turn_ends += delta;
            }
            (_, TimeStep::TurnBoundary(boundary)) => match boundary {
                TurnBoundary::Start => self.turn_starts += TURN_DURATION,
                TurnBoundary::End => self.turn_ends += TURN_DURATION,
            },
        }
        true
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn time_duration_as_seconds() {
        assert_eq!(TimeDuration::from_seconds(2.5).as_seconds(), 2.5);
        assert_eq!(TimeDuration::from_turns(3).as_seconds(), 18.0);
    }

    #[test]
    fn time_duration_as_turns_ceiling() {
        assert_eq!(TimeDuration::from_seconds(0.0).as_turns(), 0);
        assert_eq!(TimeDuration::from_seconds(5.9).as_turns(), 1);
        assert_eq!(TimeDuration::from_seconds(6.0).as_turns(), 1);
        assert_eq!(TimeDuration::from_seconds(11.9).as_turns(), 2);
        assert_eq!(TimeDuration::from_seconds(12.0).as_turns(), 2);
        assert_eq!(TimeDuration::from_turns(7).as_turns(), 7);
        assert_eq!(TimeDuration::permanent().as_turns(), u32::MAX);
    }

    fn times(clock: &EntityClock) -> [f32; 2] {
        [TurnBoundary::Start, TurnBoundary::End].map(|boundary| clock.time(boundary).as_secs_f32())
    }

    #[test]
    fn real_time_only_passes_out_of_combat() {
        let step = TimeStep::RealTime { delta_seconds: 1.5 };
        let mut clock = EntityClock::new();
        assert!(clock.advance(step));
        assert_eq!(times(&clock), [1.5, 1.5]);

        for mode in [TimeMode::TurnBased { encounter_id: None }, TimeMode::Paused] {
            clock.set_mode(mode);
            assert!(!clock.advance(step));
            assert_eq!(times(&clock), [1.5, 1.5]);
        }
    }

    #[test]
    fn turns_are_counted_at_both_boundaries() {
        let mut clock = EntityClock::new();
        clock.set_mode(TimeMode::TurnBased { encounter_id: None });

        assert!(clock.advance(TimeStep::TurnBoundary(TurnBoundary::Start)));
        assert_eq!(times(&clock), [6.0, 0.0]);
        assert!(clock.advance(TimeStep::TurnBoundary(TurnBoundary::End)));
        assert_eq!(times(&clock), [6.0, 6.0]);

        clock.set_mode(TimeMode::Paused);
        assert!(!clock.advance(TimeStep::TurnBoundary(TurnBoundary::Start)));
        assert_eq!(times(&clock), [6.0, 6.0]);
    }
}
