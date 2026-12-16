use crate::{
    components::activity::{Activity, ActivityError},
    engine::engine_state::EngineState,
    systems::{self, combat::EndTurnError},
};
use hecs::Entity;

/// Represents the possible commands that can be applied to the engine state.
///
/// Rather than handing out direct mutable references to the engine state, commands
/// encapsulate changes to the engine state in a controlled manner, which makes
/// it significantly easier to keep things synchronized, and to prevent someone
/// from doing something they're not supposed to.
#[derive(Debug)]
pub enum Command {
    Activity(Activity),
    EndTurn { entity: Entity },
}

impl Command {
    // TODO: currently takes ownership of the command, not sure if it's ever relevant
    // to be able to reuse it after applying?
    pub fn apply(self, engine_state: &mut EngineState) -> Result<(), CommandError> {
        match self {
            Command::Activity(activity) => engine_state
                .submit_activity(activity)
                .map_err(CommandError::ActivityError),

            Command::EndTurn { entity } => {
                systems::combat::end_turn(engine_state, entity).map_err(CommandError::EndTurnError)
            }
        }
    }
}

#[derive(Debug)]
pub enum CommandError {
    ActivityError(ActivityError),
    EndTurnError(EndTurnError),
}
