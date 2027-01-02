use hecs::{Entity, World};
use serde::{Deserialize, Serialize};

use crate::{
    components::time::{Lifetime, TimeDuration, TurnBoundary},
    engine::action_prompt::ActionData,
};

/// On everything that was created by an action and disappears again by itself, like a
/// zone or a summoned creature
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Conjured {
    /// The action that created it, which is where it gets e.g. the spell save DC and slot
    /// level from. It belongs to whoever performed it.
    pub(crate) action: ActionData,
    /// Follows the clock of whoever it belongs to
    pub(crate) lifetime: Lifetime,
}

impl Conjured {
    /// Ends at the start of their turn
    pub fn new(world: &World, action: &ActionData, duration: TimeDuration) -> Self {
        Self {
            action: action.clone(),
            lifetime: Lifetime::until_turn_boundary(
                world,
                action.actor.id(),
                TurnBoundary::Start,
                duration,
            ),
        }
    }

    /// Might have left the world already, see `systems::conjured::has_ended`
    pub fn conjurer(&self) -> Entity {
        self.action.actor.id()
    }
}
