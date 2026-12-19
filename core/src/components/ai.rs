use hecs::Entity;
use serde::{Deserialize, Serialize};

use crate::{
    components::activity::Activity,
    engine::{action_prompt::ActionPrompt, command::PlayerId, engine_state::EngineState},
};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct PlayerControlledTag;

/// The player a creature belongs to. To find out who commands it right now, use
/// `systems::control::controller`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct ControlledBy(pub PlayerId);

pub trait AIController: Send + Sync + 'static {
    fn decide(
        &self,
        engine_state: &mut EngineState,
        prompt: &ActionPrompt,
        actor: Entity,
    ) -> Option<Activity>;
}
