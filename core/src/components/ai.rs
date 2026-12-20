use hecs::Entity;

use crate::{
    components::activity::Activity,
    engine::{action_prompt::ActionPrompt, engine_state::EngineState},
};

pub trait AIController: Send + Sync + 'static {
    fn decide(
        &self,
        engine_state: &mut EngineState,
        prompt: &ActionPrompt,
        actor: Entity,
    ) -> Option<Activity>;
}
