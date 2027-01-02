use hecs::Entity;
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

use crate::{
    components::{
        actions::targeting::TargetInstance, conjured::Conjured, faction::FactionSet, id::MonsterId,
        time::TimeDuration,
    },
    engine::{action_prompt::ActionData, engine_state::EngineState},
    entities::{
        common::{EntityTemplate, place_creature},
        creature::{MonsterTemplate, MonsterTemplateError},
    },
    systems::{self, combat::CombatState, geometry::Pose},
};

/// Creates a monster that fights for whoever performs the action
#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
#[serde(deny_unknown_fields)]
pub struct SummonPayload {
    pub monster: MonsterId,
    /// Ends at the start of the summoner's turn
    pub duration: TimeDuration,
}

pub struct SummonTemplate {
    pub payload: SummonPayload,
    pub action: ActionData,
    pub position: TargetInstance,
}

impl EntityTemplate for SummonTemplate {
    type TemplateError = MonsterTemplateError;

    fn spawn(
        &self,
        engine_state: &mut EngineState,
        id: Option<Entity>,
    ) -> Result<Entity, Self::TemplateError> {
        let template = MonsterTemplate {
            monster_id: self.payload.monster.clone(),
        };
        let summon = template.spawn(engine_state, id)?;

        let summoner = self.action.actor.id();
        let pose = self
            .position
            .position(&engine_state.world)
            .map_or_else(Pose::default, Pose::from);
        place_creature(engine_state, summon, &pose);

        let world = &mut engine_state.world;
        let conjured = Conjured::new(world, &self.action, self.payload.duration);
        systems::helpers::set_component(world, summon, conjured);
        let factions = systems::helpers::get_component_clone::<FactionSet>(world, summoner);
        systems::helpers::set_component(world, summon, factions);
        let owner = systems::control::owner(world, summoner);
        systems::control::set_owner(world, summon, owner).expect("Summon was just spawned");

        let combat_state = *systems::helpers::get_component::<CombatState>(world, summoner);
        if let CombatState::InCombat(encounter_id) = combat_state {
            systems::combat::join_encounter(engine_state, encounter_id, summon);
        }

        Ok(summon)
    }
}
