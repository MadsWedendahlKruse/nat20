use std::hash::Hash;

use hecs::Entity;
use serde::{Deserialize, Serialize};

use crate::{
    components::{
        actions::targeting::EntityFilter,
        effects::effect::EffectInstanceId,
        id::{EffectId, EntityIdentifier},
        modifier::ModifierSource,
    },
    engine::{action_prompt::ActionExecutionInstanceId, engine_state::EngineState},
    systems::{self},
};

pub const CONCENTRATION_SAVING_THROW_DC_DEFAULT: i32 = 10;

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ConcentrationInstance {
    Effect {
        entity: Entity,
        effect: EffectId,
        instance: EffectInstanceId,
    },
    /// Something conjured, which disappears once they're no longer concentrating on it
    Entity(EntityIdentifier),
}

impl ConcentrationInstance {
    pub fn break_concentration(&self, engine_state: &mut EngineState) {
        match self {
            ConcentrationInstance::Effect {
                entity, instance, ..
            } => {
                systems::effects::remove_effect(engine_state, *entity, instance);
            }

            ConcentrationInstance::Entity(entity) => {
                // Creatures leave in their own update instead. They might be attacking right
                // now, or be one of the targets that made the caster lose concentration.
                let is_creature =
                    |entity| EntityFilter::Creatures.matches(&engine_state.world, entity, None);
                if let Some(entity) = entity.live_entity(&engine_state.world)
                    && !is_creature(entity)
                {
                    let _ = engine_state.despawn(entity);
                }
            }
        }
    }
}

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct ConcentrationTracker {
    instances: Vec<ConcentrationInstance>,
    action_instance: Option<ActionExecutionInstanceId>,
    concentration_blockers: Vec<ModifierSource>,
}

impl ConcentrationTracker {
    pub fn instances(&self) -> &Vec<ConcentrationInstance> {
        &self.instances
    }

    pub fn add_instance(
        &mut self,
        instance: ConcentrationInstance,
        action_instance: &ActionExecutionInstanceId,
    ) -> Result<(), ConcentrationError> {
        self.can_concentrate()?;
        self.instances.push(instance);
        self.action_instance = Some(*action_instance);
        Ok(())
    }

    /// In most cases we would want to remove all instances at once, but if e.g.
    /// a spell applies effects to multiple targets, and one of the targets dies,
    /// then we need to be able to remove just that one instance.
    pub fn remove_instances(&mut self, should_remove: impl Fn(&ConcentrationInstance) -> bool) {
        self.instances.retain(|instance| !should_remove(instance));
        if self.instances.is_empty() {
            self.action_instance = None;
        }
    }

    pub fn is_concentrating(&self) -> bool {
        !self.instances.is_empty()
    }

    pub fn take_instances(&mut self) -> Vec<ConcentrationInstance> {
        self.action_instance = None;
        std::mem::take(&mut self.instances)
    }

    pub fn action_instance(&self) -> Option<&ActionExecutionInstanceId> {
        self.action_instance.as_ref()
    }

    pub fn can_concentrate(&self) -> Result<(), ConcentrationError> {
        if self.concentration_blockers.is_empty() {
            Ok(())
        } else {
            Err(ConcentrationError::ConcentrationBlocked(
                self.concentration_blockers.clone(),
            ))
        }
    }

    pub fn concentration_blockers(&self) -> &Vec<ModifierSource> {
        &self.concentration_blockers
    }

    pub fn block_concentration(&mut self, source: ModifierSource) {
        self.concentration_blockers.push(source);
    }

    pub fn unblock_concentration(&mut self, source: &ModifierSource) {
        self.concentration_blockers.retain(|s| s != source);
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum ConcentrationError {
    ConcentrationBlocked(Vec<ModifierSource>),
}
