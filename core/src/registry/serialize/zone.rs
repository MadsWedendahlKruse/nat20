use std::sync::Arc;

use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

use crate::{
    components::{
        actions::action::{ActionPhaseSpec, PhaseRequirement},
        id::ZoneId,
    },
    entities::zone::Zone,
    registry::serialize::{
        action::{
            ActionConditionDefinition, ActionPayloadComponentDefinition, ActionPayloadDefinition,
            ActionPhaseDefinition, PayloadDeliveryDefinition, PhaseTargetsDefinition,
        },
        parser::Evaluable,
        targeting::{AreaShapeDefinition, EntityFilterDefinition},
        variables::PARSER_VARIABLES,
    },
};

#[derive(Clone, Serialize, Deserialize, JsonSchema)]
#[serde(deny_unknown_fields)]
pub struct ZoneDefinition {
    pub id: ZoneId,
    pub shape: AreaShapeDefinition,
    /// Who the zone affects. Attitudes are towards the zone's owner
    pub allowed_targets: Vec<EntityFilterDefinition>,
    pub trigger: ZoneTriggerDefinition,
}

/// What happens to everyone the zone affects. The parts of an action's phase that make
/// sense for a zone: it's always immediate, and the zone decides who the targets are.
#[derive(Clone, Serialize, Deserialize, JsonSchema)]
#[serde(deny_unknown_fields)]
pub struct ZoneTriggerDefinition {
    #[serde(default)]
    pub condition: Option<ActionConditionDefinition>,
    pub components: Vec<ActionPayloadComponentDefinition>,
}

impl From<ZoneTriggerDefinition> for ActionPhaseSpec {
    fn from(value: ZoneTriggerDefinition) -> Self {
        ActionPhaseDefinition {
            requires: PhaseRequirement::None,
            condition: value.condition,
            payload: ActionPayloadDefinition {
                components: value.components,
                delivery: PayloadDeliveryDefinition::Immediate,
            },
            targets: PhaseTargetsDefinition::Inherited,
        }
        .into()
    }
}

impl From<ZoneDefinition> for Zone {
    fn from(value: ZoneDefinition) -> Self {
        let shape = value.shape;
        Self {
            id: value.id,
            shape: Arc::new(move |world, entity, action_context| {
                shape
                    .evaluate(world, entity, action_context, &PARSER_VARIABLES)
                    .expect("Failed to evaluate zone shape")
            }),
            allowed_entities: value.allowed_targets.into_iter().map(Into::into).collect(),
            trigger: value.trigger.into(),
        }
    }
}
