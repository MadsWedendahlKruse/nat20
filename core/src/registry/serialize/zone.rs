use std::sync::Arc;

use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

use crate::{
    components::id::ZoneId,
    entities::zone::Zone,
    registry::serialize::{
        action::{
            ActionPhaseDefinition, PayloadDeliveryDefinition, PhaseTargetsDefinition,
            validate_phase_sequence,
        },
        parser::Evaluable,
        targeting::{AreaShapeDefinition, EntityFilterDefinition},
        variables::PARSER_VARIABLES,
    },
};

#[derive(Clone, Serialize, Deserialize, JsonSchema)]
pub struct ZoneDefinition {
    pub id: ZoneId,
    pub shape: AreaShapeDefinition,
    /// Who the zone affects. Attitudes are towards the zone's owner
    pub allowed_targets: Vec<EntityFilterDefinition>,
    /// What happens to everyone the zone affects
    pub phases: Vec<ActionPhaseDefinition>,
}

impl ZoneDefinition {
    pub fn validate(&self) {
        assert!(!self.phases.is_empty(), "{}: a zone needs phases", self.id);
        for (index, phase) in self.phases.iter().enumerate() {
            assert!(
                matches!(phase.payload.delivery, PayloadDeliveryDefinition::Immediate),
                "{}: phase {index} must have `immediate` delivery, since a zone has \
                 nowhere to launch a projectile from",
                self.id
            );
            assert!(
                !matches!(phase.targets, PhaseTargetsDefinition::Shape { .. }),
                "{}: phase {index} can't target a shape, since the zone decides who's \
                 affected",
                self.id
            );
        }
        validate_phase_sequence(&self.id, false, self.phases.iter());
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
            phases: value.phases.into_iter().map(Into::into).collect(),
        }
    }
}
