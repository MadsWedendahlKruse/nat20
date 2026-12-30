use std::sync::Arc;

use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

use crate::{
    components::{
        actions::action::{ActionPhaseSpec, PhaseRequirement},
        id::{EffectId, ZoneId},
    },
    engine::event::EventKindTag,
    entities::zone::{Zone, ZoneTrigger},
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
    /// Everything the zone does
    pub rules: Vec<ZoneRuleDefinition>,
}

#[derive(Clone, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum ZoneRuleDefinition {
    /// Everyone the zone affects has this effect for as long as they're inside
    EffectWhileInside(EffectId),
    /// Something that happens to a creature inside when it does something
    Trigger(ZoneTriggerDefinition),
}

/// The parts of an action's phase that make sense for a zone: it's always immediate, and
/// the zone decides who the targets are.
#[derive(Clone, Serialize, Deserialize, JsonSchema)]
#[serde(deny_unknown_fields)]
pub struct ZoneTriggerDefinition {
    /// Event kinds that set it off, if their actor is inside. A creature only does that
    /// once per turn.
    pub events: Vec<EventKindTag>,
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
        let mut effects_while_inside = Vec::new();
        let mut triggers = Vec::new();
        for rule in value.rules {
            match rule {
                ZoneRuleDefinition::EffectWhileInside(effect_id) => {
                    effects_while_inside.push(effect_id)
                }
                ZoneRuleDefinition::Trigger(trigger) => {
                    for event in &trigger.events {
                        assert!(
                            event.has_single_actor(),
                            "{}: can't be triggered by {:?}, since it isn't about a single creature",
                            value.id,
                            event
                        );
                    }
                    triggers.push(ZoneTrigger {
                        events: trigger.events.clone(),
                        phase: trigger.into(),
                    });
                }
            }
        }

        let shape = value.shape;
        Self {
            id: value.id,
            shape: Arc::new(move |world, entity, action_context| {
                shape
                    .evaluate(world, entity, action_context, &PARSER_VARIABLES)
                    .expect("Failed to evaluate zone shape")
            }),
            allowed_entities: value.allowed_targets.into_iter().map(Into::into).collect(),
            effects_while_inside,
            triggers,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    #[should_panic(expected = "can't be triggered by RestFinished")]
    fn events_without_a_single_actor_are_rejected() {
        let definition: ZoneDefinition = serde_json::from_value(serde_json::json!({
            "id": "nat20_core::zone.test",
            "shape": { "emmanation": { "radius": "15 ft" } },
            "allowed_targets": [],
            "rules": [
                { "trigger": { "events": ["zone_entered", "rest_finished"], "components": [] } }
            ]
        }))
        .unwrap();
        let _ = Zone::from(definition);
    }
}
