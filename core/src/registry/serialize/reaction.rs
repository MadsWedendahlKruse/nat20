use std::{
    collections::HashMap,
    fmt::Display,
    str::FromStr,
    sync::{Arc, LazyLock},
};

use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use tracing::debug;

use crate::{
    components::{
        actions::reaction::{
            ReactionBody, ReactionBodyFunction, ReactionResult, ReactionTargets, ReactionTrigger,
            ReactionTriggerFunction,
        },
        id::ScriptId,
        resource::ResourceAmountMap,
    },
    engine::{
        action_prompt::ActionData,
        engine_state::EngineState,
        event::{Event, EventKind, EventKindTag},
    },
    registry::{
        registry::rules,
        registry_reference::{self, RegistryReference},
        serialize::{schema::impl_string_schema, targeting::TargetingDefinition},
    },
    scripts::script::ScriptFunction,
    systems,
};

impl_string_schema!(
    ReactionTriggerScript,
    "ReactionTriggerScript",
    "description": "Script id of a Lua reaction trigger, e.g. `nat20_core::script.shield`.",
    "examples": ["nat20_core::script.shield"]
);

impl_string_schema!(
    ReactionBodyDefinition,
    "ReactionBody",
    "description": "Script id of a Lua reaction body, e.g. `nat20_core::script.shield`, \
         or the built-in `cancel_event`.",
    "examples": ["nat20_core::script.shield", "cancel_event"]
);

static REACTION_TRIGGER_DEFAULTS: LazyLock<HashMap<String, Arc<ReactionTriggerFunction>>> =
    LazyLock::new(HashMap::new);

static REACTION_BODY_DEFAULTS: LazyLock<HashMap<String, Arc<ReactionBodyFunction>>> =
    LazyLock::new(|| {
        HashMap::from([(
            "cancel_event".to_string(),
            Arc::new(
                |engine_state: &mut EngineState, reaction_data: &ActionData, event: &mut Event| {
                    debug!("Cancelling event with ID {} due to reaction", event.id);

                    // TODO: Bit of a hack to comply with Counterspell
                    let resources_refunded =
                        if let EventKind::ActionRequested { action } = &event.kind {
                            debug!(
                                "Refunding non-standard resources for cancelled action: {:?}",
                                action
                            );
                            let mut resources_to_refund = action.resource_cost.clone();
                            for resource in rules().default_resources.keys() {
                                resources_to_refund.remove(&resource);
                            }
                            let _ = systems::resources::restore(
                                &mut engine_state.world,
                                action.actor.id(),
                                &resources_to_refund,
                            );
                            resources_to_refund
                        } else {
                            ResourceAmountMap::new()
                        };

                    Some(ReactionResult::CancelEvent {
                        event: event.clone(),
                        resources_refunded,
                    })
                },
            ) as Arc<ReactionBodyFunction>,
        )])
    });

#[derive(Clone, Serialize, Deserialize)]
#[serde(try_from = "String", into = "String")]
pub struct ReactionTriggerScript {
    pub raw: String,
    pub function: Arc<ReactionTriggerFunction>,
    pub script: Option<ScriptId>,
}

impl FromStr for ReactionTriggerScript {
    type Err = String;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        if let Some(function) = REACTION_TRIGGER_DEFAULTS.get(s) {
            return Ok(ReactionTriggerScript {
                raw: s.to_string(),
                function: function.clone(),
                script: None,
            });
        }

        let script_id: ScriptId = s.parse().map_err(|_| {
            format!(
                "Failed to parse reaction trigger: '{}'. Not found in defaults and not a valid script ID.",
                s
            )
        })?;

        registry_reference::record_reference(|| {
            RegistryReference::Script(script_id.clone(), vec![ScriptFunction::ReactionTrigger])
        });

        let script = Some(script_id.clone());

        Ok(ReactionTriggerScript {
            raw: s.to_string(),
            function: Arc::new(move |engine_state, reactor, event| {
                systems::scripts::evaluate_reaction_trigger(
                    &script_id,
                    engine_state,
                    *reactor,
                    event,
                )
            }),
            script,
        })
    }
}

impl TryFrom<String> for ReactionTriggerScript {
    type Error = String;

    fn try_from(value: String) -> Result<Self, Self::Error> {
        value.parse()
    }
}

impl From<ReactionTriggerScript> for String {
    fn from(trigger: ReactionTriggerScript) -> Self {
        trigger.raw
    }
}

#[derive(Clone, Serialize, Deserialize, JsonSchema)]
pub struct ReactionTriggerDefinition {
    pub script: ReactionTriggerScript,
    /// Event kinds that can trigger this reaction, checked before the
    /// trigger script runs.
    pub events: Vec<EventKindTag>,
    pub targets: ReactionTargets,
}

impl ReactionTriggerDefinition {
    pub fn validate_targets(&self, id: &dyn Display, targeting: &TargetingDefinition) {
        assert_eq!(
            self.targets == ReactionTargets::Reactor,
            targeting.is_self_target(),
            "{}: reaction `targets: reactor` goes with `self` targeting, and only with it",
            id
        );
    }
}

impl From<ReactionTriggerDefinition> for ReactionTrigger {
    fn from(def: ReactionTriggerDefinition) -> Self {
        ReactionTrigger {
            events: def.events,
            function: def.script.function,
            targets: def.targets,
        }
    }
}

#[derive(Clone, Serialize, Deserialize)]
#[serde(try_from = "String", into = "String")]
pub struct ReactionBodyDefinition {
    pub raw: String,
    pub function: Arc<ReactionBodyFunction>,
    pub script: Option<ScriptId>,
}

impl FromStr for ReactionBodyDefinition {
    type Err = String;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        if let Some(function) = REACTION_BODY_DEFAULTS.get(s) {
            return Ok(ReactionBodyDefinition {
                raw: s.to_string(),
                function: function.clone(),
                script: None,
            });
        }

        let script_id: ScriptId = s.parse().map_err(|_| {
            format!(
                "Failed to parse reaction body: '{}'. Not a valid script ID.",
                s
            )
        })?;

        registry_reference::record_reference(|| {
            RegistryReference::Script(script_id.clone(), vec![ScriptFunction::ReactionBody])
        });

        let script = Some(script_id.clone());

        Ok(ReactionBodyDefinition {
            raw: s.to_string(),
            function: Arc::new(move |engine_state, reaction_data, event| {
                systems::scripts::evaluate_reaction_body(
                    &script_id,
                    engine_state,
                    reaction_data,
                    event,
                );
                None
            }),
            script,
        })
    }
}

impl TryFrom<String> for ReactionBodyDefinition {
    type Error = String;

    fn try_from(value: String) -> Result<Self, Self::Error> {
        value.parse()
    }
}

impl From<ReactionBodyDefinition> for String {
    fn from(body: ReactionBodyDefinition) -> Self {
        body.raw
    }
}

impl From<ReactionBodyDefinition> for ReactionBody {
    fn from(val: ReactionBodyDefinition) -> Self {
        ReactionBody::new(val.function)
    }
}
