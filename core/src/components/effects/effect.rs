use std::{
    collections::{HashMap, HashSet},
    fmt::Debug,
    hash::Hash,
};

use hecs::{Entity, World};
use indexmap::IndexMap;
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use tracing::debug;
use uuid::Uuid;

use crate::{
    components::{
        actions::action::ActionConditionResolution,
        d20::{D20CheckDC, D20CheckKindTag},
        damage::AttackSource,
        effects::hooks::{
            ActionHook, ActionResultHook, ActionUsabilityHook, ApplyEffectHook, ArmorClassHook,
            AttackedHook, D20CheckHooks, DamageRollHook, DamageRollResultHook, DeathHook,
            EffectLifetimeHook, PostDamageMitigationHook, PreDamageMitigationHook, PreDeathHook,
            ResourceCostHook, RestHook, SpeedHook, TurnStartHook, UnapplyEffectHook,
        },
        id::{ActionId, EffectId, EntityIdentifier, IdProvider, ScriptId, SpellId},
        modifier::ModifierSource,
        saving_throw::SavingThrowKind,
        skill::Skill,
        time::{Lifetime, TimeDuration, TurnBoundary},
    },
    engine::event::{
        CallbackResult, EventCallback, EventFilter, EventKind, EventKindTag, ListenerSource,
    },
    registry::{
        registry::EffectsRegistry,
        serialize::{effect::EffectDefinition, script},
    },
    systems,
};

pub type EffectsMap = IndexMap<EffectInstanceId, EffectInstance>;

#[derive(Clone, Deserialize)]
#[serde(from = "EffectDefinition")]
pub struct Effect {
    pub id: EffectId,
    pub kind: EffectKind,
    pub description: String,
    pub replaces: Option<EffectId>,
    pub children: Vec<EffectId>,
    pub stacking_policy: EffectStackingPolicy,

    pub actions: Vec<EffectGrantedAction>,

    /// End conditions intrinsic to the effect (e.g. Rage ends when donning
    /// Heavy armor), instantiated for every application. Per-cast conditions
    /// (e.g. Hold Person's repeat save against the caster's DC) live on the
    /// `EffectInstanceTemplate` instead.
    pub end_conditions: Vec<EffectEndCondition>,

    // TODO: Do we need to differentiate between when an effect explicitly expires and when
    // the effect is removed from the character?
    // pub on_expire: EffectHook,
    pub on_apply: Option<ApplyEffectHook>,
    pub on_unapply: Option<UnapplyEffectHook>,
    pub on_effect_lifetime: Option<EffectLifetimeHook>,
    pub on_turn_start: Option<TurnStartHook>,
    pub on_skill_check: HashMap<Skill, D20CheckHooks>,
    pub on_saving_throw: HashMap<SavingThrowKind, D20CheckHooks>,
    pub on_attack_roll: HashMap<AttackSource, D20CheckHooks>,
    pub on_attacked: Option<AttackedHook>,
    pub on_armor_class: Option<ArmorClassHook>,
    pub on_speed: Option<SpeedHook>,
    pub pre_damage_roll: Option<DamageRollHook>,
    pub post_damage_roll: Option<DamageRollResultHook>,
    pub on_action: Option<ActionHook>,
    pub on_action_result: Option<ActionResultHook>,
    pub on_resource_cost: Option<ResourceCostHook>,
    pub on_action_usability: Option<ActionUsabilityHook>,
    pub pre_damage_mitigation: Option<PreDamageMitigationHook>,
    pub post_damage_mitigation: Option<PostDamageMitigationHook>,
    pub pre_death: Option<PreDeathHook>,
    pub on_death: Option<DeathHook>,
    pub on_rest: Option<RestHook>,
}

impl Effect {
    pub fn new(id: EffectId, kind: EffectKind, description: String) -> Self {
        Self {
            id,
            kind,
            description,
            replaces: None,
            children: Vec::new(),
            stacking_policy: EffectStackingPolicy::default(),

            actions: Vec::new(),
            end_conditions: Vec::new(),

            on_apply: None,
            on_unapply: None,
            on_effect_lifetime: None,
            on_turn_start: None,
            on_skill_check: HashMap::new(),
            on_saving_throw: HashMap::new(),
            on_attack_roll: HashMap::new(),
            on_attacked: None,
            on_armor_class: None,
            on_speed: None,
            pre_damage_roll: None,
            post_damage_roll: None,
            on_action: None,
            on_action_result: None,
            on_resource_cost: None,
            on_action_usability: None,
            pre_damage_mitigation: None,
            post_damage_mitigation: None,
            pre_death: None,
            on_death: None,
            on_rest: None,
        }
    }

    pub fn id(&self) -> &EffectId {
        &self.id
    }
}

impl IdProvider for Effect {
    type Id = EffectId;

    fn id(&self) -> &Self::Id {
        &self.id
    }
}

/// How to handle multiple instances of an effect with the same ID applied to
/// the same entity
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum EffectStackingPolicy {
    /// Each instance has its own applier, duration etc. and runs its own hooks, but they
    /// share the modifiers and granted actions, so those don't add up
    #[default]
    Coexist,
    /// Like `Coexist`, but each instance adds its own modifiers, so they do add up. They
    /// still share the granted actions
    Stack,
    /// Starts over with the new instance
    Replace,
    /// Keeps the instance that's already there
    RefreshDuration,
}

pub type EffectInstanceId = Uuid;

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EffectInstance {
    pub instance_id: EffectInstanceId,
    pub effect_id: EffectId,
    pub source: ModifierSource,
    applier: Option<EntityIdentifier>,
    pub action_resolution: ActionConditionResolution,
    pub lifetime: Lifetime,
    pub parent: Option<EffectInstanceId>,
    pub children: HashSet<EffectInstanceId>,
    pub end_condition: Option<EffectEndCondition>,
}

impl EffectInstance {
    pub fn new(
        effect_id: EffectId,
        source: ModifierSource,
        lifetime: Lifetime,
        applier: Option<EntityIdentifier>,
        action_resolution: ActionConditionResolution,
        end_condition: Option<EffectEndCondition>,
    ) -> Self {
        Self {
            instance_id: Uuid::new_v4(),
            effect_id,
            source,
            lifetime,
            applier,
            action_resolution,
            parent: None,
            children: HashSet::new(),
            end_condition,
        }
    }

    /// The instance together with its child effects, and their children. They're the same
    /// as their parent in every way but which effect it is.
    pub fn with_children(mut self) -> EffectsMap {
        let mut instances = EffectsMap::new();

        for child_effect_id in &self.effect().children {
            let child = Self {
                instance_id: Uuid::new_v4(),
                effect_id: child_effect_id.clone(),
                parent: Some(self.instance_id),
                children: HashSet::new(),
                ..self.clone()
            };

            self.children.insert(child.instance_id);
            instances.extend(child.with_children());
        }

        instances.insert(self.instance_id, self);
        instances
    }

    pub fn applier(&self, world: &World) -> Option<Entity> {
        self.applier?.live_entity(world)
    }

    pub fn effect(&self) -> &'static Effect {
        EffectsRegistry::get(&self.effect_id)
            .unwrap_or_else(|| panic!("Effect definition not found for ID `{}`", self.effect_id))
    }

    /// What the effect's modifiers are stored under
    pub fn modifier_source(&self) -> ModifierSource {
        match self.effect().stacking_policy {
            EffectStackingPolicy::Stack => {
                ModifierSource::EffectInstance(self.effect_id.clone(), self.instance_id)
            }
            EffectStackingPolicy::Coexist
            | EffectStackingPolicy::Replace
            | EffectStackingPolicy::RefreshDuration => {
                ModifierSource::Effect(self.effect_id.clone())
            }
        }
    }

    pub fn is_permanent(&self) -> bool {
        matches!(self.lifetime, Lifetime::Permanent)
    }

    pub fn is_parent(&self) -> bool {
        self.parent.is_none()
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
pub struct EffectInstanceTemplate {
    pub effect_id: EffectId,
    pub lifetime: EffectLifetimeTemplate,
    #[serde(default)]
    pub end_condition: Option<EffectEndCondition>,
}

impl EffectInstanceTemplate {
    pub fn instantiate(
        &self,
        world: &World,
        applier: EntityIdentifier,
        target: Entity,
        source: ModifierSource,
        action_resolution: ActionConditionResolution,
    ) -> EffectInstance {
        EffectInstance::new(
            self.effect_id.clone(),
            source,
            self.lifetime.instantiate(world, applier.id(), target),
            Some(applier),
            action_resolution,
            self.end_condition.clone(),
        )
    }

    pub fn effect(&self) -> &Effect {
        EffectsRegistry::get(&self.effect_id)
            .unwrap_or_else(|| panic!("Effect definition not found for ID `{}`", self.effect_id))
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum EffectKind {
    Buff,
    Debuff,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum EffectEntiyReference {
    Applier,
    Target,
}

impl EffectEntiyReference {
    pub fn resolve(&self, applier: Entity, target: Entity) -> Entity {
        match self {
            EffectEntiyReference::Applier => applier,
            EffectEntiyReference::Target => target,
        }
    }
}

/// Effect lifetimes are unique in the sense that they can refer to different entities,
/// but those entities are only known at runtime. Therefore, we need a template
/// that can be instantiated into a concrete `Lifetime` when the effect is applied.
#[derive(Debug, Clone, Copy, PartialEq, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum EffectLifetimeTemplate {
    Permanent,
    TurnBoundary {
        entity: EffectEntiyReference,
        boundary: TurnBoundary,
        duration: TimeDuration,
    },
}

impl EffectLifetimeTemplate {
    pub fn instantiate(&self, world: &World, applier: Entity, target: Entity) -> Lifetime {
        match self {
            EffectLifetimeTemplate::Permanent => Lifetime::Permanent,

            EffectLifetimeTemplate::TurnBoundary {
                entity,
                boundary,
                duration,
            } => Lifetime::until_turn_boundary(
                world,
                entity.resolve(applier, target),
                *boundary,
                *duration,
            ),
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
pub struct EffectEndCondition {
    /// The filter that determines when this end condition is triggered.
    pub event_filter: EffectEventFilter,
    /// The action to perform when this end condition is triggered.
    pub on_trigger: EffectEndVerb,
}

#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum EffectEventFilter {
    TurnBoundary {
        entity: EffectEntiyReference,
        boundary: TurnBoundary,
    },
    /// A d20 roll of a given flavor was made, optionally by and/or against a
    /// specific entity. The bread and butter of "until the next roll" effects
    /// (Studied Attacks, Vex/Sap, Sundering Blow).
    D20Check {
        kind: D20CheckKindTag,
        /// Who makes the roll. `None` matches any roller.
        #[serde(default)]
        roller: Option<EffectEntiyReference>,
        /// Who the roll is made against. Only attack rolls have a target, so a
        /// filter with `against` never matches saving throws or skill checks.
        #[serde(default)]
        against: Option<EffectEntiyReference>,
    },
    Script {
        /// Event kinds this filter can match
        events: Vec<EventKindTag>,
        #[serde(deserialize_with = "script::event_filter")]
        script: ScriptId,
    },
}

impl EffectEventFilter {
    pub fn kinds(&self) -> Vec<EventKindTag> {
        match self {
            EffectEventFilter::TurnBoundary { boundary, .. } => vec![match boundary {
                TurnBoundary::Start => EventKindTag::TurnStarted,
                TurnBoundary::End => EventKindTag::TurnEnded,
            }],
            EffectEventFilter::D20Check { .. } => vec![EventKindTag::D20CheckPerformed],
            EffectEventFilter::Script { events, .. } => events.clone(),
        }
    }

    pub fn instantiate(&self, applier: Entity, target: Entity) -> EventFilter {
        match self {
            EffectEventFilter::TurnBoundary { entity, boundary } => {
                let entity = entity.resolve(applier, target);
                let boundary = *boundary;
                EventFilter::new(move |event| match (&event.kind, boundary) {
                    (EventKind::TurnStarted { entity: e }, TurnBoundary::Start)
                    | (EventKind::TurnEnded { entity: e }, TurnBoundary::End) => e.id() == entity,
                    _ => false,
                })
            }

            EffectEventFilter::D20Check {
                kind,
                roller,
                against,
            } => {
                let kind = *kind;
                let roller = roller.map(|entity| entity.resolve(applier, target));
                let against = against.map(|entity| entity.resolve(applier, target));
                EventFilter::new(move |event| {
                    let EventKind::D20CheckPerformed { actor, dc, .. } = &event.kind else {
                        return false;
                    };

                    if D20CheckKindTag::from(dc.kind()) != kind {
                        return false;
                    }

                    if roller.is_some_and(|roller| roller != actor.id()) {
                        return false;
                    }

                    match (against, dc) {
                        (None, _) => true,
                        (Some(against), D20CheckDC::AttackRoll { target, .. }) => {
                            against == target.id()
                        }
                        (Some(_), _) => false,
                    }
                })
            }

            EffectEventFilter::Script { events, script } => {
                let events = events.clone();
                let script = script.clone();
                EventFilter::new(move |event| {
                    events.contains(&EventKindTag::from(&event.kind))
                        && systems::scripts::evaluate_event_filter(&script, event, applier, target)
                })
            }
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum EffectEndVerb {
    /// Remove the effect instance when the event fires
    Remove,
    /// Re-roll the applying action's condition and remove the effect on a
    /// success (e.g. Hold Person's repeat save)
    RepeatApplyCondition,
}

impl EffectEndVerb {
    pub fn callback(&self) -> EventCallback {
        match self {
            EffectEndVerb::Remove => remove_effect_callback(),
            EffectEndVerb::RepeatApplyCondition => repeat_apply_condition_callback(),
        }
    }
}

fn remove_effect_callback() -> EventCallback {
    EventCallback::new(|engine_state, _event, source| {
        let ListenerSource::EffectInstance { id, entity } = source else {
            return CallbackResult::None;
        };
        systems::effects::remove_effect(engine_state, *entity, id);
        CallbackResult::None
    })
}

fn repeat_apply_condition_callback() -> EventCallback {
    EventCallback::new(move |engine_state, event, source| {
        let ListenerSource::EffectInstance { id, entity } = source.clone() else {
            return CallbackResult::None;
        };

        debug!(
            "Checking end condition for effect instance {:?} on entity {:?} in response to event {:?}",
            id, entity, event
        );

        let instance = systems::effects::effects(&engine_state.world, entity)
            .get(&id)
            .unwrap()
            .clone();
        let instance_id = id;

        match &instance.action_resolution {
            ActionConditionResolution::Unconditional => { /* No check to repeat */ }

            ActionConditionResolution::Conditional {
                dc: _dc @ (D20CheckDC::AttackRoll { .. } | D20CheckDC::Skill { .. }),
                ..
            } => {
                // TODO: Is this used anywhere?
                todo!(
                    "Repeat apply condition for attack roll or skill check DCs is not yet implemented"
                );
            }

            ActionConditionResolution::Conditional {
                dc: dc @ D20CheckDC::SavingThrow { .. },
                ..
            } => {
                let event = systems::d20::check(engine_state, entity, dc);
                engine_state.process_event_with_response_callback(
                    event,
                    EventCallback::new(move |engine_state, event, _| {
                        if let EventKind::D20CheckResolved { result, dc, .. } = &event.kind
                            && result.is_success(dc)
                        {
                            systems::effects::remove_effect(engine_state, entity, &instance_id);
                        }
                        CallbackResult::None
                    }),
                );
            }
        }

        CallbackResult::None
    })
}

/// Whether an effect's modifiers and granted actions are being added or removed
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum EffectPhase {
    Apply,
    Unapply,
}

/// Represents an action that is granted by an effect, such as a spell or a special action.
#[derive(Clone, Debug, PartialEq, Eq, Hash, Serialize, Deserialize, JsonSchema)]
#[serde(untagged)]
pub enum EffectGrantedAction {
    Action { id: ActionId },
    Spell { id: SpellId, level: u8 },
}
