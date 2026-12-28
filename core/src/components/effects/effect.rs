use std::{
    collections::{HashMap, HashSet},
    fmt::Debug,
    hash::Hash,
    time::Duration,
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
        time::{EntityClock, TimeDuration, TurnBoundary},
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
    #[default]
    Stack,
    Replace,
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
    pub lifetime: EffectLifetime,
    pub parent: Option<EffectInstanceId>,
    pub children: HashSet<EffectInstanceId>,
    pub end_condition: Option<EffectEndCondition>,
}

impl EffectInstance {
    fn new(
        effect_id: EffectId,
        source: ModifierSource,
        lifetime: EffectLifetime,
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

    pub fn applier(&self, world: &World) -> Option<Entity> {
        self.applier?.live_entity(world)
    }

    pub fn effect(&self) -> &Effect {
        EffectsRegistry::get(&self.effect_id)
            .unwrap_or_else(|| panic!("Effect definition not found for ID `{}`", self.effect_id))
    }

    pub fn is_permanent(&self) -> bool {
        matches!(self.lifetime, EffectLifetime::Permanent)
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
    /// Return multiple instantiated effects in case the effect spawns child effects.
    pub fn instantiate(
        &self,
        world: &World,
        applier: EntityIdentifier,
        target: Entity,
        source: ModifierSource,
        action_resolution: ActionConditionResolution,
    ) -> (EffectInstanceId, EffectsMap) {
        let parent_lifetime = self.lifetime.instantiate(world, applier.id(), target);
        let mut parent_instance = EffectInstance::new(
            self.effect_id.clone(),
            source.clone(),
            parent_lifetime,
            Some(applier),
            action_resolution.clone(),
            self.end_condition.clone(),
        );
        let parent_id = parent_instance.instance_id;

        let mut instances = EffectsMap::new();

        // Instantiate child effects
        let effect_definition = self.effect();
        for child_effect_id in &effect_definition.children {
            let child_template = EffectInstanceTemplate {
                effect_id: child_effect_id.clone(),
                lifetime: self.lifetime, // Child effects inherit the same lifetime template
                end_condition: self.end_condition.clone(),
            };

            let (child_root_id, child_instances) = child_template.instantiate(
                world,
                applier,
                target,
                source.clone(),
                action_resolution.clone(),
            );

            // Register only the *root* child as a direct child of the parent
            parent_instance.children.insert(child_root_id);

            // Merge the subtree into `instances`, preserving IDs and parent links.
            // Only override the root child’s parent to point at `parent_id`.
            for (instance_id, mut instance) in child_instances {
                if instance_id == child_root_id {
                    instance.parent = Some(parent_id);
                }
                instances.insert(instance_id, instance);
            }
        }

        instances.insert(parent_id, parent_instance);
        (parent_id, instances)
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

#[derive(Debug, Clone, Copy, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum EffectLifetime {
    Permanent,

    /// Expires once `entity`'s clock reaches `expires_at`, as counted at the Start/End
    /// of its turns
    TurnBoundary {
        entity: Entity,
        boundary: TurnBoundary,
        duration: TimeDuration,
        expires_at: Duration,
    },
}

fn clock_time(world: &World, entity: Entity, boundary: TurnBoundary) -> Option<Duration> {
    let clock = world.get::<&EntityClock>(entity).ok()?;
    Some(clock.time(boundary))
}

impl EffectLifetime {
    pub fn duration(&self) -> TimeDuration {
        match self {
            EffectLifetime::Permanent => TimeDuration::permanent(),
            EffectLifetime::TurnBoundary { duration, .. } => *duration,
        }
    }

    /// `None` if there's no clock to compare with, i.e. in a sandbox without the entity
    /// the lifetime belongs to
    pub fn remaining(&self, world: &World) -> Option<TimeDuration> {
        match self {
            EffectLifetime::Permanent => Some(TimeDuration::permanent()),
            EffectLifetime::TurnBoundary {
                entity,
                boundary,
                expires_at,
                ..
            } => {
                let time = clock_time(world, *entity, *boundary)?;
                Some(expires_at.saturating_sub(time).into())
            }
        }
    }

    pub fn is_expired(&self, world: &World) -> bool {
        self.remaining(world)
            .is_some_and(|remaining| remaining.as_turns() == 0)
    }

    /// Changes how long it lasts, as if it had been that long from the beginning
    pub fn set_duration(&mut self, new_duration: TimeDuration) {
        if let EffectLifetime::TurnBoundary {
            duration,
            expires_at,
            ..
        } = self
        {
            *expires_at = (*expires_at + Duration::from(new_duration))
                .saturating_sub(Duration::from(*duration));
            *duration = new_duration;
        }
    }

    pub fn extend(&mut self, world: &World, additional_duration: &TimeDuration) {
        if let Some(remaining) = self.remaining(world) {
            // A permanent one is already as long as it gets
            let turns = remaining
                .as_turns()
                .saturating_add(additional_duration.as_turns());
            self.set_remaining(
                world,
                TimeDuration::from_turns(turns.min(self.duration().as_turns())),
            );
        }
    }

    pub fn refresh(&mut self, world: &World) {
        self.set_remaining(world, self.duration());
    }

    fn set_remaining(&mut self, world: &World, remaining: TimeDuration) {
        if let EffectLifetime::TurnBoundary {
            entity,
            boundary,
            expires_at,
            ..
        } = self
            && let Some(time) = clock_time(world, *entity, *boundary)
        {
            *expires_at = time + Duration::from(remaining);
        }
    }

    /// Follows another boundary from now on, without changing how much time is left
    pub fn handover(&mut self, world: &World, to: Entity, to_boundary: TurnBoundary) {
        let Some(remaining) = self.remaining(world) else {
            return;
        };
        if let EffectLifetime::TurnBoundary {
            entity, boundary, ..
        } = self
        {
            *entity = to;
            *boundary = to_boundary;
            self.set_remaining(world, remaining);
        }
    }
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
/// that can be instantiated into a concrete `EffectLifetime` when the effect is applied.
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
    pub fn instantiate(&self, world: &World, applier: Entity, target: Entity) -> EffectLifetime {
        match self {
            EffectLifetimeTemplate::Permanent => EffectLifetime::Permanent,

            EffectLifetimeTemplate::TurnBoundary {
                entity,
                boundary,
                duration,
            } => {
                let entity = match entity {
                    EffectEntiyReference::Applier => applier,
                    EffectEntiyReference::Target => target,
                };
                let time =
                    systems::helpers::get_component::<EntityClock>(world, entity).time(*boundary);
                EffectLifetime::TurnBoundary {
                    entity,
                    boundary: *boundary,
                    duration: *duration,
                    expires_at: time + Duration::from(*duration),
                }
            }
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
            EffectEventFilter::TurnBoundary { .. } => vec![EventKindTag::TurnBoundary],
            EffectEventFilter::D20Check { .. } => vec![EventKindTag::D20CheckPerformed],
            EffectEventFilter::Script { events, .. } => events.clone(),
        }
    }

    pub fn instantiate(&self, applier: Entity, target: Entity) -> EventFilter {
        match self {
            EffectEventFilter::TurnBoundary { entity, boundary } => {
                let entity = entity.resolve(applier, target);
                EventFilter::new({
                    let entity = entity;
                    let boundary = *boundary;
                    move |event| {
                        if let EventKind::TurnBoundary {
                            entity: e,
                            boundary: b,
                        } = &event.kind
                        {
                            e.id() == entity && *b == boundary
                        } else {
                            false
                        }
                    }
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

/// Represents an action that is granted by an effect, such as a spell or a special action.
#[derive(Clone, Debug, PartialEq, Eq, Hash, Serialize, Deserialize, JsonSchema)]
#[serde(untagged)]
pub enum EffectGrantedAction {
    Action { id: ActionId },
    Spell { id: SpellId, level: u8 },
}
