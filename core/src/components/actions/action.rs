use std::{
    collections::{BTreeMap, HashMap},
    fmt::Debug,
    sync::{Arc, LazyLock, Mutex},
};

use hecs::{Entity, World};
use kinded::Kinded;
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

use crate::{
    components::{
        actions::{
            execution::PhaseState,
            reaction::{ReactionBody, ReactionResult, ReactionTrigger},
            targeting::{AreaShape, TargetInstance, TargetingContext},
        },
        d20::{D20Check, D20CheckDC, D20CheckOutcome, D20CheckResult},
        damage::{AttackSource, DamageMitigationResult, DamageRoll, DamageRollResult},
        effects::effect::EffectInstanceTemplate,
        health::life_state::LifeState,
        id::{
            ActionId, ActionVariantId, EffectId, EntityIdentifier, IdProvider, ItemId, ScriptId,
            SpellId,
        },
        items::equipment::slots::EquipmentSlot,
        modifier::{ModifierMap, ModifierResult},
        resource::{RechargeRule, ResourceAmountMap},
        saving_throw::SavingThrowKind,
        spells::spellbook::SpellSource,
    },
    engine::{
        action_prompt::ActionData,
        engine_state::EngineState,
        event::{Event, EventKind},
    },
    entities::projectile::ProjectileTrajectory,
    registry::{
        registry::{self, ActionVariantsRegistry, ActionsRegistry},
        serialize::action::ActionDefinition,
    },
    systems::{
        self,
        geometry::{Displacement, DisplacementTemplate},
    },
};

pub type DamageFunction = dyn Fn(&World, Entity, &ActionContext) -> DamageRoll + Send + Sync;
pub type AttackRollFunction =
    dyn Fn(&World, Entity, Entity, &ActionContext) -> (AttackSource, D20Check) + Send + Sync;
pub type SavingThrowFunction = dyn Fn(&World, Entity, &ActionContext) -> D20CheckDC + Send + Sync;
pub type HealingFunction = dyn Fn(&World, Entity, &ActionContext) -> ModifierMap + Send + Sync;
pub type TargetingFunction =
    dyn Fn(&World, Entity, &ActionContext) -> TargetingContext + Send + Sync;
pub type DisplacementFunction =
    dyn Fn(&World, Entity, &ActionContext) -> DisplacementTemplate + Send + Sync;
pub type AreaShapeFunction = dyn Fn(&World, Entity, &ActionContext) -> AreaShape + Send + Sync;
/// Return an optional string describing why the action is not usable, or None if the action is usable.
pub type ActionUsabilityFunction =
    dyn Fn(&EngineState, Entity, &ActionId, &ActionContext) -> Option<String> + Send + Sync;
/// Same, but for conditions that depend on who is being targeted, e.g. Brutal Strike
/// needs Advantage on the attack roll against *this* target.
pub type TargetUsabilityFunction =
    dyn Fn(&EngineState, Entity, Entity, &ActionId, &ActionContext) -> Option<String> + Send + Sync;

#[derive(Clone, Deserialize)]
#[serde(from = "ActionDefinition")]
pub struct Action {
    pub id: ActionId,
    pub description: String,
    pub kind: ActionKind,
    pub targeting: Arc<TargetingFunction>,
    /// e.g. Action, Bonus Action, Reaction
    pub resource_cost: ResourceAmountMap,
    /// Optional cooldown for the action
    pub cooldown: Option<RechargeRule>,
    /// The contexts in which this action can be performed. For example, a weapon
    /// attack can be performed with both the main-hand or the offhand. If left
    /// empty, the default context is used, which is appropriate for actions like
    /// `Dash` or `Action Surge`, which don't require a specific context
    pub contexts: Vec<ActionContext>,
    /// If the action is a reaction, this will describe what triggers the reaction.
    pub reaction_trigger: Option<ReactionTrigger>,
    /// Timeline describing the sequence of events that occur when performing the
    /// action, which can be used to synchronize animations and other visual effects.
    pub timeline: ActionTimeline,
    /// In case the action requires some custom logic to determine whether it can be
    /// performed, besides the regular resource cost and cooldown checks, this function
    /// can be used to provide that logic, e.g. Rage can only be used if the character
    /// is not wearing heavy armor
    pub usability: Option<Arc<ActionUsabilityFunction>>,
    /// Like `usability`, but checked per entity target once one has been chosen
    pub target_usability: Option<Arc<TargetUsabilityFunction>>,
}

impl Action {
    pub fn perform(
        &self,
        engine_state: &mut EngineState,
        action_data: &ActionData,
    ) -> Vec<PhaseState> {
        let hooks = systems::effects::effects(&engine_state.world, action_data.actor.id())
            .collect_hooks(|effect| effect.on_action.as_ref());
        for hook in hooks {
            hook(engine_state, action_data);
        }

        self.kind.perform(engine_state, action_data)
    }

    pub fn id(&self) -> &ActionId {
        &self.id
    }

    pub fn kind(&self) -> &ActionKind {
        &self.kind
    }

    pub fn targeting(
        &self,
    ) -> &Arc<dyn Fn(&World, Entity, &ActionContext) -> TargetingContext + Send + Sync> {
        &self.targeting
    }

    pub fn resource_cost(&self) -> &ResourceAmountMap {
        &self.resource_cost
    }

    pub fn is_reaction(&self) -> bool {
        // I can't think of any reactions that don't have a reaction trigger, so
        // this is probably a sufficient check?
        self.reaction_trigger.is_some()
    }
}

impl IdProvider for Action {
    type Id = ActionId;

    fn id(&self) -> &Self::Id {
        &self.id
    }
}

impl Debug for Action {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Action")
            .field("id", &self.id)
            .field("kind", &self.kind)
            .field("resource_cost", &self.resource_cost)
            .field("cooldown", &self.cooldown)
            .finish()
    }
}

impl PartialEq for Action {
    fn eq(&self, other: &Self) -> bool {
        // TODO: For now we just assume actions are equal if their IDs are the same.
        self.id == other.id
    }
}

#[derive(Clone)]
pub enum ActionKind {
    Standard {
        phases: Vec<ActionPhaseSpec>,
    },
    Variant {
        /// Phase(s) that all the variants share
        phases: Vec<ActionPhaseSpec>,
        variants: Vec<ActionVariantId>,
    },
    Reaction {
        body: ReactionBody,
    },
}

impl ActionKind {
    pub fn perform(
        &self,
        engine_state: &mut EngineState,
        action_data: &ActionData,
    ) -> Vec<PhaseState> {
        let mut phases = Vec::new();

        match self {
            ActionKind::Standard { .. } | ActionKind::Variant { .. } => {
                let specs = self.phases(action_data.variant.as_ref());
                let outcomes = Arc::new(PhaseOutcomes::default());
                for (phase_index, spec) in specs.iter().enumerate() {
                    for (target_index, target) in action_data.targets.iter().enumerate() {
                        phases.push(PhaseState::new(
                            engine_state,
                            action_data,
                            spec,
                            target.clone(),
                            (phase_index, target_index),
                            Arc::clone(&outcomes),
                        ));
                    }
                }
            }

            ActionKind::Reaction { body } => {
                // TODO: Definitely feels like a hack to bypass the whole action
                // execution system like this, but if an entity wants to react to
                // their own event in the middle of an action, then the execution
                // pipeline will overwrite the current action with the new reaction

                let result = body.execute(engine_state, action_data);

                let entity_targets = action_data
                    .targets
                    .iter()
                    .filter_map(|target_instance| match target_instance {
                        TargetInstance::Entity { entity, .. } => Some(entity.clone()),
                        _ => None,
                    })
                    .collect::<Vec<_>>();

                let target = entity_targets.first().unwrap_or(&action_data.actor);
                engine_state.process_event(Event::new(EventKind::ActionResult {
                    result: ActionResult {
                        target: target.clone(),
                        components: vec![ActionResultComponent::Reaction(result)],
                    },
                    actor: Some(action_data.actor.clone()),
                    action: Some(action_data.action_id.clone()),
                }));

                let scope = engine_state.scope_id_for_entity(action_data.actor.id());

                if let Some(trigger_event) = &action_data.trigger_event {
                    engine_state
                        .prompts
                        .scope_mut(scope)
                        .clear_blocker(trigger_event, action_data.actor.id());
                }

                engine_state.resume_pending_events_if_ready(scope);
            }
        }

        phases
    }

    pub fn phases(&self, variant: Option<&ActionVariantId>) -> Vec<&ActionPhaseSpec> {
        match self {
            ActionKind::Standard { phases } | ActionKind::Variant { phases, .. } => {
                let variant_phases = variant
                    .and_then(|variant_id| self.variant(variant_id))
                    .map(|variant| variant.phases.as_slice())
                    .unwrap_or_default();

                phases.iter().chain(variant_phases).collect()
            }
            ActionKind::Reaction { .. } => Vec::new(),
        }
    }

    pub fn variant(&self, variant_id: &ActionVariantId) -> Option<&'static ActionVariant> {
        match self {
            ActionKind::Variant { variants, .. } if variants.contains(variant_id) => {
                ActionVariantsRegistry::get(variant_id)
            }
            _ => None,
        }
    }
}

impl Debug for ActionVariant {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("ActionVariant")
            .field("id", &self.id)
            .finish()
    }
}

impl Debug for ActionKind {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ActionKind::Standard { .. } => write!(f, "Standard"),
            ActionKind::Variant { variants, .. } => write!(f, "Variants({:?})", variants),
            ActionKind::Reaction { .. } => write!(f, "Reaction"),
        }
    }
}

#[derive(Clone)]
pub struct ActionVariant {
    pub id: ActionVariantId,
    pub description: String,
    /// Phases in addition to the parent's
    pub phases: Vec<ActionPhaseSpec>,
}

impl IdProvider for ActionVariant {
    type Id = ActionVariantId;

    fn id(&self) -> &Self::Id {
        &self.id
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum ActionAttackKind {
    MeleeWeapon,
    RangedWeapon,
    Unarmed,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize, JsonSchema)]
pub struct ActionAttackContext {
    pub kind: ActionAttackKind,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize, JsonSchema)]
pub struct ActionSpellContext {
    pub id: SpellId,
    pub source: SpellSource,
    pub level: u8,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ActionItemContext {
    Equipped(EquipmentSlot),
    /// Somewhere in the inventory. Items are immutable registry content, so any
    /// copy of the item will do
    Carried(ItemId),
}

/// Represents the context in which an action is performed.
#[derive(Debug, Clone, PartialEq, Eq, Default, Hash, Serialize, Deserialize)]
pub struct ActionContext {
    #[serde(default)]
    pub attack: Option<ActionAttackContext>,
    #[serde(default)]
    pub spell: Option<ActionSpellContext>,
    #[serde(default)]
    pub item: Option<ActionItemContext>,
}

impl ActionContext {
    pub fn empty() -> Self {
        Self::default()
    }

    pub fn melee_weapon(slot: EquipmentSlot) -> Self {
        Self {
            attack: Some(ActionAttackContext {
                kind: ActionAttackKind::MeleeWeapon,
            }),
            item: Some(ActionItemContext::Equipped(slot)),
            ..Self::default()
        }
    }

    pub fn ranged_weapon(slot: EquipmentSlot) -> Self {
        Self {
            attack: Some(ActionAttackContext {
                kind: ActionAttackKind::RangedWeapon,
            }),
            item: Some(ActionItemContext::Equipped(slot)),
            ..Self::default()
        }
    }

    pub fn unarmed_attack() -> Self {
        Self {
            attack: Some(ActionAttackContext {
                kind: ActionAttackKind::Unarmed,
            }),
            ..Self::default()
        }
    }

    pub fn spell(id: SpellId, source: SpellSource, level: u8) -> Self {
        Self {
            spell: Some(ActionSpellContext { id, source, level }),
            ..Self::default()
        }
    }

    pub fn equipped_slot(&self) -> Option<&EquipmentSlot> {
        match &self.item {
            Some(ActionItemContext::Equipped(slot)) => Some(slot),
            _ => None,
        }
    }

    pub fn is_spell(&self) -> bool {
        self.spell.is_some()
    }

    pub fn is_attack_action(&self) -> bool {
        self.attack.is_some()
    }

    pub fn is_weapon_attack(&self) -> bool {
        self.attack.as_ref().is_some_and(|attack| {
            matches!(
                attack.kind,
                ActionAttackKind::MeleeWeapon | ActionAttackKind::RangedWeapon
            )
        })
    }

    pub fn is_unarmed_attack(&self) -> bool {
        self.attack
            .as_ref()
            .is_some_and(|attack| matches!(attack.kind, ActionAttackKind::Unarmed))
    }

    pub fn is_melee_attack(&self) -> bool {
        self.attack.as_ref().is_some_and(|attack| {
            matches!(
                attack.kind,
                ActionAttackKind::MeleeWeapon | ActionAttackKind::Unarmed
            )
        })
    }

    pub fn is_ranged_attack(&self) -> bool {
        self.attack
            .as_ref()
            .is_some_and(|attack| matches!(attack.kind, ActionAttackKind::RangedWeapon))
    }
}

pub trait AttackRollProvider {
    fn attack_roll(
        &self,
        world: &World,
        actor: Entity,
        target: Entity,
        context: &ActionContext,
    ) -> (AttackSource, D20Check);
}

// TODO: Since SavingThrowDC has been removed we can no longer guarantee that this
// returns a DC for a saving throw. Might not be an actual problem?
pub trait SavingThrowProvider {
    fn saving_throw(
        &self,
        world: &World,
        actor: Entity,
        context: &ActionContext,
        kind: SavingThrowKind,
    ) -> D20CheckDC;
}

#[derive(Clone)]
pub enum DamageOnFailure {
    Half,
    Custom(Arc<DamageFunction>),
}

impl Debug for DamageOnFailure {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            DamageOnFailure::Half => write!(f, "Half"),
            DamageOnFailure::Custom(_) => write!(f, "Custom"),
        }
    }
}

#[derive(Clone, Kinded)]
pub enum ActionCondition {
    None,
    AttackRoll(Arc<AttackRollFunction>),
    SavingThrow(Arc<SavingThrowFunction>),
}

impl Debug for ActionCondition {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ActionCondition::None => write!(f, "None"),
            ActionCondition::AttackRoll(_) => write!(f, "AttackRoll"),
            ActionCondition::SavingThrow(_) => write!(f, "SavingThrow"),
        }
    }
}

#[derive(Debug, Clone)]
pub enum PayloadDelivery {
    Immediate,
    Projectile { trajectory: ProjectileTrajectory },
}

#[derive(Clone, Kinded)]
pub enum ActionPayloadComponent {
    Damage {
        damage: Arc<DamageFunction>,
        damage_on_failure: Option<DamageOnFailure>,
    },
    Effect(EffectInstanceTemplate),
    Healing(Arc<HealingFunction>),
    Revive(Arc<HealingFunction>),
    Reaction(ReactionBody),
    Displacement(Arc<DisplacementFunction>),
    Script(ScriptId),
}

#[derive(Clone)]
pub struct ActionPayload {
    components: Vec<ActionPayloadComponent>,
    delivery: PayloadDelivery,
}

#[derive(Debug)]
pub enum ActionPayloadError {
    EmptyPayload,
}

impl ActionPayload {
    pub fn new(
        components: Vec<ActionPayloadComponent>,
        delivery: PayloadDelivery,
    ) -> Result<Self, ActionPayloadError> {
        let payload = ActionPayload {
            components,
            delivery,
        };

        if payload.is_empty() {
            Err(ActionPayloadError::EmptyPayload)
        } else {
            Ok(payload)
        }
    }

    pub fn is_empty(&self) -> bool {
        self.components.is_empty()
    }

    pub fn components(&self) -> &Vec<ActionPayloadComponent> {
        &self.components
    }

    pub fn component(&self, kind: ActionPayloadComponentKind) -> Vec<&ActionPayloadComponent> {
        self.components
            .iter()
            .filter(|component| component.kind() == kind)
            .collect()
    }

    pub fn delivery(&self) -> &PayloadDelivery {
        &self.delivery
    }
}

/// In case of multiple phases, this describes the requirement for a phase to be
/// executed, e.g. only execute if the previous phase succeeded or failed.
#[derive(Debug, Clone, Copy, PartialEq, Default, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum PhaseRequirement {
    #[default]
    None,
    Success,
    Failure,
}

#[derive(Clone)]
pub enum PhaseTargets {
    /// Same targets as the action's initial targets
    Inherited,
    /// The entities inside a shape centered on each chosen target
    Shape(Arc<AreaShapeFunction>),
    /// The actor of the action, e.g. to also apply an effect to the actor when
    /// performing an action on a target (see Reckless Attack)
    Actor,
}

#[derive(Clone)]
pub struct ActionPhaseSpec {
    pub requires: PhaseRequirement,
    pub condition: ActionCondition,
    pub payload: ActionPayload,
    pub targets: PhaseTargets,
}

/// Condition outcomes of the phases of one action execution, keyed by
/// (phase index, target index), shared between the phases so later ones can be
/// gated on earlier results.
#[derive(Debug, Default)]
pub struct PhaseOutcomes(Mutex<HashMap<(usize, usize), bool>>);

impl PhaseOutcomes {
    pub fn record(&self, phase_index: usize, target_index: usize, success: bool) {
        self.0
            .lock()
            .unwrap()
            .insert((phase_index, target_index), success);
    }

    pub fn get(&self, phase_index: usize, target_index: usize) -> Option<bool> {
        self.0
            .lock()
            .unwrap()
            .get(&(phase_index, target_index))
            .copied()
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ActionConditionResolution {
    Unconditional,
    Conditional {
        dc: D20CheckDC,
        result: D20CheckResult,
    },
}

impl ActionConditionResolution {
    pub fn is_success(&self) -> bool {
        match self {
            ActionConditionResolution::Unconditional => true,
            ActionConditionResolution::Conditional { dc, result } => match dc {
                // For saving throws, a successful save means the action's effect
                // is avoided or reduced, so we check for failure here.
                D20CheckDC::SavingThrow { .. } => !result.is_success(dc),
                _ => result.is_success(dc),
            },
        }
    }

    pub fn is_attack_roll(&self) -> bool {
        matches!(
            self,
            ActionConditionResolution::Conditional {
                dc: D20CheckDC::AttackRoll { .. },
                ..
            }
        )
    }

    pub fn is_saving_throw(&self) -> bool {
        matches!(
            self,
            ActionConditionResolution::Conditional {
                dc: D20CheckDC::SavingThrow { .. },
                ..
            }
        )
    }

    /// Only attack rolls can crit for damage purposes
    pub fn is_crit(&self) -> bool {
        match self {
            ActionConditionResolution::Conditional {
                dc: D20CheckDC::AttackRoll { .. },
                result,
            } => matches!(result.outcome, Some(D20CheckOutcome::CriticalSuccess)),
            _ => false,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct DamageResult {
    pub resolution: ActionConditionResolution,
    pub damage_roll: Option<DamageRollResult>,
    pub damage_taken: Option<DamageMitigationResult>,
    pub new_life_state: Option<LifeState>,
}

impl DamageResult {
    pub fn empty(resolution: ActionConditionResolution) -> Self {
        DamageResult {
            resolution,
            damage_roll: None,
            damage_taken: None,
            new_life_state: None,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum EffectResultKind {
    Applied,
    Removed,
    RefreshedDuration,
    None,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct EffectResult {
    pub resolution: ActionConditionResolution,
    /// Root effect first, then any children if relevant
    pub effects: Vec<EffectId>,
    pub result: EffectResultKind,
}

impl EffectResult {
    pub fn root(&self) -> &EffectId {
        self.effects
            .first()
            .expect("EffectResult must reference at least one effect")
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct HealingResult {
    // TODO: Dedicated type for healing rolls?
    pub healing: ModifierResult,
    pub new_life_state: Option<LifeState>,
}

#[derive(Debug, Clone, PartialEq, Kinded, Serialize, Deserialize)]
pub enum ActionResultComponent {
    Damage(DamageResult),
    Effect(EffectResult),
    Healing(HealingResult),
    Revive(HealingResult),
    Reaction(ReactionResult),
    Displacement(Option<Displacement>),
    Script(bool),
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ActionResult {
    pub target: EntityIdentifier,
    pub components: Vec<ActionResultComponent>,
}

impl ActionResult {
    pub fn is_empty(&self) -> bool {
        self.components.is_empty()
    }

    pub fn components(&self) -> &Vec<ActionResultComponent> {
        &self.components
    }

    pub fn components_kind(&self, kind: ActionResultComponentKind) -> Vec<&ActionResultComponent> {
        self.components
            .iter()
            .filter(|component| component.kind() == kind)
            .collect()
    }

    pub fn resolution(&self) -> &ActionConditionResolution {
        for component in &self.components {
            match component {
                ActionResultComponent::Damage(damage) => return &damage.resolution,
                ActionResultComponent::Effect(effect) => return &effect.resolution,
                _ => {}
            }
        }
        &ActionConditionResolution::Unconditional
    }

    pub fn new_life_states(&self) -> impl Iterator<Item = LifeState> {
        self.components
            .iter()
            .filter_map(|component| match component {
                ActionResultComponent::Damage(damage) => damage.new_life_state,
                ActionResultComponent::Healing(healing)
                | ActionResultComponent::Revive(healing) => healing.new_life_state,
                _ => None,
            })
    }
}

/// Represents a provider of actions, which can be used to retrieve available actions
/// from a character or other entity that can perform actions.
pub trait ActionProvider {
    /// Returns a collection of ALL possible actions for the character, including
    /// actions that are not currently available (e.g. on cooldown, out of resources, etc.).
    /// Each action is paired with its context, which provides additional information
    /// about how the action can be performed (e.g. weapon type, spell level, etc.)
    /// as well as the resource cost of the action.
    fn actions(&self, world: &World, entity: Entity) -> ActionMap;
}

#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
pub struct ActionTimeline {
    pub total_duration: f32,
    pub perform_time: f32,
    #[serde(default)]
    pub step_spacing: f32,
}

// TODO: Combine these two?
pub type ActionMap = BTreeMap<ActionId, Vec<(ActionContext, ResourceAmountMap)>>;

pub type ActionCooldownMap = HashMap<ActionId, RechargeRule>;

pub static DEFAULT_ACTIONS: LazyLock<ActionMap> = LazyLock::new(|| {
    let mut actions = ActionMap::new();

    for action in &registry::rules().default_actions {
        let Some(action) = ActionsRegistry::get(action) else {
            continue;
        };

        let mut contexts = action.contexts.clone();
        if contexts.is_empty() {
            contexts.push(ActionContext::default());
        }

        for context in contexts {
            actions
                .entry(action.id.clone())
                .or_default()
                .push((context, action.resource_cost.clone()));
        }
    }

    actions
});
