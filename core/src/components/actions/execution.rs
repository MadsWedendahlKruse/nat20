use core::panic;
use std::{collections::VecDeque, fmt::Debug, sync::Arc};

use hecs::{Entity, World};
use serde::{Deserialize, Serialize};
use tracing::{debug, error};

use crate::{
    components::{
        actions::{
            action::{
                ActionCondition, ActionConditionKind, ActionConditionResolution, ActionPayload,
                ActionPayloadComponent, ActionPhaseSpec, ActionResult, ActionResultComponent,
                DamageOnFailure, DamageResult, EffectResult, EffectResultKind, HealingResult,
                PayloadDelivery, PhaseOutcomes, PhaseRequirement, PhaseTargets,
            },
            reaction::{ReactionBody, ReactionResult},
            targeting::TargetInstance,
        },
        activity::ActivityState,
        d20::D20CheckDC,
        damage::DamageRollResult,
        effects::effect::EffectInstanceTemplate,
        id::{EffectId, EntityIdentifier, ScriptId},
        modifier::{ModifierKindResult, ModifierResult, ModifierSource},
        spells::concentration::ConcentrationInstance,
    },
    engine::{
        action_prompt::ActionData,
        engine_state::EngineState,
        event::{CallbackResult, Event, EventCallback, EventKind},
    },
    entities::{
        common::EntityTemplate,
        projectile::{ProjectileData, ProjectileTemplate},
        summon::{SummonPayload, SummonTemplate},
        zone::{ZonePayload, ZoneTemplate},
    },
    systems::{
        self,
        effects::EffectApplicationResult,
        geometry::{Displacement, DisplacementTemplate},
    },
};

/// Lets an entity execute actions, for itself or on someone else's behalf, e.g.
/// a zone-based spell like Spirit Guardians, where the zone then deals damage on
/// behalf of the caster.
#[derive(Debug, Clone, Default)]
pub struct ActionExecutor {
    pub execution: Option<ActionExecution>,
    /// Not part of the execution, since that's taken out while it's running, which is
    /// when most results are delivered
    mailbox: Option<ResumePayload>,
}

impl ActionExecutor {
    pub fn mailbox(&self) -> Option<&ResumePayload> {
        self.mailbox.as_ref()
    }

    // The executor can despawn before it gets its results, e.g. a zone whose caster loses
    // concentration, and its execution is gone too then
    fn deliver(engine_state: &mut EngineState, executor: Entity, payload: ResumePayload) {
        if let Ok(executor) = engine_state.world.query_one_mut::<&mut Self>(executor) {
            executor.mailbox.replace(payload);
        }
    }

    fn take_mail(engine_state: &mut EngineState, executor: Entity) -> Option<ResumePayload> {
        engine_state
            .world
            .query_one_mut::<&mut Self>(executor)
            .ok()?
            .mailbox
            .take()
    }
}

/// On every entity with an unfinished `ActionExecution`. Clients don't get those, but
/// still have to know that the game can't be saved.
// TODO: Can we get rid of this?
#[derive(Debug, Clone, Copy, Serialize, Deserialize)]
pub struct Executing;

/// The current state of an action being executed by an entity
#[derive(Debug, Clone)]
pub struct ActionExecution {
    /// The entity this execution belongs to, which its results are delivered to.
    /// Usually the actor, but something else can also act on the actor's behalf
    executor: Entity,
    pub action: ActionData,
    pending: VecDeque<PhaseState>,
    current: Option<PhaseState>,
    status: ExecutionStatus,
}

impl ActionExecution {
    pub fn new(executor: Entity, action: ActionData, phases: Vec<PhaseState>) -> Self {
        Self {
            executor,
            action,
            pending: phases.into(),
            current: None,
            status: ExecutionStatus::Running,
        }
    }

    pub fn status(&self) -> ExecutionStatus {
        self.status
    }

    pub fn is_done(&self) -> bool {
        self.status == ExecutionStatus::Done
    }

    /// Start the next phase. Called by the action timeline when the execution
    /// is `Running` and the phase spacing has elapsed.
    pub fn advance(&mut self, engine_state: &mut EngineState) {
        debug_assert_eq!(self.status, ExecutionStatus::Running);

        let Some(phase) = self.pending.pop_front() else {
            self.status = ExecutionStatus::Done;
            return;
        };

        if !phase.requirement_met() {
            debug!(
                "Skipping phase {} for target {:?}: requirement {:?} not met",
                phase.phase_index, phase.target, phase.requires
            );
            return self.advance(engine_state);
        }

        self.run(engine_state, phase);
    }

    /// Re-run the current phase after an event it was waiting on resolved.
    /// Safe to call speculatively: if the result hasn't arrived yet the phase
    /// simply parks again.
    pub fn resume_from_event(&mut self, engine_state: &mut EngineState) {
        if self.status != ExecutionStatus::Waiting(WaitReason::EventResolution) {
            return;
        }
        let phase = self.current.take().unwrap();
        self.run(engine_state, phase);
    }

    /// Deliver the current phase's payload now that its projectile has landed.
    pub fn resume_from_projectile(&mut self, engine_state: &mut EngineState) {
        debug_assert_eq!(
            self.status,
            ExecutionStatus::Waiting(WaitReason::ProjectileImpact)
        );
        let phase = self.current.take().unwrap();
        self.run(engine_state, phase);
    }

    fn run(&mut self, engine_state: &mut EngineState, mut phase: PhaseState) {
        let result = phase.perform(engine_state, self.executor);

        for (from, to) in phase.redirects.drain(..) {
            for pending in self
                .pending
                .iter_mut()
                .filter(|pending| pending.target_index == phase.target_index)
            {
                pending.retarget(&engine_state.world, from, to);
            }
        }

        match result {
            PhasePerformResult::Applied => {
                self.status = if self.pending.is_empty() {
                    ExecutionStatus::Done
                } else {
                    ExecutionStatus::Running
                };
            }
            PhasePerformResult::AwaitingEvent => {
                self.current = Some(phase);
                self.status = ExecutionStatus::Waiting(WaitReason::EventResolution);
            }
            PhasePerformResult::ProjectileLaunched => {
                self.current = Some(phase);
                self.status = ExecutionStatus::Waiting(WaitReason::ProjectileImpact);
            }
        }
    }
}

// TODO: Not sure what to call this guy
#[derive(Debug, Clone)]
pub struct PhaseState {
    pub action: ActionData,
    pub steps: Vec<StepState>,
    pub delivery: PayloadDelivery,
    pub condition: ActionConditionKind,
    pub target: TargetInstance,
    pub requires: PhaseRequirement,
    pub phase_index: usize,
    pub target_index: usize,
    pub outcomes: Arc<PhaseOutcomes>,
    /// Attacks redirected while resolving this phase, as (from, to), for the
    /// execution to carry over to the phases that follow it
    redirects: Vec<(Entity, Entity)>,
}

impl PhaseState {
    /// One phase per spec per target of the action. `resolve_targets` decides which
    /// entities a phase affects when it's aimed at a given target.
    pub fn from_specs(
        action: &ActionData,
        specs: &[&ActionPhaseSpec],
        resolve_targets: impl Fn(&PhaseTargets, &TargetInstance) -> Vec<Entity>,
    ) -> Vec<Self> {
        let outcomes = Arc::new(PhaseOutcomes::default());
        let mut phases = Vec::new();
        for (phase_index, spec) in specs.iter().enumerate() {
            for (target_index, target) in action.targets.iter().enumerate() {
                phases.push(Self::new(
                    action,
                    spec,
                    target.clone(),
                    &resolve_targets(&spec.targets, target),
                    (phase_index, target_index),
                    Arc::clone(&outcomes),
                ));
            }
        }
        phases
    }

    fn new(
        action: &ActionData,
        phase: &ActionPhaseSpec,
        target: TargetInstance,
        entities: &[Entity],
        (phase_index, target_index): (usize, usize),
        outcomes: Arc<PhaseOutcomes>,
    ) -> Self {
        let steps = entities
            .iter()
            .map(|entity| StepState::new(*entity, &phase.condition, &phase.payload))
            .collect();

        Self {
            action: action.clone(),
            steps,
            delivery: phase.payload.delivery().clone(),
            condition: phase.condition.kind(),
            target,
            requires: phase.requires,
            phase_index,
            target_index,
            outcomes,
            redirects: Vec::new(),
        }
    }

    pub fn requirement_met(&self) -> bool {
        let previous = self
            .phase_index
            .checked_sub(1)
            .and_then(|previous| self.outcomes.get(previous, self.target_index));
        match self.requires {
            PhaseRequirement::None => true,
            PhaseRequirement::Success => previous == Some(true),
            PhaseRequirement::Failure => previous == Some(false),
        }
    }

    pub fn perform(
        &mut self,
        engine_state: &mut EngineState,
        executor: Entity,
    ) -> PhasePerformResult {
        match self.delivery.clone() {
            PayloadDelivery::Immediate => {
                if !self.resolve_condition(engine_state, executor) {
                    return PhasePerformResult::AwaitingEvent;
                }
                if !self.resolve_payload(engine_state, executor) {
                    return PhasePerformResult::AwaitingEvent;
                }
                self.apply_payload(engine_state);
                PhasePerformResult::Applied
            }

            PayloadDelivery::Projectile { trajectory } => {
                match self.condition {
                    ActionConditionKind::None | ActionConditionKind::AttackRoll => {
                        if !self.resolve_condition(engine_state, executor) {
                            return PhasePerformResult::AwaitingEvent;
                        }
                        if !self.resolve_payload(engine_state, executor) {
                            return PhasePerformResult::AwaitingEvent;
                        }
                    }
                    ActionConditionKind::SavingThrow => { /* Don't resolve anything in advance */ }
                }

                let template = ProjectileTemplate {
                    trajectory,
                    actor: self.action.actor.id(),
                    owner: executor,
                    target: self.target.clone(),
                };

                match template.spawn(engine_state, None) {
                    Ok(entity) => {
                        debug!(
                            "Instantiated projectile {:?}",
                            systems::helpers::get_component::<ProjectileData>(
                                &engine_state.world,
                                entity
                            )
                        );
                        // The steps are applied when the projectile lands and the
                        // execution resumes this phase
                        self.delivery = PayloadDelivery::Immediate;
                        PhasePerformResult::ProjectileLaunched
                    }
                    Err(error) => {
                        error!(
                            "Failed to instantiate projectile for action instance {:?}: {:?}",
                            self.action.instance_id, error
                        );
                        self.steps.clear();
                        PhasePerformResult::Applied
                    }
                }
            }
        }
    }

    /// Returns false while a step is waiting on an event round-trip
    fn resolve_condition(&mut self, engine_state: &mut EngineState, executor: Entity) -> bool {
        for index in 0..self.steps.len() {
            let original = self.steps[index].target;
            if !self.steps[index].resolve_condition(engine_state, &self.action, executor) {
                return false;
            }
            let redirected = self.steps[index].target;
            if redirected != original {
                self.retarget(&engine_state.world, original, redirected);
                self.redirects.push((original, redirected));
            }
        }

        let success = self.steps.iter().any(|step| {
            step.resolution
                .ready()
                .is_some_and(|resolution| resolution.is_success())
        });
        self.outcomes
            .record(self.phase_index, self.target_index, success);
        true
    }

    /// Points this phase at `to` wherever it was aimed at `from`
    fn retarget(&mut self, world: &World, from: Entity, to: Entity) {
        if let TargetInstance::Entity { entity, .. } = &self.target
            && entity.id() == from
        {
            self.target = TargetInstance::entity(EntityIdentifier::from_world(world, to));
        }
        for step in self.steps.iter_mut() {
            if step.target == from {
                step.target = to;
            }
        }
    }

    /// Returns false while a step is waiting on an event round-trip
    fn resolve_payload(&mut self, engine_state: &mut EngineState, executor: Entity) -> bool {
        for step in self.steps.iter_mut() {
            if !step.resolve_payload(engine_state, &self.action, executor) {
                return false;
            }
        }
        true
    }

    fn apply_payload(&mut self, engine_state: &mut EngineState) {
        for step in self.steps.iter_mut() {
            step.apply_payload(engine_state, &self.action);
        }
    }
}

/// One value awaited from an event round-trip. `Requested` marks that the
/// event has been emitted, so a re-run doesn't emit it again.
#[derive(Debug, Clone)]
pub enum Awaitable<T> {
    NotRequested,
    Requested,
    Ready(T),
}

impl<T> Awaitable<T> {
    pub fn ready(&self) -> Option<&T> {
        match self {
            Awaitable::Ready(value) => Some(value),
            _ => None,
        }
    }

    pub fn is_ready(&self) -> bool {
        matches!(self, Awaitable::Ready(_))
    }
}

/// A result delivered to a waiting execution by an event response callback.
#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ResumePayload {
    Condition(ActionConditionResolution),
    DamageRoll(DamageRollResult),
}

/// Why an execution is suspended. The single suspension primitive: whatever a
/// phase is waiting on, the execution stays here with the phase held as
/// `current` until the corresponding `resume_*` call.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum WaitReason {
    /// A d20/damage event round-trip is out (possibly parked behind a reaction)
    EventResolution,
    ProjectileImpact,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum ExecutionStatus {
    /// Ready to advance to the next phase when the action timeline allows
    Running,
    Waiting(WaitReason),
    Done,
}

/// What happened when a phase was performed, so the owning `ActionExecution`
/// knows whether to move on or wait.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum PhasePerformResult {
    Applied,
    /// A step is waiting on an event round-trip (e.g. a d20 roll parked behind
    /// a reaction); re-perform once the event resolves
    AwaitingEvent,
    ProjectileLaunched,
}

#[derive(Debug, Clone)]
pub struct StepState {
    pub target: Entity,
    condition: ActionCondition,
    pub resolution: Awaitable<ActionConditionResolution>,
    components: Vec<StepComponent>,
}

impl StepState {
    pub fn new(target: Entity, condition: &ActionCondition, payload: &ActionPayload) -> Self {
        Self {
            target,
            condition: condition.clone(),
            resolution: Awaitable::NotRequested,
            components: payload
                .components()
                .iter()
                .map(StepComponent::new)
                .collect(),
        }
    }

    fn is_applied(&self) -> bool {
        self.components
            .iter()
            .all(|component| component.action_result.is_some())
    }

    /// Returns false while waiting on an event round-trip
    fn resolve_condition(
        &mut self,
        engine_state: &mut EngineState,
        action: &ActionData,
        executor: Entity,
    ) -> bool {
        if self.resolution.is_ready() {
            return true;
        }

        if matches!(self.resolution, Awaitable::NotRequested) {
            if matches!(self.condition, ActionCondition::None) {
                debug!("No condition to resolve, marking as automatically successful");
                self.resolution = Awaitable::Ready(ActionConditionResolution::Unconditional);
                return true;
            }
            self.request_condition_resolution(engine_state, action, executor);
            self.resolution = Awaitable::Requested;
        }

        // The response callback delivers synchronously unless the event got
        // parked behind a reaction window
        match ActionExecutor::take_mail(engine_state, executor) {
            Some(ResumePayload::Condition(resolution)) => {
                // A reaction can redirect the attack (Redirect Attack), and the
                // resolved check is the record of who was actually attacked
                if let ActionConditionResolution::Conditional {
                    dc: D20CheckDC::AttackRoll { target, .. },
                    ..
                } = &resolution
                {
                    self.target = target.id();
                }
                self.resolution = Awaitable::Ready(resolution);
                true
            }
            Some(other) => panic!("Expected condition resolution in mailbox, got {:?}", other),
            None => false,
        }
    }

    /// Emits the d20 event for this step's condition; the response callback
    /// delivers the resolution into the executor's mailbox
    fn request_condition_resolution(
        &self,
        engine_state: &mut EngineState,
        action: &ActionData,
        executor: Entity,
    ) {
        let actor = action.actor.id();

        debug!(
            "Resolving condition for action instance {:?}: {:?}",
            action.instance_id, self.condition
        );

        let event = match &self.condition {
            ActionCondition::None => unreachable!(),

            ActionCondition::AttackRoll(attack_roll) => {
                let (source, mut check) =
                    attack_roll(&engine_state.world, actor, self.target, &action.context);
                check.set_action(action.action_id.clone());

                systems::d20::check_attack(engine_state, actor, self.target, source, check)
            }

            ActionCondition::SavingThrow(saving_throw) => {
                let saving_throw_dc = saving_throw(&engine_state.world, actor, &action.context);

                debug!(
                    "Performing saving throw for action instance {:?} with DC {:?}...",
                    action.instance_id, saving_throw_dc
                );

                systems::d20::check_with_action(
                    engine_state,
                    self.target,
                    &saving_throw_dc,
                    Some(&action.action_id),
                )
            }
        }
        .with_parent(engine_state.event_log.action_event_id(&action.instance_id));

        let callback = EventCallback::new(move |engine_state, event, _| match &event.kind {
            EventKind::D20CheckResolved { result, dc, .. } => {
                ActionExecutor::deliver(
                    engine_state,
                    executor,
                    ResumePayload::Condition(ActionConditionResolution::Conditional {
                        dc: dc.clone(),
                        result: result.clone(),
                    }),
                );

                CallbackResult::None
            }
            _ => panic!(
                "Expected D20CheckResolved event in callback, got {:?}",
                event.kind
            ),
        });

        engine_state.process_event_with_response_callback(event, callback);
    }

    /// Returns false while a component is waiting on an event round-trip
    fn resolve_payload(
        &mut self,
        engine_state: &mut EngineState,
        action: &ActionData,
        executor: Entity,
    ) -> bool {
        let Some(resolution) = self.resolution.ready() else {
            return false;
        };
        let resolution = resolution.clone();

        for component in self.components.iter_mut() {
            if !component.resolve(engine_state, action, executor, &resolution) {
                return false;
            }
        }
        true
    }

    fn apply_payload(&mut self, engine_state: &mut EngineState, action: &ActionData) {
        if self.is_applied() {
            return;
        }
        let Some(resolution) = self.resolution.ready() else {
            return;
        };
        let resolution = resolution.clone();

        // Before applying, since a payload can despawn its target (picking up an item)
        let target = EntityIdentifier::from_world(&engine_state.world, self.target);

        for component in self.components.iter_mut() {
            component.apply(engine_state, action, self.target, &resolution);
        }

        let result = ActionResult {
            target,
            components: self
                .components
                .iter()
                .filter_map(|component| component.action_result.clone())
                .collect(),
        };

        let event = Event::new(EventKind::ActionResult {
            result,
            actor: Some(action.actor.clone()),
            action: Some(action.action_id.clone()),
        })
        .with_parent(engine_state.event_log.action_event_id(&action.instance_id));

        engine_state.process_event(event);
    }
}

/// One payload component of one step: what to do to the target, the rolled
/// (but not yet applied) result, and the applied outcome
#[derive(Clone)]
struct StepComponent {
    payload: ActionPayloadComponent,
    payload_result: Awaitable<PayloadResult>,
    action_result: Option<ActionResultComponent>,
}

#[derive(Debug, Clone)]
enum PayloadResult {
    /// None: the condition failed and there is no fallback damage
    Damage(Option<DamageRollResult>),
    Healing(ModifierResult),
    Revive(ModifierResult),
    /// None: the condition failed, so the effect is not applied
    Effect(Option<EffectInstanceTemplate>),
    Reaction,
    /// None: the condition failed, so the target is not displaced
    Displacement(Option<DisplacementTemplate>),
    /// None: the condition failed, so the script doesn't run
    Script(Option<ScriptId>),
    /// None: the condition failed, so the zone is not spawned
    Zone(Option<ZonePayload>),
    /// None: the condition failed
    Summon(Option<SummonPayload>),
}

impl StepComponent {
    fn new(payload: &ActionPayloadComponent) -> Self {
        Self {
            payload: payload.clone(),
            payload_result: Awaitable::NotRequested,
            action_result: None,
        }
    }

    /// Returns false while waiting on an event round-trip (only damage rolls
    /// round-trip, everything else resolves synchronously)
    fn resolve(
        &mut self,
        engine_state: &mut EngineState,
        action: &ActionData,
        executor: Entity,
        resolution: &ActionConditionResolution,
    ) -> bool {
        if self.payload_result.is_ready() {
            return true;
        }

        if matches!(self.payload_result, Awaitable::Requested) {
            return match ActionExecutor::take_mail(engine_state, executor) {
                Some(ResumePayload::DamageRoll(damage_result)) => {
                    self.payload_result =
                        Awaitable::Ready(PayloadResult::Damage(Some(damage_result)));
                    true
                }
                Some(other) => panic!("Expected damage roll in mail, got {:?}", other),
                None => false,
            };
        }

        match &self.payload {
            ActionPayloadComponent::Damage {
                damage,
                damage_on_failure,
            } => {
                let damage_fn = if resolution.is_success() {
                    debug!("Condition resolved successfully, using standard damage function");
                    Some(damage.clone())
                } else if let Some(damage_on_failure) = damage_on_failure {
                    debug!("Condition resolved unsuccessfully, using damage on failure function");
                    match damage_on_failure {
                        // If we're using half damage on failure, we still need to roll
                        // the original damage and then halve it after
                        DamageOnFailure::Half => Some(damage.clone()),
                        DamageOnFailure::Custom(func) => Some(func.clone()),
                    }
                } else {
                    debug!(
                        "Condition resolved unsuccessfully, but no applicable damage on failure, so no damage will be applied"
                    );
                    None
                };

                let Some(damage_fn) = damage_fn else {
                    self.payload_result = Awaitable::Ready(PayloadResult::Damage(None));
                    return true;
                };

                let mut damage_roll = systems::damage::damage_roll_fn(
                    damage_fn.as_ref(),
                    engine_state,
                    action,
                    resolution,
                );

                if let Some(DamageOnFailure::Half) = damage_on_failure
                    && !resolution.is_success()
                {
                    let failure_label = if resolution.is_attack_roll() {
                        "Attack Miss".to_string()
                    } else {
                        "Successful Save".to_string()
                    };

                    for component in damage_roll.components.iter_mut() {
                        let total = component.result.total();
                        component.result.add_modifier_result(
                            ModifierSource::Custom(failure_label.clone()),
                            ModifierKindResult::Flat(-(total as f32 / 2.0).ceil() as i32),
                        );
                    }
                    damage_roll.recalculate_total();
                }

                let damage_event = Event::new(EventKind::DamageRollPerformed {
                    actor: action.actor.clone(),
                    result: damage_roll,
                })
                .with_parent(engine_state.event_log.action_event_id(&action.instance_id));

                let callback =
                    EventCallback::new(move |engine_state, event, _| match &event.kind {
                        EventKind::DamageRollResolved { result, .. } => {
                            ActionExecutor::deliver(
                                engine_state,
                                executor,
                                ResumePayload::DamageRoll(result.clone()),
                            );

                            CallbackResult::None
                        }
                        _ => panic!(
                            "Expected DamageRollResolved event in callback, got {:?}",
                            event.kind
                        ),
                    });

                self.payload_result = Awaitable::Requested;
                engine_state.process_event_with_response_callback(damage_event, callback);

                match ActionExecutor::take_mail(engine_state, executor) {
                    Some(ResumePayload::DamageRoll(damage_result)) => {
                        self.payload_result =
                            Awaitable::Ready(PayloadResult::Damage(Some(damage_result)));
                        true
                    }
                    Some(other) => panic!("Expected damage roll in mail, got {:?}", other),
                    None => false,
                }
            }

            ActionPayloadComponent::Healing(healing) => {
                // TODO: No events yet for healing, might introduce them in the future?
                let healing_amount =
                    healing(&engine_state.world, action.actor.id(), &action.context).evaluate();
                self.payload_result = Awaitable::Ready(PayloadResult::Healing(healing_amount));
                true
            }

            ActionPayloadComponent::Revive(healing) => {
                let hit_points =
                    healing(&engine_state.world, action.actor.id(), &action.context).evaluate();
                self.payload_result = Awaitable::Ready(PayloadResult::Revive(hit_points));
                true
            }

            ActionPayloadComponent::Effect(effect) => {
                let effect = resolution.is_success().then(|| effect.clone());
                self.payload_result = Awaitable::Ready(PayloadResult::Effect(effect));
                true
            }

            ActionPayloadComponent::Reaction(_) => {
                self.payload_result = Awaitable::Ready(PayloadResult::Reaction);
                true
            }

            ActionPayloadComponent::Displacement(displacement) => {
                let displacement = resolution
                    .is_success()
                    .then(|| displacement(&engine_state.world, action.actor.id(), &action.context));
                self.payload_result = Awaitable::Ready(PayloadResult::Displacement(displacement));
                true
            }

            ActionPayloadComponent::Script(script) => {
                let script = resolution.is_success().then(|| script.clone());
                self.payload_result = Awaitable::Ready(PayloadResult::Script(script));
                true
            }

            ActionPayloadComponent::Zone(zone) => {
                let zone = resolution.is_success().then(|| zone.clone());
                self.payload_result = Awaitable::Ready(PayloadResult::Zone(zone.clone()));
                true
            }

            ActionPayloadComponent::Summon(summon) => {
                let summon = resolution.is_success().then(|| summon.clone());
                self.payload_result = Awaitable::Ready(PayloadResult::Summon(summon));
                true
            }
        }
    }

    fn apply(
        &mut self,
        engine_state: &mut EngineState,
        action: &ActionData,
        target: Entity,
        resolution: &ActionConditionResolution,
    ) {
        if self.action_result.is_some() {
            return;
        }
        let Some(result) = self.payload_result.ready() else {
            panic!("Cannot apply unresolved payload component");
        };

        self.action_result = Some(match result.clone() {
            PayloadResult::Damage(damage_result) => {
                Self::apply_damage(engine_state, target, action, resolution, damage_result)
            }
            PayloadResult::Healing(healing_amount) => {
                Self::apply_healing(engine_state, target, healing_amount)
            }
            PayloadResult::Revive(hit_points) => {
                Self::apply_revive(engine_state, target, hit_points)
            }
            PayloadResult::Effect(effect) => {
                let ActionPayloadComponent::Effect(template) = &self.payload else {
                    unreachable!()
                };
                let effect_id = template.effect_id.clone();
                Self::apply_effect(engine_state, action, target, resolution, effect_id, effect)
            }
            PayloadResult::Reaction => {
                let ActionPayloadComponent::Reaction(reaction) = &self.payload else {
                    unreachable!()
                };
                Self::apply_reaction(engine_state, action, resolution, reaction)
            }
            PayloadResult::Displacement(displacement) => {
                ActionResultComponent::Displacement(displacement.and_then(|displacement| {
                    Self::apply_displacement(engine_state, action, target, displacement)
                }))
            }
            PayloadResult::Script(script) => {
                if let Some(script) = &script {
                    systems::scripts::evaluate_action_payload(
                        script,
                        engine_state,
                        action,
                        target,
                        resolution,
                    );
                }
                ActionResultComponent::Script(script)
            }
            PayloadResult::Zone(zone) => {
                if let Some(zone) = &zone {
                    for target in &action.targets {
                        let template = ZoneTemplate {
                            payload: zone.clone(),
                            action: action.clone(),
                            anchor: target.clone(),
                        };
                        let Ok(entity) = template.spawn(engine_state, None);
                        Self::concentrate_on(engine_state, action, entity);
                    }
                }
                ActionResultComponent::Zone(zone.map(|zone| zone.zone_id))
            }
            PayloadResult::Summon(summon) => {
                if let Some(summon) = &summon {
                    for target in &action.targets {
                        let template = SummonTemplate {
                            payload: summon.clone(),
                            action: action.clone(),
                            position: target.clone(),
                        };
                        let entity = template
                            .spawn(engine_state, None)
                            .expect("References are checked when the registry is loaded");
                        Self::concentrate_on(engine_state, action, entity);
                    }
                }
                ActionResultComponent::Summon(summon.map(|summon| summon.monster))
            }
        });
    }

    fn concentrate_on(engine_state: &mut EngineState, action: &ActionData, conjured: Entity) {
        let instance = ConcentrationInstance::Entity(EntityIdentifier::from_world(
            &engine_state.world,
            conjured,
        ));
        systems::spells::add_concentration_if_spell(engine_state, action, instance);
    }

    fn apply_damage(
        engine_state: &mut EngineState,
        target: Entity,
        action: &ActionData,
        resolution: &ActionConditionResolution,
        mut damage_result: Option<DamageRollResult>,
    ) -> ActionResultComponent {
        let (damage_taken, new_life_state) = if let Some(damage_result) = &mut damage_result {
            systems::health::damage(
                engine_state,
                target,
                damage_result,
                Some(action),
                Some(resolution),
            )
        } else {
            (None, None)
        };

        ActionResultComponent::Damage(DamageResult {
            resolution: resolution.clone(),
            damage_roll: damage_result,
            damage_taken,
            new_life_state,
        })
    }

    fn apply_healing(
        engine_state: &mut EngineState,
        target: Entity,
        healing_amount: ModifierResult,
    ) -> ActionResultComponent {
        let new_life_state = systems::health::heal(
            &mut engine_state.world,
            target,
            healing_amount.total() as u32,
        );

        ActionResultComponent::Healing(HealingResult {
            healing: healing_amount,
            new_life_state,
        })
    }

    fn apply_revive(
        engine_state: &mut EngineState,
        target: Entity,
        hit_points: ModifierResult,
    ) -> ActionResultComponent {
        let new_life_state =
            systems::health::revive(&mut engine_state.world, target, hit_points.total() as u32);

        ActionResultComponent::Revive(HealingResult {
            healing: hit_points,
            new_life_state,
        })
    }

    fn apply_effect(
        engine_state: &mut EngineState,
        action: &ActionData,
        target: Entity,
        resolution: &ActionConditionResolution,
        effect_id: EffectId,
        effect: Option<EffectInstanceTemplate>,
    ) -> ActionResultComponent {
        let Some(effect) = effect else {
            return ActionResultComponent::Effect(EffectResult {
                resolution: resolution.clone(),
                effects: vec![effect_id],
                result: EffectResultKind::None,
            });
        };

        let effect_application = systems::effects::add_effect_template(
            engine_state,
            action.actor.id(),
            target,
            ModifierSource::Action(action.action_id.clone()),
            &effect,
            Some(&action.context),
            resolution.clone(),
        );

        match effect_application {
            EffectApplicationResult::Added(instance) => {
                systems::spells::add_concentration_if_spell(
                    engine_state,
                    action,
                    ConcentrationInstance::Effect {
                        entity: target,
                        effect: effect.effect_id.clone(),
                        instance,
                    },
                );
            }

            EffectApplicationResult::RefreshedDuration(_uuid) => {
                // TODO
            }
        }

        ActionResultComponent::Effect(EffectResult {
            resolution: resolution.clone(),
            effects: systems::effects::effect_id_and_children(&effect.effect_id),
            result: effect_application.into(),
        })
    }

    fn apply_reaction(
        engine_state: &mut EngineState,
        action: &ActionData,
        resolution: &ActionConditionResolution,
        reaction: &ReactionBody,
    ) -> ActionResultComponent {
        if !resolution.is_success() {
            return ActionResultComponent::Reaction(ReactionResult::NoEffect);
        }

        let result = reaction.execute(engine_state, action);

        ActionResultComponent::Reaction(result)
    }

    fn apply_displacement(
        engine_state: &mut EngineState,
        action: &ActionData,
        target: Entity,
        displacement: DisplacementTemplate,
    ) -> Option<Displacement> {
        let Some(displacement) = displacement.instantiate(engine_state, action, target) else {
            error!("Failed to instantiate displacement, cannot apply");
            return None;
        };

        match &displacement {
            Displacement::Teleport => {
                let Some(target_position) = action
                    .targets
                    .iter()
                    .find_map(|target| target.position(&engine_state.world))
                else {
                    error!("No valid target position for teleport displacement");
                    return None;
                };

                systems::geometry::teleport_to_ground(
                    &mut engine_state.world,
                    &engine_state.geometry,
                    target,
                    &target_position,
                );

                Some(Displacement::Teleport)
            }

            Displacement::Push { trajectory } | Displacement::Pull { trajectory } => {
                systems::helpers::get_component_mut::<ActivityState>(
                    &mut engine_state.world,
                    target,
                )
                .set_displaced(trajectory.clone());

                Some(displacement)
            }
        }
    }
}

impl Debug for StepComponent {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("StepComponent")
            .field("payload_result", &self.payload_result)
            .field("action_result", &self.action_result)
            .finish()
    }
}
