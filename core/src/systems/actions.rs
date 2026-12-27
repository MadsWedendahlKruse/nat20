use hecs::{Entity, World};
use parry3d::na::Point3;
use tracing::debug;

use crate::{
    components::{
        actions::{
            action::{
                Action, ActionContext, ActionCooldownMap, ActionKind, ActionMap, ActionProvider,
                AreaShapeFunction, PhaseTargets,
            },
            execution::{
                ActionExecution, ActionExecutor, Executing, ExecutionStatus, PhaseState, WaitReason,
            },
            reaction::ReactionTargets,
            targeting::{
                AreaFilter, AreaShape, EntityFilter, LineOfSightTrajectory, TargetInstance,
                TargetingCheck, TargetingContext, TargetingError, TargetingKind,
            },
        },
        activity::ActivityState,
        id::{ActionId, ActionVariantId, EntityIdentifier, ResourceId},
        items::equipment::loadout::Loadout,
        resource::{RechargeRule, ResourceAmountMap},
        spells::{concentration::ConcentrationError, spell::SpellFlag, spellbook::Spellbook},
    },
    engine::{
        action_prompt::ActionData,
        engine_state::EngineState,
        event::{Event, EventId, EventKindTag, EventScope},
    },
    registry::registry::{ActionsRegistry, SpellsRegistry},
    systems::{self, geometry::RaycastFilter},
};

pub fn get_action(action_id: &ActionId) -> Option<&Action> {
    // Start by checking if the action exists in the action registry
    if let Some(action) = ActionsRegistry::get(action_id) {
        return Some(action);
    }
    // If not found, check the spell registry
    let spell_id = action_id.into();
    if let Some(spell) = SpellsRegistry::get(&spell_id) {
        return Some(spell.action());
    }

    None
}

pub fn add_action(world: &mut World, entity: Entity, action_id: &ActionId) {
    if let Some(action) = systems::actions::get_action(action_id) {
        let action_map = systems::helpers::get_component_mut::<ActionMap>(world, entity);
        for context in &action.contexts {
            add_action_to_map(action_map, action_id, context, &action.resource_cost);
        }
    } else {
        panic!("Action {} not found in registry", action_id);
    }
}

// TODO: New type for ActionMap and add this as a method?
pub fn add_action_to_map(
    action_map: &mut ActionMap,
    action_id: &ActionId,
    context: &ActionContext,
    resource_cost: &ResourceAmountMap,
) {
    action_map
        .entry(action_id.clone())
        .and_modify(|action_data| {
            action_data.push((context.clone(), resource_cost.clone()));
        })
        .or_insert(vec![(context.clone(), resource_cost.clone())]);
}

pub fn remove_action(world: &mut World, entity: Entity, action_id: &ActionId) {
    let action_map = systems::helpers::get_component_mut::<ActionMap>(world, entity);
    action_map.remove(action_id);
}

pub fn on_cooldown(world: &World, entity: Entity, action_id: &ActionId) -> Option<RechargeRule> {
    if let Ok(cooldowns) = world.get::<&ActionCooldownMap>(entity) {
        cooldowns.get(action_id).cloned()
    } else {
        None
    }
}

pub fn set_cooldown(
    world: &mut World,
    entity: Entity,
    action_id: &ActionId,
    cooldown: RechargeRule,
) {
    let cooldowns = systems::helpers::get_component_mut::<ActionCooldownMap>(world, entity);
    cooldowns.insert(action_id.clone(), cooldown);
}

pub fn all_actions(engine_state: &EngineState, entity: Entity) -> ActionMap {
    let mut actions =
        systems::helpers::get_component_clone::<ActionMap>(&engine_state.world, entity);

    merge_action_maps(
        &mut actions,
        systems::helpers::get_component::<Spellbook>(&engine_state.world, entity)
            .actions(&engine_state.world, entity),
    );
    merge_action_maps(
        &mut actions,
        systems::helpers::get_component::<Loadout>(&engine_state.world, entity)
            .actions(&engine_state.world, entity),
    );

    // Make sure we have the correct resource costs
    actions
        .iter_mut()
        .for_each(|(action_id, contexts_and_costs)| {
            contexts_and_costs
                .iter_mut()
                .for_each(|(action_context, resource_cost)| {
                    systems::effects::effects(&engine_state.world, entity).resource_cost(
                        engine_state,
                        entity,
                        action_id,
                        action_context,
                        resource_cost,
                    );
                })
        });

    actions
}

fn merge_action_maps(destination: &mut ActionMap, source: ActionMap) {
    for (action_id, contexts) in source {
        destination
            .entry(action_id)
            .and_modify(|existing| existing.extend(contexts.clone()))
            .or_insert(contexts);
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum ActionUsabilityError {
    ActionDoesNotExist(ActionId),
    ActorNotAlive(Entity),
    OnCooldown(RechargeRule),
    NotEnoughResources(Vec<ResourceId>),
    ResourceNotFound(ResourceId),
    InvalidContext(ActionContext),
    TargetingError(TargetingError),
    ConcentrationError(ConcentrationError),
    UsabilityFunctionError(String),
    ActionNotKnown {
        action_id: Option<ActionId>,
        context: Option<ActionContext>,
        resource_cost: Option<ResourceAmountMap>,
    },
    VariantError(VariantUsabilityError),
    ReactionError(ReactionUsabilityError),
}

// TODO: Not sure if this is the best way to handle skipping checks. All the call
// sites get contaminated, and it's only used in one place so far
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum ActionUsabilityCheck {
    Alive,
    Cooldown,
    Resources,
    Targeting(Vec<TargetingCheck>),
    ActionKnown,
    Variant,
}

pub fn action_usable(
    engine_state: &EngineState,
    actor: Entity,
    action_id: &ActionId,
    variant_id: Option<&ActionVariantId>,
    action_context: &ActionContext,
    resource_cost: &ResourceAmountMap,
    skip_checks: &[ActionUsabilityCheck],
) -> Result<(), ActionUsabilityError> {
    let Some(action) = get_action(action_id) else {
        return Err(ActionUsabilityError::ActionDoesNotExist(action_id.clone()));
    };

    if !skip_checks.contains(&ActionUsabilityCheck::Alive)
        && !systems::health::is_alive(&engine_state.world, actor)
    {
        return Err(ActionUsabilityError::ActorNotAlive(actor));
    }

    if !skip_checks.contains(&ActionUsabilityCheck::ActionKnown) {
        let all_actions = all_actions(engine_state, actor);

        let Some(context_and_cost) = all_actions.get(action_id) else {
            return Err(ActionUsabilityError::ActionNotKnown {
                action_id: Some(action_id.clone()),
                context: None,
                resource_cost: None,
            });
        };

        context_and_cost
            .iter()
            .find(|(context, cost)| context == action_context && cost == resource_cost)
            .ok_or(ActionUsabilityError::ActionNotKnown {
                action_id: Some(action_id.clone()),
                context: Some(action_context.clone()),
                resource_cost: Some(resource_cost.clone()),
            })?;
    }

    if !skip_checks.contains(&ActionUsabilityCheck::Variant) {
        variant_usable(action, variant_id).map_err(ActionUsabilityError::VariantError)?;
    }

    if !skip_checks.contains(&ActionUsabilityCheck::Cooldown)
        && let Some(cooldown) = on_cooldown(&engine_state.world, actor, action_id)
    {
        return Err(ActionUsabilityError::OnCooldown(cooldown));
    }

    if !skip_checks.contains(&ActionUsabilityCheck::Resources)
        && let Err(missing_resources) =
            systems::resources::can_afford(&engine_state.world, actor, resource_cost)
    {
        return Err(ActionUsabilityError::NotEnoughResources(missing_resources));
    }

    if !action.contexts.is_empty() && !action.contexts.contains(action_context) {
        return Err(ActionUsabilityError::InvalidContext(action_context.clone()));
    }

    if action_context.attack.is_some() {
        let loadout = systems::helpers::get_component::<Loadout>(&engine_state.world, actor);
        if !loadout.is_valid_context(action_context) {
            return Err(ActionUsabilityError::InvalidContext(action_context.clone()));
        }
    }

    if let Some(spell) = SpellsRegistry::get(&action_id.into()) {
        if spell.has_flag(SpellFlag::Concentration)
            && let Err(concentration_error) =
                systems::spells::can_concentrate(&engine_state.world, actor)
        {
            return Err(ActionUsabilityError::ConcentrationError(
                concentration_error,
            ));
        }
    }

    if let Some(usability_fn) = &action.usability
        && let Some(reason) = usability_fn(engine_state, actor, action_id, action_context)
    {
        return Err(ActionUsabilityError::UsabilityFunctionError(reason));
    }

    if let Some(reason) = systems::effects::effects(&engine_state.world, actor).action_usability(
        engine_state,
        actor,
        action_id,
        action_context,
    ) {
        return Err(ActionUsabilityError::UsabilityFunctionError(reason));
    }

    Ok(())
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ReactionUsabilityError {
    NoTriggerEvent,
    NoPendingEvent,
}

pub fn reaction_usable(
    engine_state: &EngineState,
    actor: Entity,
    trigger_event: Option<&EventId>,
) -> Result<(), ReactionUsabilityError> {
    if trigger_event.is_none() {
        return Err(ReactionUsabilityError::NoTriggerEvent);
    }

    if let Some(scope) = engine_state.scope_for_entity(actor)
        && scope.pending_events().is_empty()
    {
        return Err(ReactionUsabilityError::NoPendingEvent);
    }

    Ok(())
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum VariantUsabilityError {
    VariantRequired {
        action_id: ActionId,
        variants: Vec<ActionVariantId>,
    },
    UnknownVariant {
        action_id: ActionId,
        options: Vec<ActionVariantId>,
        choice: ActionVariantId,
    },
    UnexpectedVariant {
        action_id: ActionId,
        variant: ActionVariantId,
    },
}

fn variant_usable(
    action: &Action,
    variant_id: Option<&ActionVariantId>,
) -> Result<(), VariantUsabilityError> {
    match (action.kind(), variant_id) {
        (ActionKind::Variant { variants, .. }, None) => {
            Err(VariantUsabilityError::VariantRequired {
                action_id: action.id.clone(),
                variants: variants.clone(),
            })
        }

        (ActionKind::Variant { variants, .. }, Some(variant_id)) => {
            if action.kind().variant(variant_id).is_some() {
                Ok(())
            } else {
                Err(VariantUsabilityError::UnknownVariant {
                    action_id: action.id.clone(),
                    options: variants.clone(),
                    choice: variant_id.clone(),
                })
            }
        }

        (_, Some(variant_id)) => Err(VariantUsabilityError::UnexpectedVariant {
            action_id: action.id.clone(),
            variant: variant_id.clone(),
        }),

        (_, None) => Ok(()),
    }
}

pub fn action_usable_on_targets(
    engine_state: &EngineState,
    actor: Entity,
    action_id: &ActionId,
    variant_id: Option<&ActionVariantId>,
    context: &ActionContext,
    resource_cost: &ResourceAmountMap,
    targets: &[TargetInstance],
    skip_checks: &[ActionUsabilityCheck],
) -> Result<(), ActionUsabilityError> {
    action_usable(
        engine_state,
        actor,
        action_id,
        variant_id,
        context,
        resource_cost,
        skip_checks,
    )?;

    if let Some(action) = get_action(action_id)
        && let Some(target_usability) = &action.target_usability
    {
        for target in targets {
            let TargetInstance::Entity { entity, .. } = target else {
                continue;
            };
            if let Some(reason) =
                target_usability(engine_state, actor, entity.id(), action_id, context)
            {
                return Err(ActionUsabilityError::UsabilityFunctionError(reason));
            }
        }
    }

    let targeting_context = targeting_context(&engine_state.world, actor, action_id, context);

    let targeting_check = skip_checks
        .iter()
        .find_map(|check| {
            if let ActionUsabilityCheck::Targeting(check) = check {
                Some(check.clone())
            } else {
                None
            }
        })
        .unwrap_or(Vec::new()); // If no targeting checks are being skipped, use an empty vector

    if let Err(targeting_error) =
        targeting_context.validate_targets(engine_state, actor, targets, &targeting_check)
    {
        return Err(ActionUsabilityError::TargetingError(targeting_error));
    }

    Ok(())
}

pub fn available_actions(engine_state: &EngineState, entity: Entity) -> ActionMap {
    let mut actions = all_actions(engine_state, entity);

    actions.retain(|action_id, action_data| {
        action_data.retain_mut(|(action_context, resource_cost)| {
            action_usable(
                engine_state,
                entity,
                action_id,
                None,
                action_context,
                resource_cost,
                &[
                    // We're looping over all the entity's actions, so checking
                    // if it's known is redundant
                    ActionUsabilityCheck::ActionKnown,
                    // We've not yet decided on a variant (if relevant), so don't
                    // check it yet
                    ActionUsabilityCheck::Variant,
                ],
            )
            .is_ok()
        });

        // Keep the action if there's at least one usable context
        !action_data.is_empty()
    });

    actions
}

pub fn perform_action(engine_state: &mut EngineState, action_data: &ActionData) {
    // TODO: Handle missing action
    let action = get_action(&action_data.action_id)
        .expect("Action not found in character's actions or registry");

    // Set the action on cooldown if applicable
    if let Some(cooldown) = action.cooldown {
        set_cooldown(
            &mut engine_state.world,
            action_data.actor.id(),
            &action_data.action_id,
            cooldown,
        );
    }

    let phases = action.perform(engine_state, action_data);

    if phases.is_empty() {
        debug!("No phases for action, nothing to execute");
        return;
    }

    let actor = action_data.actor.id();
    start_execution(engine_state, actor, action_data.clone(), phases);
    systems::helpers::get_component_mut::<ActivityState>(&mut engine_state.world, actor)
        .set_acting(action, action_data.trigger_event);
}

/// Hands the phases over to the entity's [`ActionExecutor`]. Nothing happens until
/// something advances it: for creatures that's their activity state, which follows
/// the action's timeline.
pub fn start_execution(
    engine_state: &mut EngineState,
    executor: Entity,
    action_data: ActionData,
    phases: Vec<PhaseState>,
) {
    systems::helpers::get_component_mut::<ActionExecutor>(&mut engine_state.world, executor)
        .execution
        .replace(ActionExecution::new(executor, action_data, phases));
    systems::helpers::set_component(&mut engine_state.world, executor, Executing);
}

pub fn finish_execution(engine_state: &mut EngineState, executor: Entity) {
    systems::helpers::get_component_mut::<ActionExecutor>(&mut engine_state.world, executor)
        .execution
        .take();
    // It's not there if the action had nothing to execute
    let _ = engine_state.world.remove_one::<Executing>(executor);
}

pub fn execution_status(engine_state: &EngineState, entity: Entity) -> Option<ExecutionStatus> {
    systems::helpers::get_component::<ActionExecutor>(&engine_state.world, entity)
        .execution
        .as_ref()
        .map(ActionExecution::status)
}

/// Runs `operation` on the entity's execution with full access to the game
/// state; the execution is temporarily taken out of the table for borrow
/// separation
fn with_execution(
    engine_state: &mut EngineState,
    entity: Entity,
    operation: impl FnOnce(&mut ActionExecution, &mut EngineState),
) {
    let Some(mut execution) =
        systems::helpers::get_component_mut::<ActionExecutor>(&mut engine_state.world, entity)
            .execution
            .take()
    else {
        return;
    };

    operation(&mut execution, engine_state);

    systems::helpers::get_component_mut::<ActionExecutor>(&mut engine_state.world, entity)
        .execution
        .replace(execution);
}

/// Safe to call every frame: only a running execution advances, and a finished
/// one is cleaned up
pub fn advance_execution(engine_state: &mut EngineState, entity: Entity) {
    match execution_status(engine_state, entity) {
        Some(ExecutionStatus::Running) => {
            with_execution(engine_state, entity, |execution, engine_state| {
                execution.advance(engine_state)
            });
        }
        Some(ExecutionStatus::Done) => {
            finish_execution(engine_state, entity);
        }
        Some(ExecutionStatus::Waiting(_)) | None => {}
    }
}

pub fn projectile_impact(engine_state: &mut EngineState, entity: Entity) {
    with_execution(engine_state, entity, |execution, engine_state| {
        execution.resume_from_projectile(engine_state)
    });
}

/// Re-run executions in this scope that are waiting on an event resolution.
/// Safe to call speculatively: an execution whose result hasn't arrived yet
/// simply parks again.
pub fn resume_waiting_executions(engine_state: &mut EngineState, scope: EventScope) {
    let waiting: Vec<Entity> = engine_state
        .world
        .query::<&ActionExecutor>()
        .iter()
        .filter(|(_, executor)| {
            let Some(execution) = &executor.execution else {
                return false;
            };

            // The executor might not have a scope of its own, e.g. a zone acting
            // on behalf of its owner
            execution.status() == ExecutionStatus::Waiting(WaitReason::EventResolution)
                && engine_state.scope_id_for_entity(execution.action.actor.id()) == scope
        })
        .map(|(entity, _)| entity)
        .collect();

    debug!(
        "Resuming waiting executions in scope {:?}: {:?}",
        scope, waiting
    );

    for entity in waiting {
        with_execution(engine_state, entity, |execution, engine_state| {
            execution.resume_from_event(engine_state)
        });
    }
}

/// The entities a phase affects when it's aimed at `target`, according to the
/// action's own targeting
pub fn phase_targets(
    engine_state: &EngineState,
    action_data: &ActionData,
    phase_targets: &PhaseTargets,
    target: &TargetInstance,
) -> Vec<Entity> {
    match phase_targets {
        PhaseTargets::Inherited => {
            get_targeted_entities(engine_state, action_data, Some(vec![target.clone()]))
        }
        PhaseTargets::Shape(shape) => {
            entities_in_shape_at_target(engine_state, action_data, target, shape.as_ref())
        }
        PhaseTargets::Actor => vec![action_data.actor.id()],
    }
}

pub fn get_targeted_entities(
    engine_state: &EngineState,
    action_data: &ActionData,
    specific_targets: Option<Vec<TargetInstance>>,
) -> Vec<Entity> {
    let mut entities = Vec::new();
    let targeting_context = targeting_context(
        &engine_state.world,
        action_data.actor.id(),
        &action_data.action_id,
        &action_data.context,
    );

    let targets = specific_targets.unwrap_or_else(|| action_data.targets.clone());

    match &targeting_context.kind {
        TargetingKind::SelfTarget | TargetingKind::Single | TargetingKind::Multiple { .. } => {
            for target in &targets {
                match target {
                    TargetInstance::Entity { entity, .. } => entities.push(entity.id()),
                    TargetInstance::Point(point) => {
                        if let Some(entity) =
                            systems::geometry::get_entity_at_point(&engine_state.world, *point)
                        {
                            entities.push(entity);
                        }
                    }
                }
            }
        }

        TargetingKind::Area {
            shape,
            fixed_on_actor,
            filters,
        } => {
            for target in &targets {
                let point = target_point(engine_state, target);
                entities.extend(entities_in_area(
                    engine_state,
                    action_data,
                    &targeting_context,
                    shape,
                    *fixed_on_actor,
                    &point,
                    &[EntityFilter::All],
                ));
            }

            // Edge case handling for targeting unoccupied areas, e.g. Misty Step
            // If there are no targets the corresponding `PhaseState` will not have
            // any steps, so the action won't do anything. To avoid this, we return
            // the actor as the target
            for filter in filters {
                if filter == &AreaFilter::Unoccupied && entities.is_empty() {
                    return vec![action_data.actor.id()];
                }
            }
        }
    }
    entities
}

/// Entities inside `shape` centered on `target`, filtered by the action's own
/// allowed-target rules. Used by action phases that derive their targets from a
/// previously chosen target (e.g. Ice Knife's burst around the struck creature).
pub fn entities_in_shape_at_target(
    engine_state: &EngineState,
    action_data: &ActionData,
    target: &TargetInstance,
    shape: &AreaShapeFunction,
) -> Vec<Entity> {
    let targeting_context = targeting_context_data(&engine_state.world, action_data);
    let shape = shape(
        &engine_state.world,
        action_data.actor.id(),
        &action_data.context,
    );
    let point = target_point(engine_state, target);
    entities_in_area(
        engine_state,
        action_data,
        &targeting_context,
        &shape,
        false,
        &point,
        &targeting_context.allowed_entities,
    )
}

fn target_point(engine_state: &EngineState, target: &TargetInstance) -> Point3<f32> {
    match target {
        TargetInstance::Entity { entity, .. } => {
            systems::geometry::get_foot_position(&engine_state.world, entity.id()).unwrap()
        }
        TargetInstance::Point(point) => *point,
    }
}

fn entities_in_area(
    engine_state: &EngineState,
    action_data: &ActionData,
    targeting_context: &TargetingContext,
    shape: &AreaShape,
    fixed_on_actor: bool,
    point: &Point3<f32>,
    filters: &[EntityFilter],
) -> Vec<Entity> {
    let shape_transform = shape.parry3d_shape(
        &engine_state.world,
        action_data.actor.id(),
        fixed_on_actor,
        point,
    );

    let mut entities_in_shape = systems::geometry::entities_in_shape(
        &engine_state.world,
        shape_transform.shape.as_ref(),
        &shape_transform.transform,
        filters,
        Some(action_data.actor.id()),
    );

    // Only keep the entities that are valid targets
    entities_in_shape.retain(|entity| {
        targeting_context
            .allowed_target(&engine_state.world, *entity, Some(action_data.actor.id()))
            .is_ok()
    });

    // Check if any of the entities are behind cover and remove them
    // TODO: Not sure what the best way to do this is, I guess it
    // depends on the shape?

    if fixed_on_actor {
        let actor_shape =
            systems::geometry::get_shape(&engine_state.world, action_data.actor.id()).unwrap();
        let actor_position = actor_shape.position();

        entities_in_shape.retain(|entity| {
            systems::geometry::line_of_sight_entity_point_filter(
                &engine_state.world,
                &engine_state.geometry,
                *entity,
                &actor_position,
                &LineOfSightTrajectory::Ray,
                &RaycastFilter::World,
            )
            .has_line_of_sight
        });
    } else if let AreaShape::Sphere { .. } = shape {
        entities_in_shape.retain(|entity| {
            systems::geometry::line_of_sight_entity_point_filter(
                &engine_state.world,
                &engine_state.geometry,
                *entity,
                point,
                &LineOfSightTrajectory::Ray,
                // TODO: Can't hide behind other entities?
                &RaycastFilter::World,
            )
            .has_line_of_sight
        });
    }

    entities_in_shape
}

pub fn targeting_context(
    world: &World,
    entity: Entity,
    action_id: &ActionId,
    context: &ActionContext,
) -> TargetingContext {
    // TODO: Handle missing action
    get_action(action_id).unwrap().targeting()(world, entity, context)
}

pub fn targeting_context_data(world: &World, action_data: &ActionData) -> TargetingContext {
    targeting_context(
        world,
        action_data.actor.id(),
        &action_data.action_id,
        &action_data.context,
    )
}

pub fn available_reactions_to_event(
    engine_state: &EngineState,
    reactor: Entity,
    event: &Event,
    skip_checks: &[ActionUsabilityCheck],
) -> Vec<ActionData> {
    let mut reactions = Vec::new();

    let available = systems::actions::available_actions(engine_state, reactor);
    let world = &engine_state.world;
    for (reaction_id, contexts_and_costs) in available {
        let Some(reaction) = systems::actions::get_action(&reaction_id) else {
            continue;
        };

        let Some(trigger) = &reaction.reaction_trigger else {
            continue;
        };

        // Only run the (Lua) trigger function for event kinds it has declared
        if !trigger.events.contains(&EventKindTag::from(&event.kind)) {
            continue;
        }

        if (trigger.function)(engine_state, &reactor, event) {
            for (context, resource_cost) in &contexts_and_costs {
                let candidates = match trigger.targets {
                    ReactionTargets::Reactor => vec![reactor],
                    ReactionTargets::TriggerActor => vec![event.actor().unwrap()],
                    // Only a broad phase; `action_usable_on_targets` does the
                    // exact range, filter and line of sight checks
                    ReactionTargets::Choose => {
                        let targeting_context =
                            targeting_context(world, reactor, &reaction_id, context);
                        systems::geometry::entities_in_range_of_entity(
                            world,
                            reactor,
                            &targeting_context.range.max(),
                            &targeting_context.allowed_entities,
                        )
                    }
                };

                for candidate in candidates {
                    let target =
                        TargetInstance::entity(EntityIdentifier::from_world(world, candidate));

                    let usability_result = action_usable_on_targets(
                        engine_state,
                        reactor,
                        &reaction_id,
                        // TODO: For now assume that no reaction has variants
                        None,
                        context,
                        resource_cost,
                        &[target.clone()],
                        skip_checks,
                    );

                    if usability_result.is_ok() {
                        reactions.push(
                            ActionData::new(
                                EntityIdentifier::from_world(world, reactor),
                                reaction_id.clone(),
                                context.clone(),
                                resource_cost.clone(),
                                vec![target],
                            )
                            .with_trigger_event(event.id),
                        );
                    }
                }
            }
        }
    }

    reactions
}
