use hecs::{Entity, Ref, World};
use tracing::debug;

use crate::{
    components::{
        actions::action::{
            ActionConditionResolution, ActionContext, ActionResultComponent, EffectResult,
            EffectResultKind,
        },
        effects::{
            effect::{
                Effect, EffectGrantedAction, EffectInstance, EffectInstanceId,
                EffectInstanceTemplate, EffectLifetimeTemplate, EffectPhase, EffectStackingPolicy,
                EffectsMap,
            },
            effect_manager::EffectManager,
        },
        id::{EffectId, EntityIdentifier},
        modifier::ModifierSource,
        spells::spellbook::{GrantedSpellSource, SpellSource},
        time::{Lifetime, TimeDuration, TurnBoundary},
    },
    engine::{
        engine_state::EngineState,
        event::{Event, EventListener, ListenerSource},
    },
    registry::registry::EffectsRegistry,
    systems,
};

/// This gets used so often that it deserves its own function
pub fn effects(world: &World, entity: Entity) -> Ref<'_, EffectManager> {
    systems::helpers::get_component::<EffectManager>(world, entity)
}

pub fn effects_mut(world: &mut World, entity: Entity) -> &mut EffectManager {
    systems::helpers::get_component_mut::<EffectManager>(world, entity)
}

#[derive(Debug, Clone, PartialEq)]
pub enum EffectApplicationResult {
    Added(EffectInstanceId),
    RefreshedDuration(EffectInstanceId),
    // TODO: Does anyone care about the replaced effects?
    // Replaced(Vec<EffectInstance>),
}

impl From<EffectApplicationResult> for EffectResultKind {
    fn from(val: EffectApplicationResult) -> Self {
        match val {
            EffectApplicationResult::Added(_) => EffectResultKind::Applied,
            EffectApplicationResult::RefreshedDuration(_) => EffectResultKind::RefreshedDuration,
        }
    }
}

pub fn add_effect_template(
    engine_state: &mut EngineState,
    applier: Entity,
    target: Entity,
    source: ModifierSource,
    template: &EffectInstanceTemplate,
    context: Option<&ActionContext>,
    action_resolution: ActionConditionResolution,
) -> EffectApplicationResult {
    let world = &engine_state.world;
    let instance = template.instantiate(
        world,
        EntityIdentifier::from_world(world, applier),
        target,
        source,
        action_resolution,
    );
    add_effect(engine_state, target, instance, context)
}

/// Adds the effect along with its children
pub fn add_effect(
    engine_state: &mut EngineState,
    target: Entity,
    instance: EffectInstance,
    context: Option<&ActionContext>,
) -> EffectApplicationResult {
    let parent_id = instance.instance_id;
    let applier = instance.applier(&engine_state.world);
    let mut effect_instances = instance.with_children();

    if let Some(applier) = applier {
        let applier_effects = effects(&engine_state.world, applier);
        for instance in effect_instances.values_mut() {
            applier_effects.effect_lifetime(
                engine_state,
                applier,
                target,
                &instance.effect_id,
                &mut instance.lifetime,
            );
        }
    }

    debug!("Adding effect instances: {:?}", effect_instances);

    let result = add_effect_instance(
        engine_state,
        target,
        parent_id,
        &mut effect_instances,
        context,
    );

    debug!(
        "Result of adding effect instance {:?} to entity {:?}: {:?}",
        parent_id, target, result
    );

    if let EffectApplicationResult::Added(parent_id) = result {
        register_end_conditions(engine_state, target, &parent_id);
    }

    result
}

/// [`add_effect`], for effects that aren't part of an action's result, which would
/// otherwise be what announces them
pub fn add_and_announce_effect(
    engine_state: &mut EngineState,
    target: Entity,
    instance: EffectInstance,
    context: Option<&ActionContext>,
) {
    let effect_result = EffectResult {
        resolution: instance.action_resolution.clone(),
        effects: effect_id_and_children(&instance.effect_id),
        result: EffectResultKind::Applied,
    };

    if let EffectApplicationResult::Added(_) = add_effect(engine_state, target, instance, context) {
        engine_state.process_event(Event::action_result_event(
            EntityIdentifier::from_world(&engine_state.world, target),
            ActionResultComponent::Effect(effect_result),
        ));
    }
}

/// Registers the end conditions of every effect on `entity`, for an entity whose
/// effects didn't arrive through `add_effect` (loaded from a save)
pub fn register_all_end_conditions(engine_state: &mut EngineState, entity: Entity) {
    let parents: Vec<_> = effects(&engine_state.world, entity)
        .effects
        .iter()
        .filter(|(_, instance)| instance.is_parent())
        .map(|(id, _)| *id)
        .collect();

    for instance in parents {
        register_end_conditions(engine_state, entity, &instance);
    }
}

/// Counterpart to `register_all_end_conditions`, for an entity leaving the world with
/// its effects still on it. Entities without effects (projectiles) are skipped.
pub fn unregister_all_end_conditions(engine_state: &mut EngineState, entity: Entity) {
    let Ok(effect_manager) = engine_state.world.get::<&EffectManager>(entity) else {
        return;
    };
    let instances: Vec<_> = effect_manager.effects.keys().copied().collect();
    drop(effect_manager);

    for id in instances {
        engine_state
            .event_dispatcher
            .remove_listeners_by_source(&ListenerSource::EffectInstance { id, entity });
    }
}

fn register_end_conditions(
    engine_state: &mut EngineState,
    target: Entity,
    parent_instance: &EffectInstanceId,
) {
    debug!(
        "Registering end conditions for effect instance {:?} on entity {:?}",
        parent_instance, target
    );

    if let Some(parent_instance) = effects(&engine_state.world, target).get(parent_instance) {
        // A departed applier still has its effects end on their other conditions, while
        // conditions about the applier can no longer match anyone
        let applier = parent_instance
            .applier(&engine_state.world)
            .unwrap_or(Entity::DANGLING);

        // End conditions can come from the applying action (e.g. Hold Person's
        // save DC) or from the effect definition itself (e.g. Rage)
        let end_conditions = &parent_instance
            .end_condition
            .iter()
            .chain(parent_instance.effect().end_conditions.iter())
            .collect::<Vec<_>>();

        for end_condition in end_conditions {
            engine_state.event_dispatcher.register_listener(
                EventListener::new(
                    end_condition.event_filter.instantiate(applier, target),
                    end_condition.on_trigger.callback(),
                    ListenerSource::EffectInstance {
                        id: parent_instance.instance_id,
                        entity: target,
                    },
                    false,
                )
                .with_kinds(end_condition.event_filter.kinds()),
            );
        }
    }
}

pub fn add_permanent_effect(
    engine_state: &mut EngineState,
    entity: Entity,
    effect_id: EffectId,
    source: &ModifierSource,
    context: Option<&ActionContext>,
) {
    add_effect_template(
        engine_state,
        entity,
        entity,
        source.clone(),
        &EffectInstanceTemplate {
            effect_id,
            lifetime: EffectLifetimeTemplate::Permanent,
            end_condition: None,
        },
        context,
        ActionConditionResolution::Unconditional,
    );
}

pub fn add_permanent_effects(
    engine_state: &mut EngineState,
    entity: Entity,
    effects: &[EffectId],
    source: &ModifierSource,
    context: Option<&ActionContext>,
) {
    for effect_id in effects {
        add_permanent_effect(engine_state, entity, effect_id.clone(), source, context);
    }
}

fn add_effect_instance(
    engine_state: &mut EngineState,
    entity: Entity,
    instance_id: EffectInstanceId,
    effect_instances: &mut EffectsMap,
    context: Option<&ActionContext>,
) -> EffectApplicationResult {
    if let Some(instance) = effect_instances.shift_remove(&instance_id) {
        let effect = instance.effect();

        match instance.effect().stacking_policy {
            EffectStackingPolicy::Coexist | EffectStackingPolicy::Stack => {}

            EffectStackingPolicy::Replace => {
                if has_effect(engine_state, entity, effect.id()) {
                    debug!("Replacing effect {:?} on entity {:?}", effect.id(), entity);
                    remove_effects_by_id(engine_state, entity, effect.id());
                }
            }

            EffectStackingPolicy::RefreshDuration => {
                if has_effect(engine_state, entity, effect.id()) {
                    debug!(
                        "Refreshing duration of effect {:?} on entity {:?}",
                        effect.id(),
                        entity
                    );
                    refresh_effect_duration(engine_state, entity, effect.id());
                    return EffectApplicationResult::RefreshedDuration(instance_id);
                }
            }
        }

        debug!(
            "Adding effect instance to entity {:?}: {:?} ",
            entity, instance,
        );

        apply_and_replace(engine_state, entity, &instance, context);

        for child_instance in &instance.children {
            add_effect_instance(
                engine_state,
                entity,
                *child_instance,
                effect_instances,
                context,
            );
        }

        effects_mut(&mut engine_state.world, entity).insert(instance);
    }

    EffectApplicationResult::Added(instance_id)
}

fn apply_and_replace(
    engine_state: &mut EngineState,
    entity: Entity,
    effect_instance: &EffectInstance,
    context: Option<&ActionContext>,
) -> Vec<EffectInstance> {
    let effect = effect_instance.effect();

    let replaced = if let Some(replaces) = &effect.replaces {
        // TODO: Not sure how best to find the instance that should be replaced.
        // It's probably always just one?
        remove_effects_by_id(engine_state, entity, replaces)
    } else {
        Vec::new()
    };

    // Every instance shares the effect's actions, and its modifiers too unless they
    // stack, so only the first one adds them
    let is_first = !has_effect(engine_state, entity, effect.id());
    if (is_first || effect.stacking_policy == EffectStackingPolicy::Stack)
        && let Some(on_apply) = &effect.on_apply
    {
        on_apply(
            engine_state,
            entity,
            &effect_instance.modifier_source(),
            context,
        );
    }
    if is_first {
        update_granted_actions(engine_state, entity, effect, EffectPhase::Apply);
    }

    replaced
}

fn update_granted_actions(
    engine_state: &mut EngineState,
    entity: Entity,
    effect: &Effect,
    phase: EffectPhase,
) {
    for action in &effect.actions {
        debug!(
            "{:?} action granted by effect {:?} to entity {:?}: {:?}",
            phase, effect.id, entity, action
        );

        match action {
            EffectGrantedAction::Action { id } => {
                match phase {
                    EffectPhase::Apply => {
                        // TODO: Might need some work under the hood
                        systems::actions::add_action(&mut engine_state.world, entity, id)
                    }
                    EffectPhase::Unapply => {
                        systems::actions::remove_action(&mut engine_state.world, entity, id)
                    }
                }
            }
            EffectGrantedAction::Spell { id, level } => {
                let source = SpellSource::Granted {
                    source: GrantedSpellSource::Effect(effect.id.clone()),
                    level: *level,
                };
                let _ = match phase {
                    EffectPhase::Apply => {
                        systems::spells::add_spell(engine_state, entity, id, &source)
                    }
                    EffectPhase::Unapply => {
                        systems::spells::remove_spell(engine_state, entity, id, &source)
                    }
                };
            }
        }
    }
}

pub fn remove_effect(
    engine_state: &mut EngineState,
    entity: Entity,
    instance_id: &EffectInstanceId,
) -> Vec<EffectInstance> {
    debug!("Removing effect {:?} from entity {:?}", instance_id, entity);

    let mut removed_effects = Vec::new();

    if let Ok(effects) = engine_state
        .world
        .query_one_mut::<&mut EffectManager>(entity)
        && let Some(effect_instance) = effects.remove(instance_id)
    {
        let effect = effect_instance.effect();
        // Likewise, they stay until the last instance is gone
        let was_last = !has_effect(engine_state, entity, effect.id());
        if (was_last || effect.stacking_policy == EffectStackingPolicy::Stack)
            && let Some(on_unapply) = &effect.on_unapply
        {
            on_unapply(engine_state, entity, &effect_instance.modifier_source());
        }
        if was_last {
            update_granted_actions(engine_state, entity, effect, EffectPhase::Unapply);
        }

        engine_state
            .event_dispatcher
            .remove_listeners_by_source(&ListenerSource::EffectInstance {
                id: *instance_id,
                entity,
            });

        systems::spells::release_concentration_on_effect(&engine_state.world, &effect_instance);

        if !effect_instance.is_permanent() && effect_instance.is_parent() {
            engine_state.process_event(Event::action_result_event(
                EntityIdentifier::from_world(&engine_state.world, entity),
                ActionResultComponent::Effect(EffectResult {
                    resolution: ActionConditionResolution::Unconditional,
                    effects: systems::effects::effect_id_and_children(&effect_instance.effect_id),
                    result: EffectResultKind::Removed,
                }),
            ));
        }

        for child_id in effect_instance.children.iter() {
            removed_effects.extend(remove_effect(engine_state, entity, child_id));
        }

        removed_effects.push(effect_instance);
    }

    removed_effects
}

pub fn remove_effects(
    engine_state: &mut EngineState,
    entity: Entity,
    effects: &[EffectInstanceId],
) -> Vec<EffectInstance> {
    let mut removed_effects = Vec::new();
    for effect_id in effects {
        removed_effects.extend(remove_effect(engine_state, entity, effect_id));
    }
    removed_effects
}

pub fn remove_effects_by_source(
    engine_state: &mut EngineState,
    entity: Entity,
    source: &ModifierSource,
) -> Vec<EffectInstance> {
    remove_effects_by_filter(engine_state, entity, |effect_instance| {
        effect_instance.source == *source
    })
}

pub fn remove_effects_by_lifetime(
    engine_state: &mut EngineState,
    entity: Entity,
    lifetime: &Lifetime,
) -> Vec<EffectInstance> {
    remove_effects_by_filter(engine_state, entity, |effect_instance| {
        effect_instance.lifetime == *lifetime
    })
}

pub fn entities_with_effect_lifetime(world: &World, lifetime: &Lifetime) -> Vec<Entity> {
    world
        .query::<&EffectManager>()
        .iter()
        .filter(|(_, manager)| {
            manager
                .effects
                .values()
                .any(|effect| effect.lifetime == *lifetime)
        })
        .map(|(entity, _)| entity)
        .collect()
}

pub fn remove_effects_by_id(
    engine_state: &mut EngineState,
    entity: Entity,
    effect_id: &EffectId,
) -> Vec<EffectInstance> {
    remove_effects_by_filter(engine_state, entity, |effect_instance| {
        effect_instance.effect_id == *effect_id
    })
}

pub fn remove_temporary_effects(
    engine_state: &mut EngineState,
    entity: Entity,
) -> Vec<EffectInstance> {
    remove_effects_by_filter(engine_state, entity, |effect_instance| {
        !effect_instance.is_permanent()
    })
}

fn remove_effects_by_filter(
    engine_state: &mut EngineState,
    entity: Entity,
    filter: impl Fn(&EffectInstance) -> bool,
) -> Vec<EffectInstance> {
    let instance_ids: Vec<EffectInstanceId> = effects(&engine_state.world, entity)
        .iter()
        .filter_map(|(id, effect_instance)| {
            if filter(effect_instance) {
                Some(*id)
            } else {
                None
            }
        })
        .collect();

    let mut removed_effects = Vec::new();

    for instance_id in instance_ids {
        removed_effects.extend(remove_effect(engine_state, entity, &instance_id));
    }

    removed_effects
}

pub fn has_effect(engine_state: &EngineState, entity: Entity, effect_id: &EffectId) -> bool {
    effects(&engine_state.world, entity)
        .iter()
        .any(|(_, effect_instance)| effect_instance.effect_id == *effect_id)
}

pub fn effect_remaining_duration(
    engine_state: &EngineState,
    entity: Entity,
    effect_id: &EffectId,
) -> Option<TimeDuration> {
    effects(&engine_state.world, entity)
        .iter()
        .find(|(_, effect_instance)| effect_instance.effect_id == *effect_id)
        .and_then(|(_, effect_instance)| effect_instance.lifetime.remaining(&engine_state.world))
}

fn instances_by_id(
    engine_state: &EngineState,
    entity: Entity,
    effect_id: &EffectId,
) -> Vec<EffectInstanceId> {
    effects(&engine_state.world, entity)
        .iter()
        .filter_map(|(id, effect_instance)| {
            if effect_instance.effect_id == *effect_id {
                Some(*id)
            } else {
                None
            }
        })
        .collect()
}

fn children_by_parent_id(
    engine_state: &EngineState,
    entity: Entity,
    parent_id: &EffectInstanceId,
) -> Vec<EffectInstanceId> {
    effects(&engine_state.world, entity)
        .iter()
        .filter_map(|(id, effect_instance)| {
            if effect_instance.parent == Some(*parent_id) {
                Some(*id)
            } else {
                None
            }
        })
        .collect()
}

fn instances_and_children_by_id(
    engine_state: &EngineState,
    entity: Entity,
    effect_id: &EffectId,
) -> Vec<EffectInstanceId> {
    let mut instances = instances_by_id(engine_state, entity, effect_id);
    let mut children = Vec::new();

    for instance_id in &instances {
        children.extend(children_by_parent_id(engine_state, entity, instance_id));
    }

    instances.extend(children);
    instances
}

pub fn extend_effect_duration(
    engine_state: &mut EngineState,
    entity: Entity,
    effect_id: &EffectId,
    duration: &TimeDuration,
) {
    let instance_ids = instances_and_children_by_id(engine_state, entity, effect_id);
    update_lifetimes(
        &mut engine_state.world,
        entity,
        &instance_ids,
        |world, lifetime| lifetime.extend(world, duration),
    );
}

pub fn refresh_effect_duration(
    engine_state: &mut EngineState,
    entity: Entity,
    effect_id: &EffectId,
) {
    let instance_ids = instances_and_children_by_id(engine_state, entity, effect_id);
    update_lifetimes(
        &mut engine_state.world,
        entity,
        &instance_ids,
        |world, lifetime| lifetime.refresh(world),
    );
}

/// Makes the lifetimes on `entity` that follow this boundary of `from`'s turns follow
/// another one instead, since `from` is leaving and takes its clock with it
pub fn handover_lifetimes(
    world: &mut World,
    entity: Entity,
    (from, from_boundary): (Entity, TurnBoundary),
    (to, to_boundary): (Entity, TurnBoundary),
) {
    let instance_ids: Vec<_> = effects(world, entity)
        .iter()
        .filter(|(_, instance)| {
            matches!(instance.lifetime, Lifetime::TurnBoundary { entity, boundary, .. }
                if entity == from && boundary == from_boundary)
        })
        .map(|(id, _)| *id)
        .collect();
    update_lifetimes(world, entity, &instance_ids, |world, lifetime| {
        lifetime.handover(world, to, to_boundary)
    });
}

fn update_lifetimes(
    world: &mut World,
    entity: Entity,
    instance_ids: &[EffectInstanceId],
    update: impl Fn(&World, &mut Lifetime),
) {
    for instance_id in instance_ids {
        let Some(mut lifetime) = effects(world, entity)
            .get(instance_id)
            .map(|instance| instance.lifetime)
        else {
            continue;
        };
        update(world, &mut lifetime);
        if let Some(instance) = effects_mut(world, entity).effects.get_mut(instance_id) {
            instance.lifetime = lifetime;
        }
    }
}

pub fn remove_expired_effects(engine_state: &mut EngineState, entity: Entity) {
    let world = &engine_state.world;
    let expired: Vec<_> = effects(world, entity)
        .iter()
        .filter(|(_, instance)| instance.lifetime.is_expired(world))
        .map(|(id, _)| *id)
        .collect();
    remove_effects(engine_state, entity, &expired);
}

pub fn effect_id_and_children(effect_id: &EffectId) -> Vec<EffectId> {
    // Root first, then children recursively
    let mut ids = vec![effect_id.clone()];

    let effect = EffectsRegistry::get(effect_id)
        .unwrap_or_else(|| panic!("Effect definition not found for {}", effect_id));

    for child in &effect.children {
        ids.extend(effect_id_and_children(child));
    }

    ids
}
