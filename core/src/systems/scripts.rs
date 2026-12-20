use hecs::Entity;
use tracing::error;

use crate::{
    components::{
        ability::Ability,
        actions::action::{ActionConditionResolution, ActionContext, ActionResult},
        d20::{D20Check, D20CheckResult},
        damage::{DamageMitigationResult, DamageRoll, DamageRollResult},
        effects::effect::{EffectInstance, EffectLifetime},
        id::{ActionId, EffectId, ScriptId},
        items::equipment::armor::ArmorClass,
        resource::ResourceAmountMap,
        speed::Speed,
    },
    engine::{action_prompt::ActionData, engine_state::EngineState, event::Event},
    registry::registry::ScriptsRegistry,
    scripts::{script::ScriptError, script_engine::ScriptEngine},
    systems::time::RestKind,
};

// TODO: Since we only have single languauge support, do we still need all these
// evaluate_* functions?

pub fn evaluate_reaction_trigger(
    reaction_trigger: &ScriptId,
    engine_state: &EngineState,
    reactor: Entity,
    event: &Event,
) -> bool {
    let script = ScriptsRegistry::get(reaction_trigger).unwrap_or_else(|| {
        panic!(
            "Reaction trigger script not found in registry: {:?}",
            reaction_trigger
        )
    });
    match ScriptEngine::current().evaluate_reaction_trigger(script, engine_state, reactor, event) {
        Ok(result) => result,
        Err(err) => {
            error!(
                "Error evaluating reaction trigger script {:?} for reactor {:?}: {:?}",
                reaction_trigger, reactor, err
            );
            false
        }
    }
}

pub fn evaluate_event_filter(
    event_filter: &ScriptId,
    event: &Event,
    applier: Entity,
    target: Entity,
) -> bool {
    let script = ScriptsRegistry::get(event_filter).unwrap_or_else(|| {
        panic!(
            "Event filter script not found in registry: {:?}",
            event_filter
        )
    });
    match ScriptEngine::current().evaluate_event_filter(script, event, applier, target) {
        Ok(result) => result,
        Err(err) => {
            error!(
                "Error evaluating event filter script {:?} for target {:?}: {:?}",
                event_filter, target, err
            );
            false
        }
    }
}

pub fn evaluate_reaction_body(
    reaction_body: &ScriptId,
    engine_state: &mut EngineState,
    reaction: &ActionData,
    event: &mut Event,
) {
    let script = ScriptsRegistry::get(reaction_body)
        .unwrap_or_else(|| panic!("Reaction script not found in registry: {:?}", reaction_body));
    if let Err(err) =
        ScriptEngine::current().evaluate_reaction_body(script, engine_state, reaction, event)
    {
        error!(
            "Error evaluating reaction body script {:?} for reactor {:?}: {:?}",
            reaction_body,
            reaction.actor.id(),
            err
        );
    }
}

pub fn evaluate_action_payload(
    action_payload: &ScriptId,
    engine_state: &mut EngineState,
    action: &ActionData,
    target: Entity,
    resolution: &ActionConditionResolution,
) {
    let script = ScriptsRegistry::get(action_payload).unwrap_or_else(|| {
        panic!(
            "Action payload script not found in registry: {:?}",
            action_payload
        )
    });
    if let Err(err) = ScriptEngine::current().evaluate_action_payload(
        script,
        engine_state,
        action,
        target,
        resolution,
    ) {
        error!(
            "Error evaluating action payload script {:?} for target {:?}: {:?}",
            action_payload, target, err
        );
    }
}

pub fn evaluate_resource_cost_hook(
    resource_cost_hook: &ScriptId,
    engine_state: &EngineState,
    entity: Entity,
    action_id: &ActionId,
    action_context: &ActionContext,
    resource_cost: &mut ResourceAmountMap,
) {
    let script = ScriptsRegistry::get(resource_cost_hook).unwrap_or_else(|| {
        panic!(
            "Resource cost hook script not found in registry: {:?}",
            resource_cost_hook
        )
    });
    if let Err(err) = ScriptEngine::current().evaluate_resource_cost_hook(
        script,
        engine_state,
        entity,
        action_id,
        action_context,
        resource_cost,
    ) {
        error!(
            "Error evaluating resource cost hook script {:?} for entity {:?}: {:?}",
            resource_cost_hook, entity, err
        );
    }
}

pub fn evaluate_action_hook(
    action_hook: &ScriptId,
    engine_state: &mut EngineState,
    action: &ActionData,
) {
    let script = ScriptsRegistry::get(action_hook).unwrap_or_else(|| {
        panic!(
            "Action hook script not found in registry: {:?}",
            action_hook
        )
    });
    if let Err(err) = ScriptEngine::current().evaluate_action_hook(script, engine_state, action) {
        error!(
            "Error evaluating action hook script {:?}: {:?}",
            action_hook, err
        );
    }
}

pub fn evaluate_action_result_hook(
    action_result_hook: &ScriptId,
    engine_state: &mut EngineState,
    action: &ActionData,
    results: &ActionResult,
) {
    let script = ScriptsRegistry::get(action_result_hook).unwrap_or_else(|| {
        panic!(
            "Action result hook script not found in registry: {:?}",
            action_result_hook
        )
    });
    if let Err(err) =
        ScriptEngine::current().evaluate_action_result_hook(script, engine_state, action, results)
    {
        error!(
            "Error evaluating action result hook script {:?}: {:?}",
            action_result_hook, err
        );
    }
}

pub fn evaluate_armor_class_hook(
    armor_class_hook: &ScriptId,
    engine_state: &EngineState,
    entity: Entity,
    armor_class: &mut ArmorClass,
) {
    let script = ScriptsRegistry::get(armor_class_hook).unwrap_or_else(|| {
        panic!(
            "Armor class hook script not found in registry: {:?}",
            armor_class_hook
        )
    });
    if let Err(err) =
        ScriptEngine::current().evaluate_armor_class_hook(script, engine_state, entity, armor_class)
    {
        error!(
            "Error evaluating armor class hook script {:?} for entity {:?}: {:?}",
            armor_class_hook, entity, err
        );
    }
}

pub fn evaluate_speed_hook(
    speed_hook: &ScriptId,
    engine_state: &EngineState,
    entity: Entity,
    speed: &mut Speed,
) {
    let script = ScriptsRegistry::get(speed_hook)
        .unwrap_or_else(|| panic!("Speed hook script not found in registry: {:?}", speed_hook));
    if let Err(err) =
        ScriptEngine::current().evaluate_speed_hook(script, engine_state, entity, speed)
    {
        error!(
            "Error evaluating speed hook script {:?} for entity {:?}: {:?}",
            speed_hook, entity, err
        );
    }
}

pub fn evaluate_effect_lifetime_hook(
    effect_lifetime_hook: &ScriptId,
    engine_state: &EngineState,
    applier: Entity,
    target: Entity,
    effect_id: &EffectId,
    lifetime: &mut EffectLifetime,
) {
    let script = ScriptsRegistry::get(effect_lifetime_hook).unwrap_or_else(|| {
        panic!(
            "Effect lifetime hook script not found in registry: {:?}",
            effect_lifetime_hook
        )
    });
    if let Err(err) = ScriptEngine::current().evaluate_effect_lifetime_hook(
        script,
        engine_state,
        applier,
        target,
        effect_id,
        lifetime,
    ) {
        error!(
            "Error evaluating effect lifetime hook script {:?} for effect {:?} on entity {:?}: {:?}",
            effect_lifetime_hook, effect_id, target, err
        );
    }
}

pub fn evaluate_d20_ability_hook(
    ability_hook: &ScriptId,
    engine_state: &EngineState,
    entity: Entity,
    check: &D20Check,
) -> Option<Ability> {
    let script = ScriptsRegistry::get(ability_hook).unwrap_or_else(|| {
        panic!(
            "D20 ability hook script not found in registry: {:?}",
            ability_hook
        )
    });
    match ScriptEngine::current().evaluate_d20_ability_hook(script, engine_state, entity, check) {
        Ok(result) => result,
        Err(err) => {
            error!(
                "Error evaluating d20 ability hook script {:?} for entity {:?}: {:?}",
                ability_hook, entity, err
            );
            None
        }
    }
}

pub fn evaluate_d20_check_hook(
    check_hook: &ScriptId,
    engine_state: &EngineState,
    entity: Entity,
    check: &mut D20Check,
) {
    let script = ScriptsRegistry::get(check_hook).unwrap_or_else(|| {
        panic!(
            "D20 check hook script not found in registry: {:?}",
            check_hook
        )
    });
    if let Err(err) =
        ScriptEngine::current().evaluate_d20_check_hook(script, engine_state, entity, check)
    {
        error!(
            "Error evaluating d20 check hook script {:?} for entity {:?}: {:?}",
            check_hook, entity, err
        );
    }
}

pub fn evaluate_d20_result_hook(
    result_hook: &ScriptId,
    engine_state: &EngineState,
    entity: Entity,
    result: &mut D20CheckResult,
) {
    let script = ScriptsRegistry::get(result_hook).unwrap_or_else(|| {
        panic!(
            "D20 result hook script not found in registry: {:?}",
            result_hook
        )
    });
    if let Err(err) =
        ScriptEngine::current().evaluate_d20_result_hook(script, engine_state, entity, result)
    {
        error!(
            "Error evaluating d20 result hook script {:?} for entity {:?}: {:?}",
            result_hook, entity, err
        );
    }
}

pub fn evaluate_damage_roll_hook(
    damage_roll_hook: &ScriptId,
    engine_state: &EngineState,
    entity: Entity,
    damage_roll: &mut DamageRoll,
    action: &ActionData,
    resolution: &ActionConditionResolution,
) {
    let script = ScriptsRegistry::get(damage_roll_hook).unwrap_or_else(|| {
        panic!(
            "Damage roll hook script not found in registry: {:?}",
            damage_roll_hook
        )
    });
    if let Err(err) = ScriptEngine::current().evaluate_damage_roll_hook(
        script,
        engine_state,
        entity,
        damage_roll,
        action,
        resolution,
    ) {
        error!(
            "Error evaluating damage roll hook script {:?} for entity {:?}: {:?}",
            damage_roll_hook, entity, err
        );
    }
}

pub fn evaluate_damage_roll_result_hook(
    damage_roll_result_hook: &ScriptId,
    engine_state: &EngineState,
    entity: Entity,
    damage_roll_result: &mut DamageRollResult,
    action: &ActionData,
    resolution: &ActionConditionResolution,
) {
    let script = ScriptsRegistry::get(damage_roll_result_hook).unwrap_or_else(|| {
        panic!(
            "Damage roll result hook script not found in registry: {:?}",
            damage_roll_result_hook
        )
    });
    if let Err(err) = ScriptEngine::current().evaluate_damage_roll_result_hook(
        script,
        engine_state,
        entity,
        damage_roll_result,
        action,
        resolution,
    ) {
        error!(
            "Error evaluating damage roll result hook script {:?} for entity {:?}: {:?}",
            damage_roll_result_hook, entity, err
        );
    }
}

pub fn evaluate_pre_damage_mitigation_hook(
    pre_damage_mitigation_hook: &ScriptId,
    engine_state: &EngineState,
    entity: Entity,
    effect: &EffectInstance,
    damage_roll_result: &mut DamageRollResult,
    action: Option<&ActionData>,
    resolution: Option<&ActionConditionResolution>,
) {
    let script = ScriptsRegistry::get(pre_damage_mitigation_hook).unwrap_or_else(|| {
        panic!(
            "Pre damage mitigation hook script not found in registry: {:?}",
            pre_damage_mitigation_hook
        )
    });
    if let Err(err) = ScriptEngine::current().evaluate_pre_damage_mitigation_hook(
        script,
        engine_state,
        entity,
        effect,
        damage_roll_result,
        action,
        resolution,
    ) {
        error!(
            "Error evaluating pre-damage mitigation hook script {:?} for entity {:?}: {:?}",
            pre_damage_mitigation_hook, entity, err
        );
    }
}

pub fn evaluate_post_damage_mitigation_hook(
    damage_mitigation_hook: &ScriptId,
    engine_state: &EngineState,
    entity: Entity,
    damage_mitigation_result: &mut DamageMitigationResult,
    action: Option<&ActionData>,
    resolution: Option<&ActionConditionResolution>,
) {
    let script = ScriptsRegistry::get(damage_mitigation_hook).unwrap_or_else(|| {
        panic!(
            "Post damage mitigation hook script not found in registry: {:?}",
            damage_mitigation_hook
        )
    });
    if let Err(err) = ScriptEngine::current().evaluate_post_damage_mitigation_hook(
        script,
        engine_state,
        entity,
        damage_mitigation_result,
        action,
        resolution,
    ) {
        error!(
            "Error evaluating post-damage mitigation hook script {:?} for entity {:?}: {:?}",
            damage_mitigation_hook, entity, err
        );
    }
}

pub fn evaluate_death_hook(
    death_hook: &ScriptId,
    engine_state: &mut EngineState,
    victim: Entity,
    killer: Option<Entity>,
    applier: Option<Entity>,
) {
    let script = ScriptsRegistry::get(death_hook)
        .unwrap_or_else(|| panic!("Death hook script not found in registry: {:?}", death_hook));
    if let Err(err) =
        ScriptEngine::current().evaluate_death_hook(script, engine_state, victim, killer, applier)
    {
        error!(
            "Error evaluating death hook script {:?} for entity {:?}: {:?}",
            death_hook, victim, err
        );
    }
}

pub fn evaluate_pre_death_hook(
    script_id: &ScriptId,
    engine_state: &mut EngineState,
    victim: Entity,
    killer: Option<Entity>,
    applier: Option<Entity>,
) {
    let script = ScriptsRegistry::get(script_id).unwrap_or_else(|| {
        panic!(
            "Pre-death hook script not found in registry: {:?}",
            script_id
        )
    });
    if let Err(err) = ScriptEngine::current().evaluate_pre_death_hook(
        script,
        engine_state,
        victim,
        killer,
        applier,
    ) {
        error!(
            "Error evaluating pre-death hook script {:?} for entity {:?}: {:?}",
            script_id, victim, err
        );
    }
}

pub fn evaluate_rest_hook(
    script_id: &ScriptId,
    engine_state: &mut EngineState,
    entity: Entity,
    kind: &RestKind,
) {
    let script = ScriptsRegistry::get(script_id)
        .unwrap_or_else(|| panic!("Rest hook script not found in registry: {:?}", script_id));
    if let Err(err) = ScriptEngine::current().evaluate_rest_hook(script, engine_state, entity, kind)
    {
        error!(
            "Error evaluating rest hook script {:?} for entity {:?}: {:?}",
            script_id, entity, err
        );
    }
}

pub fn evaluate_turn_start_hook(
    script_id: &ScriptId,
    engine_state: &mut EngineState,
    entity: Entity,
) {
    let script = ScriptsRegistry::get(script_id)
        .unwrap_or_else(|| panic!("Turn start hook script not found: {:?}", script_id));
    if let Err(err) = ScriptEngine::current().evaluate_turn_start_hook(script, engine_state, entity)
    {
        error!(
            "Error evaluating turn start hook script {:?} for entity {:?}: {:?}",
            script_id, entity, err
        );
    }
}

pub fn evaluate_action_usability(
    action_usability: &ScriptId,
    engine_state: &EngineState,
    entity: Entity,
    action_id: &ActionId,
    action_context: &ActionContext,
) -> Option<String> {
    let script = ScriptsRegistry::get(action_usability).unwrap_or_else(|| {
        panic!(
            "Action usability script not found in registry: {:?}",
            action_usability
        )
    });
    match ScriptEngine::current().evaluate_action_usability(
        script,
        engine_state,
        entity,
        action_id,
        action_context,
    ) {
        Ok(result) => result,
        Err(err) => Some(usability_script_error(action_usability, entity, err)),
    }
}

pub fn evaluate_action_usability_hook(
    action_usability_hook: &ScriptId,
    engine_state: &EngineState,
    entity: Entity,
    action_id: &ActionId,
    action_context: &ActionContext,
) -> Option<String> {
    let script = ScriptsRegistry::get(action_usability_hook).unwrap_or_else(|| {
        panic!(
            "Action usability hook script not found in registry: {:?}",
            action_usability_hook
        )
    });
    match ScriptEngine::current().evaluate_action_usability_hook(
        script,
        engine_state,
        entity,
        action_id,
        action_context,
    ) {
        Ok(result) => result,
        Err(err) => Some(usability_script_error(action_usability_hook, entity, err)),
    }
}

pub fn evaluate_target_usability(
    target_usability: &ScriptId,
    engine_state: &EngineState,
    entity: Entity,
    target: Entity,
    action_id: &ActionId,
    action_context: &ActionContext,
) -> Option<String> {
    let script = ScriptsRegistry::get(target_usability).unwrap_or_else(|| {
        panic!(
            "Target usability script not found in registry: {:?}",
            target_usability
        )
    });
    match ScriptEngine::current().evaluate_target_usability(
        script,
        engine_state,
        entity,
        target,
        action_id,
        action_context,
    ) {
        Ok(result) => result,
        Err(err) => Some(usability_script_error(target_usability, entity, err)),
    }
}

fn usability_script_error(script: &ScriptId, entity: Entity, err: ScriptError) -> String {
    error!(
        "Error evaluating usability script {:?} for entity {:?}: {:?}",
        script, entity, err
    );
    format!("Script error in {}: {:?}", script, err)
}

pub fn evaluate_attacked_hook(
    attacked_hook: &ScriptId,
    engine_state: &EngineState,
    effect: &EffectInstance,
    victim: Entity,
    attacker: Entity,
    check: &mut D20Check,
) {
    let script = ScriptsRegistry::get(attacked_hook).unwrap_or_else(|| {
        panic!(
            "Attacked hook script not found in registry: {:?}",
            attacked_hook
        )
    });
    if let Err(err) = ScriptEngine::current().evaluate_attacked_hook(
        script,
        engine_state,
        effect,
        victim,
        attacker,
        check,
    ) {
        error!(
            "Error evaluating attacked hook script {:?} for victim {:?}: {:?}",
            attacked_hook, victim, err
        );
    }
}
