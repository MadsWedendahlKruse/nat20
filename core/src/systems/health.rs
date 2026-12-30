use std::{cmp::max, ops::Deref};

use hecs::{Entity, World};
use tracing::debug;

use crate::{
    components::{
        ability::{Ability, AbilityScoreMap},
        actions::action::ActionConditionResolution,
        activity::ActivityState,
        d20::D20CheckDC,
        damage::{DamageMitigationResult, DamageResistances, DamageRollResult},
        health::{
            hit_points::HitPoints,
            life_state::{DEATH_SAVING_THROW_DC, DeathPolicy, LifeState},
        },
        level::CharacterLevels,
        modifier::{ModifierMap, ModifierSource},
        saving_throw::SavingThrowKind,
        spells::{concentration::CONCENTRATION_SAVING_THROW_DC_DEFAULT, spellbook::Spellbook},
    },
    engine::{
        action_prompt::ActionData,
        engine_state::EngineState,
        event::{CallbackResult, Event, EventCallback, EventKind},
    },
    registry::registry::ClassesRegistry,
    systems,
};

pub fn heal(world: &mut World, target: Entity, amount: u32) -> Option<LifeState> {
    if world
        .get::<&LifeState>(target)
        .is_ok_and(|life_state| *life_state == LifeState::Dead)
    {
        return None;
    }

    if let Ok(mut hit_points) = world.get::<&mut HitPoints>(target) {
        let hit_points_before = hit_points.current();
        hit_points.heal(amount);
        if let Ok(mut life_state) = world.get::<&mut LifeState>(target)
            && hit_points.current() > 0
            && hit_points_before == 0
        {
            *life_state = LifeState::Normal;
            return Some(LifeState::Normal);
        }
    }
    None
}

pub fn heal_full(world: &mut World, target: Entity) -> Option<LifeState> {
    // TODO: Bit of a convoluted way to get avoid repeating the life state logic
    let hit_point_max = if let Ok(hit_points) = world.get::<&HitPoints>(target) {
        Some(hit_points.max())
    } else {
        None
    };
    if let Some(max) = hit_point_max {
        return heal(world, target, max);
    }
    None
}

/// The only way back from `LifeState::Dead`, and it does nothing to anyone who's
/// still alive.
pub fn revive(world: &mut World, target: Entity, amount: u32) -> Option<LifeState> {
    let (hit_points, life_state) = world
        .query_one_mut::<(&mut HitPoints, &mut LifeState)>(target)
        .ok()?;
    if *life_state != LifeState::Dead {
        return None;
    }

    hit_points.heal(amount);
    *life_state = LifeState::Normal;
    Some(LifeState::Normal)
}

pub fn damage(
    engine_state: &mut EngineState,
    target: Entity,
    damage_roll_result: &mut DamageRollResult,
    action: Option<&ActionData>,
    resolution: Option<&ActionConditionResolution>,
) -> (Option<DamageMitigationResult>, Option<LifeState>) {
    let resistances =
        if let Ok(resistances) = engine_state.world.get::<&mut DamageResistances>(target) {
            resistances.deref().clone()
        } else {
            DamageResistances::new()
        };

    systems::effects::effects(&engine_state.world, target).pre_damage_mitigation(
        engine_state,
        target,
        damage_roll_result,
        action,
        resolution,
    );

    let mut mitigation_result = resistances.apply(damage_roll_result);

    systems::effects::effects(&engine_state.world, target).post_damage_mitigation(
        engine_state,
        target,
        &mut mitigation_result,
        action,
        resolution,
    );

    let (damage_taken, killed_by_damage, mut new_life_state, removed_temp_hp_source) =
        if let Ok((hit_points, life_state)) = engine_state
            .world
            .query_one_mut::<(&mut HitPoints, &mut LifeState)>(target)
        {
            // Track any changes to the life state of the target
            let mut new_life_state = None;
            // Check if the target is already at 0 HP
            let hp_before_damage = hit_points.current();
            if hit_points.current() == 0 {
                match life_state {
                    LifeState::Stable => {
                        new_life_state = Some(LifeState::unconscious());
                    }

                    LifeState::Unconscious(death_saving_throws) => {
                        if damage_roll_result.crit {
                            death_saving_throws.record_failure(2);
                        } else {
                            death_saving_throws.record_failure(1);
                        }

                        let next_state = death_saving_throws.next_state();
                        if !matches!(next_state, LifeState::Unconscious(_)) {
                            // If the next state is not still unconscious, we need to update it
                            new_life_state = Some(next_state);
                        }
                    }

                    _ => {
                        // Other valid states where HP would be zero are some form of
                        // dead, so no-op
                        // TODO: Validate that this is the case?
                    }
                }
            }

            let damage_taken = mitigation_result.total.max(0) as u32;

            let removed_temp_hp = hit_points.damage(damage_taken);
            debug!(
                "Entity {:?} took {} damage (HP: {} -> {})",
                target,
                damage_taken,
                hp_before_damage,
                hit_points.current()
            );

            (
                damage_taken,
                hp_before_damage > 0 && hit_points.current() == 0,
                new_life_state,
                removed_temp_hp,
            )
        } else {
            return (None, None);
        };

    let killer = action.map(|action| action.actor.id());

    if killed_by_damage {
        let pre_death_hooks: Vec<_> = systems::effects::effects(&engine_state.world, target)
            .collect_hooks_with_applier(&engine_state.world, |effect| effect.pre_death.as_ref());
        for (hook, applier) in pre_death_hooks {
            hook(engine_state, target, killer, applier);
        }
    }

    // Check if they actually died after applying pre-death hooks
    let died = killed_by_damage && !is_alive(&engine_state.world, target);

    if died {
        if let Ok(death_policy) = engine_state.world.get::<&DeathPolicy>(target) {
            new_life_state = Some(death_policy.state_when_killed());
        }

        // Trigger death hooks and remove effects that are not permanent
        let death_hooks: Vec<_> = systems::effects::effects(&engine_state.world, target)
            .collect_hooks_with_applier(&engine_state.world, |effect| effect.on_death.as_ref());
        for (hook, applier) in death_hooks {
            hook(engine_state, target, killer, applier);
        }

        // First, since they might be concentrating on some of their own effects, and removing
        // those isn't losing concentration on them
        systems::spells::break_concentration(engine_state, target);
        systems::effects::remove_temporary_effects(engine_state, target);

        // An action they've already started still has to finish, since it's what advances
        // its execution, and someone who's been pushed still has to land
        if let Ok(mut activity) = engine_state.world.get::<&mut ActivityState>(target)
            && activity.is_moving()
        {
            activity.set_idle();
        }

        // Unblock pending events waiting for the entity to act (if any)
        // TODO: I can't think of a scenario where this would happen, but I've got
        // a feeling that this might be necessary in some edge cases.
        for pending_event in engine_state
            .scope_for_entity_mut(target)
            .pending_events_mut()
        {
            pending_event.blocked_by.remove(&target);
        }
    }

    if let Some(new_life_state) = new_life_state
        && let Ok(mut life_state) = engine_state.world.get::<&mut LifeState>(target)
    {
        *life_state = new_life_state;
    }

    if let Some(source) = &removed_temp_hp_source {
        debug!(
            "Entity {:?} lost temporary hit points from source {:?}",
            target, source
        );
        match source {
            ModifierSource::Effect(effect_id) => {
                // TODO: Source should be EffectInstanceId?
                systems::effects::remove_effects_by_id(engine_state, target, effect_id);
            }
            _ => { /* Other sources don't need to be removed? */ }
        }
    }

    let is_concentrating = {
        let spellbook = systems::helpers::get_component::<Spellbook>(&engine_state.world, target);
        spellbook.concentration_tracker().is_concentrating()
    };

    if is_concentrating {
        debug!(
            "Entity {:?} is concentrating; checking for concentration break due to damage",
            target
        );

        let saving_throw_event = systems::d20::check(
            engine_state,
            target,
            &D20CheckDC::SavingThrow {
                saving_throw: SavingThrowKind::Concentration,
                dc: ModifierMap::from(
                    ModifierSource::Base,
                    max(
                        CONCENTRATION_SAVING_THROW_DC_DEFAULT,
                        damage_taken as i32 / 2,
                    ),
                )
                .evaluate(),
            },
        );
        let callback = EventCallback::new({
            move |engine_state, event, _| {
                if let EventKind::D20CheckResolved { result, dc, .. } = &event.kind
                    && !result.is_success(dc)
                {
                    systems::spells::break_concentration(engine_state, target);
                }
                CallbackResult::None
            }
        });
        engine_state.process_event_with_response_callback(saving_throw_event, callback);
    }

    (Some(mitigation_result), new_life_state)
}

pub fn death_saving_throw(engine_state: &mut EngineState, entity: Entity) {
    if !matches!(
        *systems::helpers::get_component::<LifeState>(&engine_state.world, entity),
        LifeState::Unconscious(_)
    ) {
        return;
    }

    let saving_throw_event = systems::d20::check(
        engine_state,
        entity,
        &D20CheckDC::SavingThrow {
            saving_throw: SavingThrowKind::Death,
            dc: ModifierMap::from(
                ModifierSource::Custom("Death Saving Throw".to_string()),
                DEATH_SAVING_THROW_DC as i32,
            )
            .evaluate(),
        },
    );

    let callback = EventCallback::new(|engine_state, event, _| {
        let EventKind::D20CheckResolved { actor, result, dc } = &event.kind else {
            panic!("Expected D20CheckResolved event");
        };

        let life_state =
            systems::helpers::get_component_mut::<LifeState>(&mut engine_state.world, actor.id());
        let LifeState::Unconscious(ref mut death_saving_throws) = *life_state else {
            return CallbackResult::None;
        };

        let new_state = death_saving_throws.update(result, dc);
        if new_state == *life_state {
            return CallbackResult::None;
        }

        if new_state == LifeState::Normal {
            heal(&mut engine_state.world, actor.id(), 1);
        } else {
            *life_state = new_state;
        }

        CallbackResult::Event(
            Event::new(EventKind::LifeStateChanged {
                entity: actor.clone(),
                new_state,
                actor: None,
            })
            .with_parent(Some(&event.id)),
        )
    });
    engine_state.process_event_with_response_callback(saving_throw_event, callback);
}

pub fn is_alive(world: &World, entity: Entity) -> bool {
    if let Ok(hit_points) = world.get::<&HitPoints>(entity) {
        hit_points.current() > 0
    } else {
        false
    }
}

/// Recalculates the max from the class levels and Constitution, so it has to be called
/// whenever either of them changes
pub fn update_hit_points(world: &mut World, entity: Entity) {
    if let Ok(mut hit_points) = world.get::<&mut HitPoints>(entity)
        && let Ok(class_levels) = world.get::<&CharacterLevels>(entity)
    {
        let total_level = class_levels.total_level();

        if total_level == 0 {
            // TODO: Not sure if this ever happens
            return;
        }

        // Calculate the hit points based on the class levels and the
        // Constitution modifier. Hit points are calculated on a per-level
        // basis. Hit points are calculated as follows:
        // - For level 1, the hit points are the hit die of the first class
        //   + Constitution modifier
        // - For subsequent levels, the hit points are increased by a fixed
        //   amount based on the class + Constitution modifier.

        let constitution_modifier =
            systems::helpers::get_component::<AbilityScoreMap>(world, entity)
                .get(&Ability::Constitution)
                .ability_modifier()
                .total();

        let mut new_max = 0;

        for (class_id, class_level) in class_levels.all_classes() {
            if let Some(class) = ClassesRegistry::get(class_id) {
                for level in 1..=class_level.level() {
                    let hp_increase =
                        if class_id == class_levels.first_class().unwrap() && level == 1 {
                            class.hit_die as i32
                        } else {
                            class.hp_per_level as i32
                        };

                    new_max += (hp_increase + constitution_modifier).max(1) as u32;
                }
            }
        }

        hit_points.update_max(new_max);
    }
}
