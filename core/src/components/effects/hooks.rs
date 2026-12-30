use std::{fmt, sync::Arc};

use hecs::Entity;

use crate::{
    components::{
        ability::Ability,
        actions::action::{ActionConditionResolution, ActionContext, ActionResult},
        d20::{D20Check, D20CheckResult},
        damage::{DamageMitigationResult, DamageRoll, DamageRollResult},
        effects::effect::EffectInstance,
        id::{ActionId, EffectId},
        items::equipment::armor::ArmorClass,
        modifier::ModifierSource,
        resource::ResourceAmountMap,
        speed::Speed,
        time::Lifetime,
    },
    engine::{action_prompt::ActionData, engine_state::EngineState},
    systems::time::RestKind,
};

/// Adds the effect's modifiers under the given source
pub type ApplyEffectHook =
    Arc<dyn Fn(&mut EngineState, Entity, &ModifierSource, Option<&ActionContext>) + Send + Sync>;
/// Hook for how long an effect lasts. Parameters are: applier,
/// target, the effect about to be applied, its lifetime.
pub type EffectLifetimeHook =
    Arc<dyn Fn(&EngineState, Entity, Entity, &EffectId, &mut Lifetime) + Send + Sync>;
/// Removes the modifiers that were added under the given source
pub type UnapplyEffectHook = Arc<dyn Fn(&mut EngineState, Entity, &ModifierSource) + Send + Sync>;
/// Hook for when an entity is attacked. Parameters are: world, effect instance,
/// victim, attacker, the attacker's (not yet rolled) check.
pub type AttackedHook =
    Arc<dyn Fn(&EngineState, &EffectInstance, Entity, Entity, &mut D20Check) + Send + Sync>;
pub type ArmorClassHook = Arc<dyn Fn(&EngineState, Entity, &mut ArmorClass) + Send + Sync>;
pub type SpeedHook = Arc<dyn Fn(&EngineState, Entity, &mut Speed) + Send + Sync>;
pub type D20AbilityHook =
    Arc<dyn Fn(&EngineState, Entity, &D20Check) -> Option<Ability> + Send + Sync>;
pub type D20CheckHook = Arc<dyn Fn(&EngineState, Entity, &mut D20Check) + Send + Sync>;
pub type D20CheckResultHook = Arc<dyn Fn(&EngineState, Entity, &mut D20CheckResult) + Send + Sync>;
pub type DamageRollHook = Arc<
    dyn Fn(&EngineState, Entity, &mut DamageRoll, &ActionData, &ActionConditionResolution)
        + Send
        + Sync,
>;
pub type DamageRollResultHook = Arc<
    dyn Fn(&EngineState, Entity, &mut DamageRollResult, &ActionData, &ActionConditionResolution)
        + Send
        + Sync,
>;
pub type ActionHook = Arc<dyn Fn(&mut EngineState, &ActionData) + Send + Sync>;
pub type ActionResultHook = Arc<dyn Fn(&mut EngineState, &ActionData, &ActionResult) + Send + Sync>;
pub type ResourceCostHook = Arc<
    dyn Fn(&EngineState, Entity, &ActionId, &ActionContext, &mut ResourceAmountMap) + Send + Sync,
>;
/// Hook for effects which block certain actions, returns block reason if any
pub type ActionUsabilityHook =
    Arc<dyn Fn(&EngineState, Entity, &ActionId, &ActionContext) -> Option<String> + Send + Sync>;
pub type PreDamageMitigationHook = Arc<
    dyn Fn(
            &EngineState,
            &EffectInstance,
            Entity,
            &mut DamageRollResult,
            Option<&ActionData>,
            Option<&ActionConditionResolution>,
        ) + Send
        + Sync,
>;
pub type PostDamageMitigationHook = Arc<
    dyn Fn(
            &EngineState,
            Entity,
            &mut DamageMitigationResult,
            Option<&ActionData>,
            Option<&ActionConditionResolution>,
        ) + Send
        + Sync,
>;
/// Runs when an entity drops to 0 HP, but before they're actually declared dead.
/// If anybody's got any objections, this is where to put them, e.g. Death Ward
pub type PreDeathHook =
    Arc<dyn Fn(&mut EngineState, Entity, Option<Entity>, Option<Entity>) + Send + Sync>;
// Entitys in order: 1. victim, 2. killer (if any), 3. effect applier (if any)
pub type DeathHook =
    Arc<dyn Fn(&mut EngineState, Entity, Option<Entity>, Option<Entity>) + Send + Sync>;
pub type RestHook = Arc<dyn Fn(&mut EngineState, Entity, &RestKind) + Send + Sync>;
pub type TurnStartHook = Arc<dyn Fn(&mut EngineState, Entity) + Send + Sync>;

#[derive(Clone)]
pub struct D20CheckHooks {
    pub ability_hook: D20AbilityHook,
    pub check_hook: D20CheckHook,
    pub result_hook: D20CheckResultHook,
}

impl fmt::Debug for D20CheckHooks {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("D20CheckHookPair")
            .field("ability_hook", &"<Fn>")
            .field("check_hook", &"<Fn>")
            .field("result_hook", &"<Fn>")
            .finish()
    }
}

impl D20CheckHooks {
    pub fn combined(hooks: Vec<D20CheckHooks>) -> D20CheckHooks {
        let check_hooks: Vec<D20CheckHook> = hooks.iter().map(|h| h.check_hook.clone()).collect();
        let result_hooks: Vec<D20CheckResultHook> =
            hooks.iter().map(|h| h.result_hook.clone()).collect();
        Self {
            ability_hook: Arc::new(move |engine_state, entity, check| {
                // TODO: Not really sure what to do here, but on the other hand I
                // don't think we'll ever have more than one ability hook on the
                // same effect, so this is probably fine
                for hook in &hooks {
                    if let Some(ability) = (hook.ability_hook)(engine_state, entity, check) {
                        return Some(ability);
                    }
                }
                None
            }),
            check_hook: Arc::new(move |engine_state, entity, check| {
                for hook in &check_hooks {
                    hook(engine_state, entity, check);
                }
            }),
            result_hook: Arc::new(move |engine_state, entity, result| {
                for hook in &result_hooks {
                    hook(engine_state, entity, result);
                }
            }),
        }
    }
}
