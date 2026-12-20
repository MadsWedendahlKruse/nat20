//! mlua-backed script engine. Every thread has its own, see [`ScriptEngine::current`].
//!
//! Each hook closure runs inside [`mlua::Lua::scope`] so any `UserData` we
//! pass in (especially `&mut EngineState` and other mutable data) is
//! destroyed when the scope exits, releasing all script-side borrows before
//! the caller reclaims ownership.

use std::{cell::RefCell, collections::HashMap, rc::Rc, str::FromStr};

use hecs::Entity;
use mlua::{Function, Lua, Table, Value};

use crate::{
    components::{
        ability::Ability,
        actions::action::{ActionConditionResolution, ActionContext, ActionResult},
        d20::{D20Check, D20CheckResult},
        damage::{DamageMitigationResult, DamageRoll, DamageRollResult},
        effects::effect::{EffectInstance, EffectLifetime},
        id::{ActionId, EffectId, EntityIdentifier, ScriptId},
        items::equipment::armor::ArmorClass,
        modifier::FlatModifiable,
        resource::ResourceAmountMap,
        speed::Speed,
    },
    engine::{action_prompt::ActionData, engine_state::EngineState, event::Event},
    registry::registry::REGISTRY_ROOT,
    scripts::{
        script::{Script, ScriptError, ScriptFunction},
        script_api::ScriptEntity,
    },
    systems::time::RestKind,
};

thread_local! {
    static SCRIPT_ENGINE: Rc<ScriptEngine> = Rc::new(ScriptEngine::new());
}

pub struct ScriptEngine {
    lua: Lua,
    /// Scripts can trigger other scripts, so never keep this borrowed while one runs
    module_cache: RefCell<HashMap<ScriptId, Table>>,
}

impl Default for ScriptEngine {
    fn default() -> Self {
        Self::new()
    }
}

impl ScriptEngine {
    /// The one belonging to this thread. Sharing one between threads used to hang, and
    /// the GUI would have to wait for the server's scripts.
    pub fn current() -> Rc<Self> {
        SCRIPT_ENGINE.with(Rc::clone)
    }

    pub fn new() -> Self {
        let lua = Lua::new();

        // Configure package.path so scripts can `require("effects.foo")` and
        // resolve to `<registry_root>/effects/foo.lua`.
        let registry_root = REGISTRY_ROOT.to_string_lossy().replace('\\', "/");
        let path = format!("{0}/?.lua;{0}/?/init.lua", registry_root);
        let cmd = format!("package.path = '{};' .. package.path", path);
        lua.load(cmd)
            .exec()
            .expect("failed to configure package.path");

        ScriptEngine {
            lua,
            module_cache: RefCell::new(HashMap::new()),
        }
    }

    fn load_module(&self, script: &Script) -> Result<Table, ScriptError> {
        if let Some(module) = self.module_cache.borrow().get(&script.id) {
            return Ok(module.clone());
        }

        let chunk = self
            .lua
            .load(&script.content)
            .set_name(script.id.to_string());
        let value: Value = chunk
            .call(())
            .map_err(|e| ScriptError::LoadError(format!("Lua load error: {e}")))?;

        let table = match value {
            Value::Table(t) => t,
            other => {
                return Err(ScriptError::LoadError(format!(
                    "Lua script '{}' did not return a table (got {})",
                    script.id,
                    other.type_name(),
                )));
            }
        };

        self.module_cache
            .borrow_mut()
            .insert(script.id.clone(), table.clone());
        Ok(table)
    }

    fn get_function(
        &self,
        script: &Script,
        function: ScriptFunction,
    ) -> Result<Function, ScriptError> {
        let module = self.load_module(script)?;
        let func = module
            .get(function.fn_name())
            .map_err(|_| ScriptError::MissingFunction {
                function_name: function.fn_name().to_string(),
                script_id: script.id.clone(),
            })?;
        Ok(func)
    }

    fn runtime_error(e: mlua::Error) -> ScriptError {
        ScriptError::RuntimeError(format!("Lua error: {e}"))
    }

    pub fn evaluate_reaction_trigger(
        &self,
        script: &Script,
        engine_state: &EngineState,
        reactor: Entity,
        event: &Event,
    ) -> Result<bool, ScriptError> {
        let func = self.get_function(script, ScriptFunction::ReactionTrigger)?;
        let reactor = self
            .lua
            .create_userdata(ScriptEntity::from(reactor))
            .map_err(Self::runtime_error)?;
        let result: bool = self
            .lua
            .scope(|scope| {
                func.call::<bool>((
                    scope.create_userdata_ref(engine_state)?,
                    reactor,
                    scope.create_userdata_ref(event)?,
                ))
            })
            .map_err(Self::runtime_error)?;
        Ok(result)
    }

    pub fn evaluate_reaction_body(
        &self,
        script: &Script,
        engine_state: &mut EngineState,
        reaction: &ActionData,
        event: &mut Event,
    ) -> Result<(), ScriptError> {
        let func = self.get_function(script, ScriptFunction::ReactionBody)?;
        self.lua
            .scope(|scope| {
                func.call::<()>((
                    scope.create_userdata_ref_mut(engine_state)?,
                    scope.create_userdata_ref(reaction)?,
                    scope.create_userdata_ref_mut(event)?,
                ))
            })
            .map_err(Self::runtime_error)
    }

    pub fn evaluate_action_payload(
        &self,
        script: &Script,
        engine_state: &mut EngineState,
        action: &ActionData,
        target: Entity,
        resolution: &ActionConditionResolution,
    ) -> Result<(), ScriptError> {
        let func = self.get_function(script, ScriptFunction::ActionPayload)?;
        let target = self
            .lua
            .create_userdata(ScriptEntity::from(target))
            .map_err(Self::runtime_error)?;
        self.lua
            .scope(|scope| {
                func.call::<()>((
                    scope.create_userdata_ref_mut(engine_state)?,
                    scope.create_userdata_ref(action)?,
                    target,
                    scope.create_userdata_ref(resolution)?,
                ))
            })
            .map_err(Self::runtime_error)
    }

    pub fn evaluate_resource_cost_hook(
        &self,
        script: &Script,
        engine_state: &EngineState,
        entity: Entity,
        action_id: &ActionId,
        action_context: &ActionContext,
        resource_cost: &mut ResourceAmountMap,
    ) -> Result<(), ScriptError> {
        let func = self.get_function(script, ScriptFunction::ResourceCostHook)?;
        let action_view = ActionData::new(
            EntityIdentifier::from_world(&engine_state.world, entity),
            action_id.clone(),
            action_context.clone(),
            resource_cost.clone(),
            Vec::new(),
        );
        // For some reason the entity has to be passed in like this, otherwise the
        // unit tests fail
        let entity = self
            .lua
            .create_userdata(ScriptEntity::from(entity))
            .map_err(Self::runtime_error)?;
        self.lua
            .scope(|scope| {
                func.call::<()>((
                    scope.create_userdata_ref(engine_state)?,
                    entity,
                    scope.create_userdata_ref(&action_view)?,
                    scope.create_userdata_ref_mut(resource_cost)?,
                ))
            })
            .map_err(Self::runtime_error)
    }

    pub fn evaluate_action_hook(
        &self,
        script: &Script,
        engine_state: &mut EngineState,
        action: &ActionData,
    ) -> Result<(), ScriptError> {
        let func = self.get_function(script, ScriptFunction::ActionHook)?;
        self.lua
            .scope(|scope| {
                func.call::<()>((
                    scope.create_userdata_ref_mut(engine_state)?,
                    scope.create_userdata_ref(action)?,
                ))
            })
            .map_err(Self::runtime_error)
    }

    pub fn evaluate_action_result_hook(
        &self,
        script: &Script,
        engine_state: &mut EngineState,
        action: &ActionData,
        results: &ActionResult,
    ) -> Result<(), ScriptError> {
        let func = self.get_function(script, ScriptFunction::ActionResultHook)?;
        self.lua
            .scope(|scope| {
                func.call::<()>((
                    scope.create_userdata_ref_mut(engine_state)?,
                    scope.create_userdata_ref(action)?,
                    results.clone(),
                ))
            })
            .map_err(Self::runtime_error)
    }

    pub fn evaluate_armor_class_hook(
        &self,
        script: &Script,
        engine_state: &EngineState,
        entity: Entity,
        armor_class: &mut ArmorClass,
    ) -> Result<(), ScriptError> {
        let func = self.get_function(script, ScriptFunction::ArmorClassHook)?;
        let ent = self
            .lua
            .create_userdata(ScriptEntity::from(entity))
            .map_err(Self::runtime_error)?;
        self.lua
            .scope(|scope| {
                func.call::<()>((
                    scope.create_userdata_ref(engine_state)?,
                    ent,
                    scope.create_userdata_ref_mut(armor_class.modifiers_mut())?,
                ))
            })
            .map_err(Self::runtime_error)
    }

    pub fn evaluate_speed_hook(
        &self,
        script: &Script,
        engine_state: &EngineState,
        entity: Entity,
        speed: &mut Speed,
    ) -> Result<(), ScriptError> {
        let func = self.get_function(script, ScriptFunction::SpeedHook)?;
        let ent = self
            .lua
            .create_userdata(ScriptEntity::from(entity))
            .map_err(Self::runtime_error)?;
        self.lua
            .scope(|scope| {
                func.call::<()>((
                    scope.create_userdata_ref(engine_state)?,
                    ent,
                    scope.create_userdata_ref_mut(speed)?,
                ))
            })
            .map_err(Self::runtime_error)
    }

    pub fn evaluate_effect_lifetime_hook(
        &self,
        script: &Script,
        engine_state: &EngineState,
        applier: Entity,
        target: Entity,
        effect_id: &EffectId,
        lifetime: &mut EffectLifetime,
    ) -> Result<(), ScriptError> {
        let func = self.get_function(script, ScriptFunction::EffectLifetimeHook)?;
        let applier = self
            .lua
            .create_userdata(ScriptEntity::from(applier))
            .map_err(Self::runtime_error)?;
        let target = self
            .lua
            .create_userdata(ScriptEntity::from(target))
            .map_err(Self::runtime_error)?;
        self.lua
            .scope(|scope| {
                func.call::<()>((
                    scope.create_userdata_ref(engine_state)?,
                    applier,
                    target,
                    effect_id.to_string(),
                    scope.create_userdata_ref_mut(lifetime)?,
                ))
            })
            .map_err(Self::runtime_error)
    }

    pub fn evaluate_d20_ability_hook(
        &self,
        script: &Script,
        engine_state: &EngineState,
        entity: Entity,
        check: &D20Check,
    ) -> Result<Option<Ability>, ScriptError> {
        let func = self.get_function(script, ScriptFunction::D20AbilityHook)?;
        let ent = self
            .lua
            .create_userdata(ScriptEntity::from(entity))
            .map_err(Self::runtime_error)?;
        let result = self
            .lua
            .scope(|scope| {
                func.call::<Option<String>>((
                    scope.create_userdata_ref(engine_state)?,
                    ent,
                    scope.create_userdata_ref(check)?,
                ))
            })
            .map_err(Self::runtime_error)?;

        let ability = result
            .map(|s| {
                Ability::from_str(&s).map_err(|e| {
                    ScriptError::RuntimeError(format!(
                        "Lua script returned invalid ability name '{}': {e}",
                        s
                    ))
                })
            })
            .transpose()?;

        Ok(ability)
    }

    pub fn evaluate_d20_check_hook(
        &self,
        script: &Script,
        engine_state: &EngineState,
        entity: Entity,
        check: &mut D20Check,
    ) -> Result<(), ScriptError> {
        let func = self.get_function(script, ScriptFunction::D20CheckHook)?;
        let ent = self
            .lua
            .create_userdata(ScriptEntity::from(entity))
            .map_err(Self::runtime_error)?;
        self.lua
            .scope(|scope| {
                func.call::<()>((
                    scope.create_userdata_ref(engine_state)?,
                    ent,
                    scope.create_userdata_ref_mut(check)?,
                ))
            })
            .map_err(Self::runtime_error)
    }

    pub fn evaluate_d20_result_hook(
        &self,
        script: &Script,
        engine_state: &EngineState,
        entity: Entity,
        result: &mut D20CheckResult,
    ) -> Result<(), ScriptError> {
        let func = self.get_function(script, ScriptFunction::D20CheckResultHook)?;
        let ent = self
            .lua
            .create_userdata(ScriptEntity::from(entity))
            .map_err(Self::runtime_error)?;
        self.lua
            .scope(|scope| {
                func.call::<()>((
                    scope.create_userdata_ref(engine_state)?,
                    ent,
                    scope.create_userdata_ref_mut(result)?,
                ))
            })
            .map_err(Self::runtime_error)
    }

    pub fn evaluate_damage_roll_hook(
        &self,
        script: &Script,
        engine_state: &EngineState,
        entity: Entity,
        damage_roll: &mut DamageRoll,
        action: &ActionData,
        resolution: &ActionConditionResolution,
    ) -> Result<(), ScriptError> {
        let func = self.get_function(script, ScriptFunction::DamageRollHook)?;
        let ent = self
            .lua
            .create_userdata(ScriptEntity::from(entity))
            .map_err(Self::runtime_error)?;
        self.lua
            .scope(|scope| {
                func.call::<()>((
                    scope.create_userdata_ref(engine_state)?,
                    ent,
                    scope.create_userdata_ref_mut(damage_roll)?,
                    scope.create_userdata_ref(action)?,
                    scope.create_userdata_ref(resolution)?,
                ))
            })
            .map_err(Self::runtime_error)
    }

    pub fn evaluate_damage_roll_result_hook(
        &self,
        script: &Script,
        engine_state: &EngineState,
        entity: Entity,
        damage_roll_result: &mut DamageRollResult,
        action: &ActionData,
        resolution: &ActionConditionResolution,
    ) -> Result<(), ScriptError> {
        let func = self.get_function(script, ScriptFunction::DamageRollResultHook)?;
        let ent = self
            .lua
            .create_userdata(ScriptEntity::from(entity))
            .map_err(Self::runtime_error)?;
        self.lua
            .scope(|scope| {
                func.call::<()>((
                    scope.create_userdata_ref(engine_state)?,
                    ent,
                    scope.create_userdata_ref_mut(damage_roll_result)?,
                    scope.create_userdata_ref(action)?,
                    scope.create_userdata_ref(resolution)?,
                ))
            })
            .map_err(Self::runtime_error)
    }

    pub fn evaluate_pre_damage_mitigation_hook(
        &self,
        script: &Script,
        engine_state: &EngineState,
        entity: Entity,
        effect: &EffectInstance,
        damage_roll_result: &mut DamageRollResult,
        action: Option<&ActionData>,
        resolution: Option<&ActionConditionResolution>,
    ) -> Result<(), ScriptError> {
        let func = self.get_function(script, ScriptFunction::PreDamageMitigationHook)?;
        let ent = self
            .lua
            .create_userdata(ScriptEntity::from(entity))
            .map_err(Self::runtime_error)?;
        let ef = self
            .lua
            .create_userdata(effect.clone())
            .map_err(Self::runtime_error)?;
        self.lua
            .scope(|scope| {
                func.call::<()>((
                    scope.create_userdata_ref(engine_state)?,
                    ent,
                    ef,
                    scope.create_userdata_ref_mut(damage_roll_result)?,
                    action.map(|a| scope.create_userdata_ref(a)).transpose()?,
                    resolution
                        .map(|r| scope.create_userdata_ref(r))
                        .transpose()?,
                ))
            })
            .map_err(Self::runtime_error)
    }

    pub fn evaluate_post_damage_mitigation_hook(
        &self,
        script: &Script,
        engine_state: &EngineState,
        entity: Entity,
        damage_mitigation_result: &mut DamageMitigationResult,
        action: Option<&ActionData>,
        resolution: Option<&ActionConditionResolution>,
    ) -> Result<(), ScriptError> {
        let func = self.get_function(script, ScriptFunction::PostDamageMitigationHook)?;
        let ent = self
            .lua
            .create_userdata(ScriptEntity::from(entity))
            .map_err(Self::runtime_error)?;
        self.lua
            .scope(|scope| {
                func.call::<()>((
                    scope.create_userdata_ref(engine_state)?,
                    ent,
                    scope.create_userdata_ref_mut(damage_mitigation_result)?,
                    action.map(|a| scope.create_userdata_ref(a)).transpose()?,
                    resolution
                        .map(|r| scope.create_userdata_ref(r))
                        .transpose()?,
                ))
            })
            .map_err(Self::runtime_error)
    }

    pub fn evaluate_death_hook(
        &self,
        script: &Script,
        engine_state: &mut EngineState,
        victim: Entity,
        killer: Option<Entity>,
        applier: Option<Entity>,
    ) -> Result<(), ScriptError> {
        let func = self.get_function(script, ScriptFunction::DeathHook)?;
        let victim = self
            .lua
            .create_userdata(ScriptEntity::from(victim))
            .map_err(Self::runtime_error)?;
        self.lua
            .scope(|scope| {
                func.call::<()>((
                    scope.create_userdata_ref_mut(engine_state)?,
                    victim,
                    killer.map(ScriptEntity::from),
                    applier.map(ScriptEntity::from),
                ))
            })
            .map_err(Self::runtime_error)
    }

    pub fn evaluate_pre_death_hook(
        &self,
        script: &Script,
        engine_state: &mut EngineState,
        victim: Entity,
        killer: Option<Entity>,
        applier: Option<Entity>,
    ) -> Result<(), ScriptError> {
        let func = self.get_function(script, ScriptFunction::PreDeathHook)?;
        let victim = self
            .lua
            .create_userdata(ScriptEntity::from(victim))
            .map_err(Self::runtime_error)?;
        self.lua
            .scope(|scope| {
                func.call::<()>((
                    scope.create_userdata_ref_mut(engine_state)?,
                    victim,
                    killer.map(ScriptEntity::from),
                    applier.map(ScriptEntity::from),
                ))
            })
            .map_err(Self::runtime_error)
    }

    pub fn evaluate_rest_hook(
        &self,
        script: &Script,
        engine_state: &mut EngineState,
        entity: Entity,
        kind: &RestKind,
    ) -> Result<(), ScriptError> {
        let func = self.get_function(script, ScriptFunction::RestHook)?;
        let ent = self
            .lua
            .create_userdata(ScriptEntity::from(entity))
            .map_err(Self::runtime_error)?;
        self.lua
            .scope(|scope| {
                func.call::<()>((
                    scope.create_userdata_ref_mut(engine_state)?,
                    ent,
                    kind.as_str(),
                ))
            })
            .map_err(Self::runtime_error)
    }

    pub fn evaluate_turn_start_hook(
        &self,
        script: &Script,
        engine_state: &mut EngineState,
        entity: Entity,
    ) -> Result<(), ScriptError> {
        let func = self.get_function(script, ScriptFunction::TurnStartHook)?;
        let ent = self
            .lua
            .create_userdata(ScriptEntity::from(entity))
            .map_err(Self::runtime_error)?;
        self.lua
            .scope(|scope| {
                let gs = scope.create_userdata_ref_mut(engine_state)?;
                func.call::<()>((gs, ent))
            })
            .map_err(Self::runtime_error)
    }

    pub fn evaluate_event_filter(
        &self,
        script: &Script,
        event: &Event,
        applier: Entity,
        target: Entity,
    ) -> Result<bool, ScriptError> {
        let func = self.get_function(script, ScriptFunction::EventFilter)?;
        let applier = self
            .lua
            .create_userdata(ScriptEntity::from(applier))
            .map_err(Self::runtime_error)?;
        let target = self
            .lua
            .create_userdata(ScriptEntity::from(target))
            .map_err(Self::runtime_error)?;
        let result: bool = self
            .lua
            .scope(|scope| func.call::<bool>((scope.create_userdata_ref(event)?, applier, target)))
            .map_err(Self::runtime_error)?;
        Ok(result)
    }

    pub fn evaluate_action_usability(
        &self,
        script: &Script,
        engine_state: &EngineState,
        entity: Entity,
        action_id: &ActionId,
        context: &ActionContext,
    ) -> Result<Option<String>, ScriptError> {
        let func = self.get_function(script, ScriptFunction::ActionUsability)?;
        let ent = self
            .lua
            .create_userdata(ScriptEntity::from(entity))
            .map_err(Self::runtime_error)?;
        let result = self
            .lua
            .scope(|scope| {
                func.call::<Value>((
                    scope.create_userdata_ref(engine_state)?,
                    ent,
                    action_id.to_string(),
                    scope.create_userdata_ref(context)?,
                ))
            })
            .map_err(Self::runtime_error)?;

        Self::usability_reason(result, "Action usability")
    }

    pub fn evaluate_action_usability_hook(
        &self,
        script: &Script,
        engine_state: &EngineState,
        entity: Entity,
        action_id: &ActionId,
        context: &ActionContext,
    ) -> Result<Option<String>, ScriptError> {
        let func = self.get_function(script, ScriptFunction::ActionUsabilityHook)?;
        let ent = self
            .lua
            .create_userdata(ScriptEntity::from(entity))
            .map_err(Self::runtime_error)?;
        let result = self
            .lua
            .scope(|scope| {
                func.call::<Value>((
                    scope.create_userdata_ref(engine_state)?,
                    ent,
                    action_id.to_string(),
                    scope.create_userdata_ref(context)?,
                ))
            })
            .map_err(Self::runtime_error)?;

        Self::usability_reason(result, "Action usability hook")
    }

    pub fn evaluate_target_usability(
        &self,
        script: &Script,
        engine_state: &EngineState,
        entity: Entity,
        target: Entity,
        action_id: &ActionId,
        context: &ActionContext,
    ) -> Result<Option<String>, ScriptError> {
        let func = self.get_function(script, ScriptFunction::TargetUsability)?;
        let ent = self
            .lua
            .create_userdata(ScriptEntity::from(entity))
            .map_err(Self::runtime_error)?;
        let target = self
            .lua
            .create_userdata(ScriptEntity::from(target))
            .map_err(Self::runtime_error)?;
        let result = self
            .lua
            .scope(|scope| {
                func.call::<Value>((
                    scope.create_userdata_ref(engine_state)?,
                    ent,
                    target,
                    action_id.to_string(),
                    scope.create_userdata_ref(context)?,
                ))
            })
            .map_err(Self::runtime_error)?;

        Self::usability_reason(result, "Target usability")
    }

    /// Usability scripts return either nil (usable) or a string explaining why not.
    fn usability_reason(result: Value, kind: &str) -> Result<Option<String>, ScriptError> {
        match result {
            Value::Nil => Ok(None),
            Value::String(s) => Ok(Some(
                s.to_str()
                    .map_err(|e| {
                        ScriptError::RuntimeError(format!("Lua string conversion error: {e}"))
                    })?
                    .to_string(),
            )),
            other => Err(ScriptError::RuntimeError(format!(
                "{} script returned unexpected value: {}",
                kind,
                other.type_name()
            ))),
        }
    }

    pub fn evaluate_attacked_hook(
        &self,
        script: &Script,
        engine_state: &EngineState,
        effect: &EffectInstance,
        victim: Entity,
        attacker: Entity,
        check: &mut D20Check,
    ) -> Result<(), ScriptError> {
        let func = self.get_function(script, ScriptFunction::AttackedHook)?;
        let effect = self
            .lua
            .create_userdata(effect.clone())
            .map_err(Self::runtime_error)?;
        let victim = self
            .lua
            .create_userdata(ScriptEntity::from(victim))
            .map_err(Self::runtime_error)?;
        let attacker = self
            .lua
            .create_userdata(ScriptEntity::from(attacker))
            .map_err(Self::runtime_error)?;
        self.lua
            .scope(|scope| {
                func.call::<()>((
                    scope.create_userdata_ref(engine_state)?,
                    effect,
                    victim,
                    attacker,
                    scope.create_userdata_ref_mut(check)?,
                ))
            })
            .map_err(Self::runtime_error)
    }
}
