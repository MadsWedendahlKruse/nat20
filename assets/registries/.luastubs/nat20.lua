---@meta
-- Type stubs for the nat20-rs Lua scripting API.
-- This file is consumed by lua-language-server (sumneko Lua extension) to
-- provide autocomplete, hover, and diagnostics for scripts under
-- assets/registries/. It is never executed at runtime — keep declarations in
-- sync with the UserData impls in core/src/scripts/lua/lua_types.rs.

---@class ScriptEntity
---@field id integer

------------------------------------------------------------
-- Damage
------------------------------------------------------------

---@class DamageComponent
---@field damage_type string
---@field damage ModifierMap
local DamageComponent = {}

---@class DamageRoll
---@field components DamageComponent[]
local DamageRoll = {}

---@param dice string         -- e.g. "1d6"
---@param damage_type string  -- e.g. "necrotic", "fire"
---@param source string       -- e.g. "nat20_core::effect.spell.hex.strength"
function DamageRoll:add_damage(dice, damage_type, source) end

---@class DamageComponentResult
---@field damage_type string
---@field result ModifierResult
local DamageComponentResult = {}

---@class DamageRollResult
---@field components DamageComponentResult[]
local DamageRollResult = {}
---@param min integer
function DamageRollResult:clamp_damage_dice_min(min) end

---@param dice string         -- e.g. "1d6"
---@param damage_type string  -- e.g. "necrotic", "fire"
---@param source string       -- e.g. "nat20_core::effect.spell.hex.strength"
function DamageRollResult:add_damage(dice, damage_type, source) end

---@class DamageMitigationResult
---@field total integer
local DamageMitigationResult = {}
---@param source string
function DamageMitigationResult:add_immunity(source) end

---@class DamageResult
local DamageResult = {}
---@return DamageRollResult?
function DamageResult:damage_roll() end

---@return DamageMitigationResult?
function DamageResult:damage_taken() end

---@return integer
function DamageResult:damage_roll_total() end

---@return integer
function DamageResult:damage_taken_total() end

------------------------------------------------------------
-- Effects
------------------------------------------------------------

---@class EffectInstance
---@field effect_id string
---@field source string
local EffectInstance = {}

---Who applied the effect, or nil if they've left the world
---@param engine_state EngineState
---@return ScriptEntity?
function EffectInstance:applier(engine_state) end

------------------------------------------------------------
-- Action context / views
------------------------------------------------------------

---@class ActionContext
local ActionContext = {}
---@return boolean
function ActionContext:is_attack_action() end

---@return boolean
function ActionContext:is_weapon_attack() end

---@return boolean
function ActionContext:is_unarmed_attack() end

---@return boolean
function ActionContext:is_melee_attack() end

---@return boolean
function ActionContext:is_ranged_attack() end

---@class ActionData
---@field action_id string
---@field actor ScriptEntity
---@field action_context ActionContext
---@field targets ScriptEntity[] entity targets (points are left out)
---@field conditions ActionCondition[]
local ActionData = {}
---@param resource_id string
---@return boolean
function ActionData:costs_resource(resource_id) end

---@class ResourceAmountMap
local ResourceAmountMap = {}
---@param resource_id string
---@return boolean
function ResourceAmountMap:costs_resource(resource_id) end

---@param from string
---@param to string
---@param new_amount string|integer
function ResourceAmountMap:replace_resource(from, to, new_amount) end

---@class ActionCondition
local ActionCondition = {}
---@return boolean
function ActionCondition:is_unconditional() end

---@return boolean
function ActionCondition:is_attack_roll() end

---@return boolean
function ActionCondition:is_saving_throw() end

---@class ActionConditionResolution
local ActionConditionResolution = {}
---@return boolean
function ActionConditionResolution:is_unconditional() end

---@return boolean
function ActionConditionResolution:is_attack_roll() end

---@return boolean
function ActionConditionResolution:is_saving_throw() end

---@return boolean
function ActionConditionResolution:is_success() end

---@return boolean
function ActionConditionResolution:is_crit() end

---@return D20CheckResult
function ActionConditionResolution:as_attack_roll() end

---@class ActionResult
---@field target ScriptEntity
local ActionResult = {}
---@return DamageResult[]
function ActionResult:damage() end

---@return ActionConditionResolution
function ActionResult:resolution() end

---@param effect_id string
---@return boolean
function ActionResult:has_applied_effect(effect_id) end

---@class TargetInstance
local TargetInstance = {}
---@return ScriptEntity?
function TargetInstance:entity() end

------------------------------------------------------------
-- D20
------------------------------------------------------------

---@class D20CheckKind
local D20CheckKind = {}
---@return string?
function D20CheckKind:saving_throw() end

---@return string?
function D20CheckKind:skill() end

---@return string?
function D20CheckKind:attack_roll() end

---@class D20Check
---@field kind D20CheckKind
---@field ability string?
---@field modifiers ModifierMap
---@field action_id string?
local D20Check = {}
---@param advantage string -- advantage/disadvantage
---@param source string
function D20Check:add_advantage(advantage, source) end

---@param source string
function D20Check:remove_advantage(source) end

---@param source string
---@return string? -- advantage/disadvantage
function D20Check:get_advantage(source) end

---@return string -- normal/advantage/disadvantage
function D20Check:roll_mode() end

--- Give up any Advantage on this roll. The entries stay in the breakdown, but stop
--- counting towards the roll mode
---@param source string
function D20Check:forgo_advantage(source) end

---@param modifier string
---@param source string
function D20Check:add_modifier(modifier, source) end

---@param source string
function D20Check:remove_modifier(source) end

---@param new_modifier string
---@param source string
function D20Check:replace_modifier(new_modifier, source) end

---@class D20CheckResult
---@field kind D20CheckKind
---@field total integer
---@field modifiers ModifierResult
---@field action_id string?
local D20CheckResult = {}

---@param dc D20CheckDC
---@return boolean
function D20CheckResult:is_success(dc) end

---@param modifier string
---@param source string
function D20CheckResult:add_modifier(modifier, source) end

---@param advantage string -- advantage/disadvantage
---@param source string
function D20CheckResult:add_advantage(advantage, source) end

---@param bonus string
---@param source string
---@param force_use_new boolean
function D20CheckResult:reroll_bonus(bonus, source, force_use_new) end

---@return string -- normal/advantage/disadvantage
function D20CheckResult:roll_mode() end

---@class D20CheckDC
---@field kind D20CheckKind
---@field target ScriptEntity?
local D20CheckDC = {}

--- Errors if the check is not an attack roll.
---@param engine_state EngineState
---@param target ScriptEntity
function D20CheckDC:set_attack_target(engine_state, target) end

------------------------------------------------------------
-- Events
------------------------------------------------------------

---@class Event
local Event = {}
---@return ScriptEntity?, D20CheckResult?, D20CheckDC?
function Event:as_d20_check_performed() end

---@param callback fun(result: D20CheckResult, dc: D20CheckDC)
function Event:with_d20_check(callback) end

---@return ActionData?
function Event:as_action_requested() end

---@return ActionResult?, ScriptEntity?, string?
function Event:as_action_result() end

---Returns the entity that is moving out of reach, and the entity whose reach this
---relates to
---@return ScriptEntity?, ScriptEntity?
function Event:as_moving_out_of_reach() end

---Returns entity, item id, armor type (e.g. "Heavy", nil for non-armor) and
---whether the item was equipped or unequipped
---@return ScriptEntity?, string?, string?, boolean?
function Event:as_equipment_changed() end

---Returns the entity that picked the item up, and the item id
---@return ScriptEntity?, string?
function Event:as_item_picked_up() end

------------------------------------------------------------
-- Modifiers
------------------------------------------------------------

---@class ModifierMap
local ModifierMap = {}
---@param source string
---@param value string
function ModifierMap:add_modifier(source, value) end

---@param source string
---@return string?
function ModifierMap:get_modifier(source) end

---@class FlatModifierMap
---@field total integer
local FlatModifierMap = {}
---@param source string
---@param value integer
function FlatModifierMap:add_modifier(source, value) end

---@class Speed
local Speed = {}
---@param source string
---@param value string either a length expression ("10 feet") or a multiplier ("x2"), the same grammar as the `speed` effect modifier in JSON.
function Speed:add_modifier(source, value) end

---@class ModifierResult
---@field total integer
local ModifierResult = {}
---@param source string
---@return string?
function ModifierResult:get_modifier(source) end

------------------------------------------------------------
-- EngineState
-- Functions for interacting with the world and entities
------------------------------------------------------------

---@class EngineState
local EngineState = {}

---@param entity ScriptEntity
---@param class_id string
---@return integer
function EngineState:class_level(entity, class_id) end

---@param entity ScriptEntity
---@param resource_id string
---@param amount string|integer
---@return boolean
function EngineState:can_afford_resource(entity, resource_id, amount) end

---@param entity ScriptEntity
---@param resource_id string
---@param amount string|integer
---@param source string
function EngineState:add_resource(entity, resource_id, amount, source) end

--- Note that the callback runs immediately and inline, before this function returns.
---@param entity ScriptEntity
---@param saving_throw string  -- "constitution" | "dexterity" | "death" | ...
---@param dc table<string, string|integer>  -- source to expression, e.g. { ["wisdom"] = "8 + wisdom.modifier" } (evaluated for `entity`)
---@param callback fun(engine_state: EngineState, success: boolean, result: D20CheckResult)
function EngineState:saving_throw(entity, saving_throw, dc, callback) end

---@param entity ScriptEntity
---@param key string
---@return boolean|integer|number|string|nil
function EngineState:scratchpad_get(entity, key) end

---@param entity ScriptEntity
---@param key string
---@param value boolean|integer|number|string
function EngineState:scratchpad_set(entity, key, value) end

---@param entity ScriptEntity
---@param key string
function EngineState:scratchpad_clear(entity, key) end

---@param entity ScriptEntity
---@return integer
function EngineState:hp_current(entity) end

---@param entity ScriptEntity
---@return integer
function EngineState:hp_max(entity) end

---@param entity ScriptEntity
---@param ability_name string  -- "strength" | "dexterity" | ...
---@return FlatModifierMap
function EngineState:ability_modifier(entity, ability_name) end

--- Whether performing the action is casting a spell
---@param action_id string
---@return boolean
function EngineState:is_spell(action_id) end

---@param entity ScriptEntity
---@return string  -- "None" | "Clothing" | "Light" | "Medium" | "Heavy"
function EngineState:armor_type(entity) end

---@param entity ScriptEntity
---@param weapon_kind string  -- "Melee" | "Ranged"
---@return boolean
function EngineState:wielding_with_both_hands(entity, weapon_kind) end

--- Apply Attack Roll hooks, but without making the actual roll
---@param entity ScriptEntity
---@param target ScriptEntity
---@param context ActionContext
---@param action_id string?
---@return D20Check
function EngineState:preview_attack_roll(entity, target, context, action_id) end

---@param applier ScriptEntity
---@param target ScriptEntity
---@param effect_id string
---@param source string       -- e.g. "nat20_core::action.hex"
---@param context ActionContext?
function EngineState:apply_effect(applier, target, effect_id, source, context) end

---@param applier ScriptEntity
---@param target ScriptEntity
---@param effect_id string
---@param turns integer
---@param source string       -- e.g. "nat20_core::action.hex"
---@param context ActionContext?
---@param resolution ActionConditionResolution?
function EngineState:apply_effect_for_turns(
    applier, target, effect_id, turns, source, context, resolution
)
end

--- @param target ScriptEntity
--- @param effect_id string
--- @return boolean
function EngineState:has_effect(target, effect_id) end

---@param target ScriptEntity
---@param effect_id string
function EngineState:remove_effect(target, effect_id) end

--- Teleports the two creatures to each other's positions.
--- Not movement, so it provokes no Opportunity Attacks.
---@param a ScriptEntity
---@param b ScriptEntity
function EngineState:swap_positions(a, b) end

--- Moves a world item into the entity's inventory.
---@param entity ScriptEntity
---@param world_item ScriptEntity
---@return string? item_id nil if `world_item` isn't (or is no longer) an item in the world
function EngineState:pick_up(entity, world_item) end

---@param entity ScriptEntity
---@param effect_id string
---@return TimeDuration?
function EngineState:effect_remaining_duration(entity, effect_id) end

---@param entity ScriptEntity
---@param effect_id string
---@param turns integer
function EngineState:extend_effect_duration(entity, effect_id, turns) end

---@param target ScriptEntity
---@param amount table<string, string|integer>  -- source to expression, e.g. { ["wisdom"] = "wisdom.modifier" } (evaluated for `target`)
function EngineState:heal(target, amount) end

------------------------------------------------------------
-- Misc
------------------------------------------------------------

---@class TimeDuration
---@field seconds number
---@field turns integer
local TimeDuration = {}

---@class Lifetime
---@field duration TimeDuration
---@field permanent boolean
local Lifetime = {}
---@param duration string e.g. "5 turns" or "10 minutes"
function Lifetime:set_duration(duration) end

------------------------------------------------------------
-- Hook function signatures. Annotate script-side functions with
-- ---@type <HookName>Fn
-- to get parameter type inference and nil checks.
------------------------------------------------------------

---@alias ActionHookFn fun(engine_state: EngineState, action: ActionData)
---@alias ActionPayloadFn fun(engine_state: EngineState, action: ActionData, target: ScriptEntity, resolution: ActionConditionResolution)
---@alias ActionResultHookFn fun(engine_state: EngineState, action: ActionData, result: ActionResult)
---@alias ActionUsabilityFn fun(engine_state: EngineState, entity: ScriptEntity, action_id: string, context: ActionContext): string?
---@alias ActionUsabilityHookFn fun(engine_state: EngineState, entity: ScriptEntity, action_id: string, context: ActionContext): string?
---@alias ArmorClassHookFn fun(engine_state: EngineState, entity: ScriptEntity, armor_class: FlatModifierMap)
---@alias AttackedHookFn fun(engine_state: EngineState, effect: EffectInstance, victim: ScriptEntity, attacker: ScriptEntity, check: D20Check)
---@alias D20AbilityHookFn fun(engine_state: EngineState, entity: ScriptEntity, d20_check: D20Check): string|nil
---@alias D20CheckHookFn fun(engine_state: EngineState, entity: ScriptEntity, d20_check: D20Check)
---@alias D20CheckResultHookFn fun(engine_state: EngineState, entity: ScriptEntity, result: D20CheckResult)
---@alias DamageRollHookFn fun(engine_state: EngineState, entity: ScriptEntity, damage_roll: DamageRoll, action: ActionData, resolution: ActionConditionResolution)
---@alias DamageRollResultHookFn fun(engine_state: EngineState, entity: ScriptEntity, damage_roll: DamageRollResult, action: ActionData, resolution: ActionConditionResolution)
---@alias DeathHookFn fun(engine_state: EngineState, victim: ScriptEntity, killer: ScriptEntity?, applier: ScriptEntity?)
---@alias EffectLifetimeHookFn fun(engine_state: EngineState, applier: ScriptEntity, target: ScriptEntity, effect_id: string, lifetime: Lifetime)
---@alias EventFilterFn fun(event: Event, applier: ScriptEntity, target: ScriptEntity): boolean
---@alias PostDamageMitigationHookFn fun(engine_state: EngineState, entity: ScriptEntity, damage_taken: DamageMitigationResult, action: ActionData?, resolution: ActionConditionResolution?)
---@alias PreDamageMitigationHookFn fun(engine_state: EngineState, victim: ScriptEntity, effect: EffectInstance, damage_roll: DamageRollResult, action: ActionData?, resolution: ActionConditionResolution?)
---@alias PreDeathHookFn fun(engine_state: EngineState, victim: ScriptEntity, killer: ScriptEntity?, applier: ScriptEntity?)
---@alias ReactionBodyFn fun(engine_state: EngineState, reaction: ActionData, event: Event)
---@alias ReactionTriggerFn fun(engine_state: EngineState, reactor: ScriptEntity, event: Event): boolean
---@alias ResourceCostHookFn fun(engine_state: EngineState, entity: ScriptEntity, action: ActionData, cost: ResourceAmountMap)
---@alias RestHookFn fun(engine_state: EngineState, entity: ScriptEntity, kind: "short"|"long")
---@alias SpeedHookFn fun(engine_state: EngineState, entity: ScriptEntity, speed: Speed)
---@alias TargetUsabilityFn fun(engine_state: EngineState, entity: ScriptEntity, target: ScriptEntity, action_id: string, context: ActionContext): string?
---@alias TurnStartHookFn fun(engine_state: EngineState, entity: ScriptEntity)
