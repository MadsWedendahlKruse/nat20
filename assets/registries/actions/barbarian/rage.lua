local rage_damage_table = {
    [1] = "2",
    [2] = "2",
    [3] = "2",
    [4] = "2",
    [5] = "2",
    [6] = "2",
    [7] = "2",
    [8] = "2",
    [9] = "3",
    [10] = "3",
    [11] = "3",
    [12] = "3",
    [13] = "3",
    [14] = "3",
    [15] = "3",
    [16] = "4",
    [17] = "4",
    [18] = "4",
    [19] = "4",
    [20] = "4"
}

---@param engine_state EngineState
---@param entity ScriptEntity
---@return string
local function rage_damage(engine_state, entity)
    local barbarian_level = engine_state:class_level(entity, "nat20_core::class.barbarian");
    return rage_damage_table[barbarian_level] or "4"
end

--- Can Rage be used
---@type ActionUsabilityFn
local function action_usability(engine_state, entity, context)
    if engine_state:armor_type(entity) == "Heavy" then
        return "Rage cannot be used while wearing Heavy armor"
    end

    if engine_state:has_effect(entity, "nat20_core::effect.condition.incapacitated") then
        return "Rage cannot be used while Incapacitated"
    end

    if engine_state:has_effect(entity, "nat20_core::effect.barbarian.rage") then
        return "Rage is already active"
    end

    return nil
end

--- Can an action be used while Rage is active
---@type ActionUsabilityHookFn
local function action_usability_hook(engine_state, entity, action_id, context)
    if engine_state:is_spell(action_id) then
        return "Cannot cast spells while Raging"
    end
end

---@type DamageRollHookFn
local function damage_roll_hook(engine_state, entity, damage_roll, action, resolution)
    if not resolution:is_attack_roll() then
        return
    end

    for _, component in ipairs(damage_roll.components) do
        local strength_modifier = component.damage:get_modifier("strength")
        if strength_modifier then
            damage_roll:add_damage(
                rage_damage(engine_state, entity),
                component.damage_type,
                "nat20_core::effect.barbarian.rage"
            )
        end
    end
end

---@type EventFilterFn
local function event_filter(event, applier, target)
    -- Rage ends early if you equip Heavy armor
    local entity, item, armor_type, equipped = event:as_equipment_changed()
    if entity and armor_type and equipped then
        return entity == target and equipped and armor_type == "Heavy"
    end

    -- or have the Incapacitated condition
    local result = event:as_action_result()
    if result and result.target == target then
        return result:has_applied_effect("nat20_core::effect.condition.incapacitated")
    end

    return false
end

---@type ActionHookFn
local function action_hook(engine_state, action)
    --- Cannot extend further than next turn
    local effect_remaining_duration = engine_state:effect_remaining_duration(action.actor,
        "nat20_core::effect.barbarian.rage")
    if effect_remaining_duration and effect_remaining_duration.turns > 1 then
        return
    end

    for _, condition in ipairs(action.conditions) do
        if condition:is_attack_roll() or condition:is_saving_throw() then
            engine_state:extend_effect_duration(action.actor, "nat20_core::effect.barbarian.rage", 1)
            return
        end
    end
end

---@type D20CheckHookFn
local function d20_check_hook(engine_state, entity, check)
    -- Since Primal Knowledge lets you use Strength for skill checks that don't
    -- normally use Strength, we can't just give advantage to the regular Strength
    -- checks, but we have to check if the skill check uses Strength instead.
    if not check.kind:skill() then
        return
    end

    local ability = check.ability;
    if ability and ability == "strength" then
        check:add_advantage("advantage", "nat20_core::effect.barbarian.rage")
    end
end

return {
    action_usability = action_usability,
    action_usability_hook = action_usability_hook,
    damage_roll_hook = damage_roll_hook,
    event_filter = event_filter,
    action_hook = action_hook,
    d20_check_hook = d20_check_hook
}
