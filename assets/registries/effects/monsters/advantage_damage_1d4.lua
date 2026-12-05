---@type DamageRollResultHookFn
local function damage_roll_result_hook(engine_state, entity, damage_roll_result, action, resolution)
    if resolution and action.action_context.is_weapon_attack then
        local attack_roll = resolution:as_attack_roll()
        if attack_roll and attack_roll:roll_mode() == "advantage" then
            damage_roll_result:add_damage(
                "1d4",
                damage_roll_result.components[1].damage_type,
                "nat20_core::effect.monster.advantage_damage_1d4"
            )
        end
    end
end

return {
    damage_roll_result_hook = damage_roll_result_hook
}
