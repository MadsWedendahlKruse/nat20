---@type PreDamageMitigationHookFn
local function pre_damage_mitigation_hook(engine_state, victim, effect, damage_roll_result, action, resolution)
    local applier = effect:applier(engine_state)
    if resolution and resolution:is_attack_roll() and action and applier then
        local actor = action.actor
        if actor == applier then
            damage_roll_result:add_damage("1d6", "necrotic", "nat20_core::effect.spell.hex")
        end
    end
end

---@type DeathHookFn
local function death_hook(engine_state, victim, killer, applier)
    if applier and not engine_state:has_effect(applier, "nat20_core::effect.spell.hex_reapply") then
        engine_state:apply_effect_for_turns(
            applier,
            applier,
            "nat20_core::effect.spell.hex_reapply",
            600, -- TODO: Not realy sure about the duration here? 1 hour for now
            "nat20_core::effect.hex",
            nil,
            nil
        )
    end
end

return {
    pre_damage_mitigation_hook = pre_damage_mitigation_hook,
    death_hook = death_hook,
}
