---@type ActionHookFn
local function action_hook(engine_state, action)
    if string.find(action.action_id, "nat20_core::action.hex") then
        if engine_state:has_effect(action.actor, "nat20_core::effect.spell.hex.reapply") then
            engine_state:remove_effect(action.actor, "nat20_core::effect.spell.hex.reapply")
        end
    end
end

return {
    action_hook = action_hook,
}
