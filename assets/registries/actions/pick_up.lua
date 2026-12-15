---@type ActionPayloadFn
local function action_payload(engine_state, action, target, resolution)
    -- Someone else may have picked it up in the meantime, which is fine
    engine_state:pick_up(action.actor, target)
end

return {
    action_payload = action_payload,
}
