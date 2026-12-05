---@type ReactionTriggerFn
local function reaction_trigger(engine_state, reactor, event)
    local actor, d20_result, d20_dc = event:as_d20_check_performed()
    if actor and d20_result and d20_dc and d20_result.kind:attack_roll() then
        return d20_dc.target == reactor and actor ~= reactor
    end

    return false
end

---@type ReactionBodyFn
local function reaction_body(engine_state, reaction, event)
    local ally = reaction.targets[1]
    engine_state:swap_positions(reaction.actor, ally)
    event:with_d20_check(function(result, dc)
        dc:set_attack_target(engine_state, ally)
    end)
end

return {
    reaction_trigger = reaction_trigger,
    reaction_body = reaction_body,
}
