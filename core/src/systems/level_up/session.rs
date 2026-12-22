use core::panic;
use std::{collections::HashMap, str::FromStr};

use hecs::{Entity, World};
use strum::IntoEnumIterator;
use tracing::error;
use uuid::Uuid;

use crate::{
    components::{
        ability::{Ability, AbilityScore, AbilityScoreMap},
        id::ClassId,
        items::money::MonetaryValue,
        level::CharacterLevels,
        level_up::{ChoiceItem, LevelUpDecision, LevelUpPrompt},
        modifier::{FlatModifiable, KeyedFlatModifiable, ModifierSource},
        proficiency::{Proficiency, ProficiencyLevel},
        resource::ResourceMap,
        skill::SkillSet,
        spells::spellbook::Spellbook,
    },
    engine::engine_state::EngineState,
    systems::{
        self,
        class::{ClassLevelUpError, SetSubclassError},
    },
};

#[derive(Debug, Clone)]
pub enum LevelUpPromptError {
    InvalidDecision {
        prompt: LevelUpPrompt,
        decision: LevelUpDecision,
        message: Option<String>,
    },
    PrompDecisionMismatch {
        prompt: LevelUpPrompt,
        decision: LevelUpDecision,
    },
    MissingChoiceForDecision {
        decision: LevelUpDecision,
    },
    ClassLevelUpError(ClassLevelUpError),
    SetSubclassError(SetSubclassError),
}

pub struct LevelUpSession {
    character: Entity,
    pending_prompts: Vec<LevelUpPrompt>,
    decisions: Vec<LevelUpDecision>,
}

impl LevelUpSession {
    pub fn new(world: &World, character: Entity) -> Self {
        let mut pending_prompts = Vec::new();

        let levels = systems::helpers::get_component::<CharacterLevels>(world, character);
        if levels.total_level() == 0 {
            [LevelUpPrompt::species(), LevelUpPrompt::background()]
                .iter()
                .for_each(|prompt| {
                    pending_prompts.push(prompt.clone());
                });
        }

        // Prompt for class selection every level up
        pending_prompts.push(LevelUpPrompt::class());

        LevelUpSession {
            character,
            pending_prompts,
            decisions: Vec::new(),
        }
    }

    pub fn pending_prompts(&self) -> &Vec<LevelUpPrompt> {
        &self.pending_prompts
    }

    pub fn decisions(&self) -> &Vec<LevelUpDecision> {
        &self.decisions
    }

    pub fn is_complete(&self) -> bool {
        self.pending_prompts.is_empty()
    }

    /// Resolves the first pending prompt `decision` matches
    pub fn advance(
        &mut self,
        engine_state: &mut EngineState,
        decision: &LevelUpDecision,
    ) -> Result<(), LevelUpPromptError> {
        let Some(prompt) = self
            .pending_prompts
            .iter()
            .find(|prompt| decision.matches(prompt))
            .cloned()
        else {
            return Err(LevelUpPromptError::MissingChoiceForDecision {
                decision: decision.clone(),
            });
        };
        self.advance_prompt(engine_state, &prompt, decision)
    }

    /// Resolves exactly `prompt`, for a decision that was made for it rather than
    /// for whichever prompt of its kind happens to be pending
    pub fn advance_prompt(
        &mut self,
        engine_state: &mut EngineState,
        prompt: &LevelUpPrompt,
        decision: &LevelUpDecision,
    ) -> Result<(), LevelUpPromptError> {
        if !self.pending_prompts.contains(prompt) {
            return Err(LevelUpPromptError::MissingChoiceForDecision {
                decision: decision.clone(),
            });
        }

        let new_prompts = resolve_level_up_prompt(
            engine_state,
            self.character,
            prompt.clone(),
            decision.clone(),
        )?;

        // Not just for the class, since later decisions can change the Constitution
        systems::health::update_hit_points(&mut engine_state.world, self.character);

        self.pending_prompts.retain(|pending| pending != prompt);
        self.decisions.push(decision.clone());
        self.pending_prompts.extend(new_prompts);
        self.pending_prompts.sort_by_key(|p| p.priority());

        Ok(())
    }

    pub fn chosen_class(&self) -> Option<ClassId> {
        self.decisions.iter().find_map(|d| match d {
            LevelUpDecision::Choice { selected, .. } => {
                selected.iter().find_map(|item| match item {
                    ChoiceItem::Class(class_id) => Some(class_id.clone()),
                    _ => None,
                })
            }
            _ => None,
        })
    }
}

fn resolve_level_up_prompt(
    engine_state: &mut EngineState,
    entity: Entity,
    prompt: LevelUpPrompt,
    decision: LevelUpDecision,
) -> Result<Vec<LevelUpPrompt>, LevelUpPromptError> {
    let mut prompts = Vec::new();

    match (&prompt, &decision) {
        (LevelUpPrompt::Choice(spec), LevelUpDecision::Choice { id, selected }) => {
            if &spec.id != id {
                return Err(LevelUpPromptError::PrompDecisionMismatch { prompt, decision });
            }

            if selected.len() as u8 != spec.picks {
                return Err(LevelUpPromptError::InvalidDecision {
                    prompt: prompt.clone(),
                    decision: decision.clone(),
                    message: Some(format!(
                        "Invalid number of choices selected: expected {}, got {}",
                        spec.picks,
                        selected.len()
                    )),
                });
            }

            let mut seen = HashMap::new();
            for item in selected {
                if !spec.options.contains(item) {
                    return Err(LevelUpPromptError::InvalidDecision {
                        prompt,
                        decision: decision.clone(),
                        message: Some(format!(
                            "Choice item {:?} does not exist in the options",
                            item
                        )),
                    });
                }
                let count = seen.entry(item).or_insert(0);
                *count += 1;
                if !spec.allow_duplicates && *count > 1 {
                    return Err(LevelUpPromptError::InvalidDecision {
                        prompt,
                        decision: decision.clone(),
                        message: Some(format!(
                            "Duplicate choice item {:?} selected but duplicates are not allowed",
                            item
                        )),
                    });
                }
            }

            for item in selected {
                match item {
                    ChoiceItem::Effect(effect_id) => {
                        systems::effects::add_permanent_effect(
                            engine_state,
                            entity,
                            effect_id.clone(),
                            // TODO: Determine proper source
                            &ModifierSource::Base,
                            None,
                        );
                    }
                    ChoiceItem::Feat(feat_id) => {
                        let result = systems::feats::add_feat(engine_state, entity, feat_id);
                        if let Ok(new_prompts) = result {
                            prompts.extend(new_prompts);
                        } else {
                            return Err(LevelUpPromptError::InvalidDecision {
                                prompt,
                                decision,
                                message: None,
                            });
                        }
                    }
                    ChoiceItem::Action(action_id) => {
                        systems::actions::add_action(&mut engine_state.world, entity, action_id);
                    }
                    ChoiceItem::Background(background_id) => {
                        prompts.extend(systems::backgrounds::set_background(
                            engine_state,
                            entity,
                            background_id,
                        ));
                    }
                    ChoiceItem::Class(class_id) => {
                        // Special prompt when creating a new character
                        if systems::helpers::get_component::<CharacterLevels>(
                            &engine_state.world,
                            entity,
                        )
                        .total_level()
                            == 0
                        {
                            prompts.push(LevelUpPrompt::ability_scores());
                        }

                        prompts.extend(
                            systems::class::increment_class_level(engine_state, entity, class_id)
                                .map_err(LevelUpPromptError::ClassLevelUpError)?,
                        );
                    }
                    ChoiceItem::Subclass(subclass_id) => {
                        systems::class::set_subclass(engine_state, entity, subclass_id)
                            .map_err(LevelUpPromptError::SetSubclassError)?;
                    }
                    ChoiceItem::Species(species_id) => {
                        prompts.extend(systems::species::set_species(
                            engine_state,
                            entity,
                            species_id,
                        ));
                    }
                    ChoiceItem::Subspecies(subspecies_id) => {
                        systems::species::set_subspecies(engine_state, entity, subspecies_id);
                    }
                    ChoiceItem::Equipment { items, money } => {
                        for (count, item_id) in items {
                            // TODO: Not the most elegant solution
                            for _ in 0..*count {
                                let loadout =
                                    systems::loadout::loadout_mut(&mut engine_state.world, entity);

                                if loadout.can_equip(item_id) {
                                    match systems::loadout::equip(engine_state, entity, item_id) {
                                        Ok(unequipped) => {
                                            for item in unequipped {
                                                systems::inventory::add_item(
                                                    &mut engine_state.world,
                                                    entity,
                                                    item,
                                                );
                                            }
                                            continue;
                                        }
                                        _ => {}
                                    }
                                }

                                // Failed to equip the item, so we add it back to the inventory
                                systems::inventory::add_item(
                                    &mut engine_state.world,
                                    entity,
                                    item_id.clone(),
                                );
                            }
                        }
                        if !money.is_empty() {
                            let money = MonetaryValue::from_str(money).unwrap();
                            systems::inventory::add_money(&mut engine_state.world, entity, money);
                        }
                    }
                    ChoiceItem::Spell(spell_id, source) => {
                        if let Ok((spellbook, resources)) =
                            engine_state
                                .world
                                .query_one_mut::<(&mut Spellbook, &ResourceMap)>(entity)
                        {
                            match spellbook.add_spell(spell_id, source, resources) {
                                Ok(_) => {}
                                Err(e) => {
                                    let error_message = format!(
                                        "Failed to add spell {} to spellbook: {:?}",
                                        spell_id, e
                                    );
                                    error!("{}", error_message);
                                    return Err(LevelUpPromptError::InvalidDecision {
                                        prompt,
                                        decision: decision.clone(),
                                        message: Some(error_message),
                                    });
                                }
                            }
                        } else {
                            panic!(
                                "Failed to get spellbook and resources for entity {:?}",
                                entity
                            );
                        }
                    }
                }
            }
        }

        (
            LevelUpPrompt::SkillProficiency {
                skills,
                choices,
                source,
            },
            LevelUpDecision::SkillProficiency(selected_skills),
        ) => {
            if selected_skills.len() != *choices as usize {
                return Err(LevelUpPromptError::InvalidDecision {
                    prompt,
                    decision,
                    message: None,
                });
            }

            for skill in selected_skills {
                if !skills.contains(skill) {
                    return Err(LevelUpPromptError::InvalidDecision {
                        prompt,
                        decision,
                        message: None,
                    });
                }
                // TODO: Expertise handling
                systems::helpers::get_component_mut::<SkillSet>(&mut engine_state.world, entity)
                    .set_proficiency(
                        skill,
                        Proficiency::new(ProficiencyLevel::Proficient, source.clone()),
                    );
            }
        }

        (
            LevelUpPrompt::AbilityScores {
                costs: score_point_cost,
                budget: num_points,
            },
            LevelUpDecision::AbilityScores(distribution),
        ) => {
            if distribution.scores.len() != Ability::iter().count() {
                return Err(LevelUpPromptError::InvalidDecision {
                    prompt,
                    decision: decision.clone(),
                    message: Some(format!(
                        "Expected {} ability scores, got {}",
                        Ability::iter().count(),
                        distribution.scores.len()
                    )),
                });
            }

            if let Some(mismatched_score) = distribution
                .scores
                .values()
                .find(|&score| !score_point_cost.contains_key(&score))
                .map(|score| *score)
            {
                return Err(LevelUpPromptError::InvalidDecision {
                    prompt,
                    decision,
                    message: Some(format!(
                        "Invalid ability score in distribution: {}",
                        mismatched_score
                    )),
                });
            }

            let total_cost = distribution
                .scores
                .values()
                .map(|score| {
                    *score_point_cost
                        .get(score)
                        .expect("Just checked that the score is valid")
                })
                .sum::<u8>();
            if total_cost != *num_points {
                let num_points = *num_points;
                return Err(LevelUpPromptError::InvalidDecision {
                    prompt,
                    decision,
                    message: Some(format!(
                        "Total cost of ability scores ({}) does not match expected points ({})",
                        total_cost, num_points
                    )),
                });
            }

            let ability_score_set = systems::helpers::get_component_mut::<AbilityScoreMap>(
                &mut engine_state.world,
                entity,
            );
            for (ability, score) in &distribution.scores {
                let mut final_score = *score as i32;
                if *ability == distribution.plus_2_bonus {
                    final_score += 2;
                } else if *ability == distribution.plus_1_bonus {
                    final_score += 1;
                }
                ability_score_set.set(*ability, AbilityScore::new(*ability, final_score));
            }
        }

        (
            LevelUpPrompt::AbilityScoreImprovement {
                feat,
                budget,
                abilities,
                max_score,
            },
            LevelUpDecision::AbilityScoreImprovement(decision_points),
        ) => {
            if decision_points.values().sum::<u8>() != *budget {
                return Err(LevelUpPromptError::InvalidDecision {
                    prompt: prompt.clone(),
                    decision: decision.clone(),
                    message: Some(format!(
                        "Total points allocated ({}) does not match budget ({})",
                        decision_points.values().sum::<u8>(),
                        budget
                    )),
                });
            }

            let ability_score_set = systems::helpers::get_component_mut::<AbilityScoreMap>(
                &mut engine_state.world,
                entity,
            );

            for (ability, bonus) in decision_points {
                if !abilities.contains(ability) {
                    let ability = *ability;
                    return Err(LevelUpPromptError::InvalidDecision {
                        prompt,
                        decision,
                        message: Some(format!(
                            "Ability {} is not allowed for this improvement",
                            ability
                        )),
                    });
                }
                let current_score = ability_score_set.get(ability).total() as u8;
                let total_score = current_score + *bonus;
                if total_score > *max_score {
                    return Err(LevelUpPromptError::InvalidDecision {
                        prompt: prompt.clone(),
                        decision: decision.clone(),
                        message: Some(format!(
                            "Ability score ({}) for {} would exceed the maximum of {}",
                            total_score, ability, max_score
                        )),
                    });
                }

                // TODO: Not sure what the best way to apply the points is
                ability_score_set.add_modifier(
                    ability,
                    // Since some feats are repeatable, we can't use the same source
                    // every time, so we'll have to make it unique
                    ModifierSource::FeatRepeatable(feat.clone(), Uuid::new_v4()),
                    *bonus as i32,
                );
            }
        }

        (
            LevelUpPrompt::ReplaceSpells {
                spells,
                source,
                replacements: num_replacements,
            },
            LevelUpDecision::ReplaceSpells {
                spells: spell_replacements,
            },
        ) => {
            if spell_replacements.len() > *num_replacements as usize {
                return Err(LevelUpPromptError::InvalidDecision {
                    prompt: prompt.clone(),
                    decision: decision.clone(),
                    message: Some(format!(
                        "Expected {} spell replacements, but got {}",
                        num_replacements,
                        spell_replacements.len()
                    )),
                });
            }

            for (old_spell, new_spell) in spell_replacements {
                if !spells.contains(old_spell) {
                    return Err(LevelUpPromptError::InvalidDecision {
                        prompt: prompt.clone(),
                        decision: decision.clone(),
                        message: Some(format!(
                            "Unexpected spell to replace: {}. Expected one of: {:#?}",
                            old_spell, spells
                        )),
                    });
                }

                if !spells.contains(new_spell) {
                    return Err(LevelUpPromptError::InvalidDecision {
                        prompt: prompt.clone(),
                        decision: decision.clone(),
                        message: Some(format!(
                            "Unexpected spell to add: {}. Expected one of: {:#?}",
                            old_spell, spells
                        )),
                    });
                }

                if let Ok((spellbook, resources)) = engine_state
                    .world
                    .query_one_mut::<(&mut Spellbook, &ResourceMap)>(entity)
                {
                    match spellbook.remove_spell(old_spell, source) {
                        Ok(_) => {}
                        Err(e) => {
                            return Err(LevelUpPromptError::InvalidDecision {
                                prompt: prompt.clone(),
                                decision: decision.clone(),
                                message: Some(format!(
                                    "Failed to remove spell {}: {:?}",
                                    old_spell, e
                                )),
                            });
                        }
                    }
                    match spellbook.add_spell(new_spell, source, resources) {
                        Ok(_) => {}
                        Err(e) => {
                            return Err(LevelUpPromptError::InvalidDecision {
                                prompt: prompt.clone(),
                                decision: decision.clone(),
                                message: Some(format!(
                                    "Failed to add spell {}: {:?}",
                                    new_spell, e
                                )),
                            });
                        }
                    }
                } else {
                    panic!(
                        "Failed to get spellbook and resources for entity {:?}",
                        entity
                    );
                }
            }
        }

        _ => {
            // If the prompt and decision are called the same, and we made it here,
            // it's probably just because it hasn't been implemented yet
            if decision.matches(&prompt) {
                todo!(
                    "Implement prompt: {:?} with decision: {:?}",
                    prompt,
                    decision
                );
            }

            return Err(LevelUpPromptError::PrompDecisionMismatch { prompt, decision });
        }
    }

    Ok(prompts)
}

#[derive(Debug, Clone)]
pub enum ApplyLevelUpError {
    InvalidDecision {
        level: u8,
        error: LevelUpPromptError,
    },
    Incomplete {
        level: u8,
        pending_prompts: Vec<LevelUpPrompt>,
    },
}

/// Replays `decisions` level by level. On an error the character is left with
/// whatever levels were applied before it, so try decisions that can't be trusted on
/// an `EngineState::sandbox_with` first.
pub fn apply_level_up_decision(
    engine_state: &mut EngineState,
    entity: Entity,
    levels: u8,
    decisions: &Vec<LevelUpDecision>,
) -> Result<(), ApplyLevelUpError> {
    let mut decisions = decisions.clone();

    for level in 1..=levels {
        let mut level_up_session = LevelUpSession::new(&engine_state.world, entity);

        // Some of the responses are identical, e.g. selecting the same class
        // multiple times. Using retain would therefore remove all of them,
        // so we need to track the indices of the used responses.
        let mut used_indices = Vec::new();
        for (i, decision) in decisions.iter().enumerate() {
            match level_up_session.advance(engine_state, decision) {
                Ok(_) | Err(LevelUpPromptError::MissingChoiceForDecision { .. }) => {
                    // This is expected to happen since the responses cover all
                    // levels, but the session only advances one level at a time.
                    used_indices.push(i);
                    if level_up_session.is_complete() {
                        break;
                    }
                }
                Err(error) => return Err(ApplyLevelUpError::InvalidDecision { level, error }),
            }
        }

        // Remove the used responses from the list
        for index in used_indices.iter().rev() {
            decisions.remove(*index);
        }

        if !level_up_session.is_complete() {
            return Err(ApplyLevelUpError::Incomplete {
                level,
                pending_prompts: level_up_session.pending_prompts().clone(),
            });
        }
    }

    Ok(())
}
