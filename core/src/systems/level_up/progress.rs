use std::collections::{HashMap, HashSet};

use hecs::{Entity, World};
use strum::IntoEnumIterator;

use crate::{
    components::{
        ability::{Ability, AbilityScoreDistribution, AbilityScoreMap},
        id::SpellId,
        level::CharacterLevels,
        level_up::{ChoiceItem, LevelUpDecision, LevelUpPrompt},
        modifier::FlatModifiable,
        proficiency::Proficiency,
        resource::ResourceMap,
        skill::{Skill, SkillSet},
        spells::spellbook::Spellbook,
    },
    registry::registry::ClassesRegistry,
    systems,
};

/// A decision being made for a `LevelUpPrompt`. Only changed through
/// `DecisionEdit`s, which enforce the prompt's rules.
#[derive(Debug, Clone, PartialEq)]
pub enum DecisionProgress {
    Choice(Vec<ChoiceItem>),
    SkillProficiency {
        selected: HashSet<Skill>,
        /// Proficiencies the character already has, which can't be picked again
        existing: HashMap<Skill, Proficiency>,
    },
    AbilityScores {
        scores: HashMap<Ability, u8>,
        plus_2_bonus: Option<Ability>,
        plus_1_bonus: Option<Ability>,
    },
    AbilityScoreImprovement {
        base_scores: HashMap<Ability, u8>,
        points: HashMap<Ability, u8>,
    },
    ReplaceSpells {
        /// The spells that can be replaced
        learned: Vec<SpellId>,
        /// The spells that can replace them
        learnable: Vec<SpellId>,
        // Old spell, new spell
        replacements: Vec<(SpellId, SpellId)>,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DecisionEdit {
    ToggleChoice(ChoiceItem),
    /// A point-buy score, or Ability Score Improvement points
    IncreaseAbility(Ability),
    DecreaseAbility(Ability),
    TogglePlusTwo(Ability),
    TogglePlusOne(Ability),
    ToggleSkill(Skill),
    /// `None` keeps the old spell
    ReplaceSpell {
        old: SpellId,
        new: Option<SpellId>,
    },
    /// Nothing selected, or every point-buy score at its lowest
    Clear,
    /// Back to the defaults the prompt started with, e.g. the class's
    /// recommended ability scores
    Reset,
}

#[derive(Debug, Clone, PartialEq)]
pub struct PromptProgress {
    prompt: LevelUpPrompt,
    progress: DecisionProgress,
    initial: DecisionProgress,
}

impl PromptProgress {
    pub fn new(prompt: LevelUpPrompt, world: &World, entity: Entity) -> Self {
        let progress = default_progress(&prompt, world, entity);
        Self {
            prompt,
            initial: progress.clone(),
            progress,
        }
    }

    /// The same decision, but with everything it's based on (the skills they already
    /// have, the spells they can replace...) taken from the character as it is now
    pub fn refreshed(self, world: &World, entity: Entity) -> Self {
        let initial = default_progress(&self.prompt, world, entity);
        let progress = match (self.progress, initial.clone()) {
            (
                DecisionProgress::SkillProficiency { selected, .. },
                DecisionProgress::SkillProficiency { existing, .. },
            ) => DecisionProgress::SkillProficiency { selected, existing },

            (
                DecisionProgress::AbilityScoreImprovement { points, .. },
                DecisionProgress::AbilityScoreImprovement { base_scores, .. },
            ) => DecisionProgress::AbilityScoreImprovement {
                base_scores,
                points,
            },

            (
                DecisionProgress::ReplaceSpells { replacements, .. },
                DecisionProgress::ReplaceSpells {
                    learned, learnable, ..
                },
            ) => DecisionProgress::ReplaceSpells {
                learned,
                learnable,
                replacements,
            },

            (progress, _) => progress,
        };
        Self {
            prompt: self.prompt,
            progress,
            initial,
        }
    }

    pub fn prompt(&self) -> &LevelUpPrompt {
        &self.prompt
    }

    pub fn progress(&self) -> &DecisionProgress {
        &self.progress
    }

    pub fn is_untouched(&self) -> bool {
        self.progress == self.initial
    }

    /// The finished decision, or `None` while the prompt still needs input
    pub fn decision(&self) -> Option<LevelUpDecision> {
        match (&self.prompt, &self.progress) {
            (LevelUpPrompt::Choice(spec), DecisionProgress::Choice(selected)) => {
                (selected.len() == spec.picks as usize).then(|| LevelUpDecision::Choice {
                    id: spec.id.clone(),
                    selected: selected.clone(),
                })
            }

            (
                LevelUpPrompt::SkillProficiency { choices, .. },
                DecisionProgress::SkillProficiency { selected, .. },
            ) => (selected.len() == *choices as usize && !selected.is_empty())
                .then(|| LevelUpDecision::SkillProficiency(selected.clone())),

            (
                LevelUpPrompt::AbilityScores { .. },
                DecisionProgress::AbilityScores {
                    scores,
                    plus_2_bonus: Some(plus_2_bonus),
                    plus_1_bonus: Some(plus_1_bonus),
                },
            ) => (scores.len() == Ability::iter().count() && self.remaining_points() == Some(0))
                .then(|| {
                    LevelUpDecision::AbilityScores(AbilityScoreDistribution {
                        scores: scores.clone(),
                        plus_2_bonus: *plus_2_bonus,
                        plus_1_bonus: *plus_1_bonus,
                    })
                }),

            (
                LevelUpPrompt::AbilityScoreImprovement { .. },
                DecisionProgress::AbilityScoreImprovement { points, .. },
            ) => (self.remaining_points() == Some(0) && !points.is_empty())
                .then(|| LevelUpDecision::AbilityScoreImprovement(points.clone())),

            (
                LevelUpPrompt::ReplaceSpells { .. },
                DecisionProgress::ReplaceSpells { replacements, .. },
                // Always finished, since replacing spells is optional
            ) => Some(LevelUpDecision::ReplaceSpells {
                spells: replacements.clone(),
            }),

            _ => None,
        }
    }

    /// Points left to spend in a point buy or an Ability Score Improvement
    pub fn remaining_points(&self) -> Option<u8> {
        match (&self.prompt, &self.progress) {
            (
                LevelUpPrompt::AbilityScores { costs, budget },
                DecisionProgress::AbilityScores { scores, .. },
            ) => {
                let spent: u8 = scores.values().filter_map(|score| costs.get(score)).sum();
                Some(budget.saturating_sub(spent))
            }
            (
                LevelUpPrompt::AbilityScoreImprovement { budget, .. },
                DecisionProgress::AbilityScoreImprovement { points, .. },
            ) => Some(budget.saturating_sub(points.values().sum())),
            _ => None,
        }
    }

    /// The score `ability` ends up with, bonuses and improvements included
    pub fn ability_score(&self, ability: Ability) -> Option<u8> {
        match &self.progress {
            DecisionProgress::AbilityScores {
                scores,
                plus_2_bonus,
                plus_1_bonus,
            } => {
                let bonus = if *plus_2_bonus == Some(ability) {
                    2
                } else if *plus_1_bonus == Some(ability) {
                    1
                } else {
                    0
                };
                scores.get(&ability).map(|score| score + bonus)
            }
            DecisionProgress::AbilityScoreImprovement {
                base_scores,
                points,
            } => base_scores
                .get(&ability)
                .map(|base| base + points.get(&ability).copied().unwrap_or(0)),
            _ => None,
        }
    }

    pub fn can_apply(&self, edit: &DecisionEdit) -> bool {
        self.clone().apply(edit)
    }

    /// Returns whether the edit changed anything; edits the prompt's rules
    /// don't allow are ignored
    pub fn apply(&mut self, edit: &DecisionEdit) -> bool {
        let before = self.progress.clone();
        self.apply_unchecked(edit);
        self.progress != before
    }

    fn apply_unchecked(&mut self, edit: &DecisionEdit) {
        if *edit == DecisionEdit::Reset {
            self.progress = self.initial.clone();
            return;
        }

        let remaining_points = self.remaining_points().unwrap_or(0);

        match (&self.prompt, &mut self.progress, edit) {
            (LevelUpPrompt::Choice(spec), DecisionProgress::Choice(selected), edit) => match edit {
                DecisionEdit::ToggleChoice(item) if spec.options.contains(item) => {
                    if spec.picks == 1 {
                        *selected = vec![item.clone()];
                    } else if selected.contains(item) {
                        selected.retain(|selected| selected != item);
                    } else if selected.len() < spec.picks as usize {
                        selected.push(item.clone());
                    }
                }
                DecisionEdit::Clear => selected.clear(),
                _ => {}
            },

            (
                LevelUpPrompt::SkillProficiency {
                    skills, choices, ..
                },
                DecisionProgress::SkillProficiency { selected, existing },
                edit,
            ) => match edit {
                DecisionEdit::ToggleSkill(skill)
                    if skills.contains(skill) && !existing.contains_key(skill) =>
                {
                    if !selected.remove(skill) && selected.len() < *choices as usize {
                        selected.insert(*skill);
                    }
                }
                DecisionEdit::Clear => selected.clear(),
                _ => {}
            },

            (
                LevelUpPrompt::AbilityScores { costs, .. },
                DecisionProgress::AbilityScores {
                    scores,
                    plus_2_bonus,
                    plus_1_bonus,
                },
                edit,
            ) => match edit {
                DecisionEdit::IncreaseAbility(ability) => {
                    if let Some(score) = scores.get_mut(ability)
                        && let Some(current) = costs.get(score)
                        && let Some(next) = costs.get(&(*score + 1))
                        && next - current <= remaining_points
                    {
                        *score += 1;
                    }
                }
                DecisionEdit::DecreaseAbility(ability) => {
                    if let Some(score) = scores.get_mut(ability)
                        && score
                            .checked_sub(1)
                            .is_some_and(|lower| costs.contains_key(&lower))
                    {
                        *score -= 1;
                    }
                }
                DecisionEdit::TogglePlusTwo(ability) => {
                    toggle_bonus(plus_2_bonus, plus_1_bonus, *ability)
                }
                DecisionEdit::TogglePlusOne(ability) => {
                    toggle_bonus(plus_1_bonus, plus_2_bonus, *ability)
                }
                DecisionEdit::Clear => {
                    *scores = lowest_point_buy(costs);
                    *plus_2_bonus = None;
                    *plus_1_bonus = None;
                }
                _ => {}
            },

            (
                LevelUpPrompt::AbilityScoreImprovement {
                    abilities,
                    max_score,
                    ..
                },
                DecisionProgress::AbilityScoreImprovement {
                    base_scores,
                    points,
                },
                edit,
            ) => match edit {
                DecisionEdit::IncreaseAbility(ability) => {
                    let total = base_scores.get(ability).copied().unwrap_or(0)
                        + points.get(ability).copied().unwrap_or(0);
                    if abilities.contains(ability) && total < *max_score && remaining_points > 0 {
                        *points.entry(*ability).or_insert(0) += 1;
                    }
                }
                DecisionEdit::DecreaseAbility(ability) => {
                    if let Some(added) = points.get_mut(ability) {
                        *added -= 1;
                        if *added == 0 {
                            points.remove(ability);
                        }
                    }
                }
                DecisionEdit::Clear => points.clear(),
                _ => {}
            },

            (
                LevelUpPrompt::ReplaceSpells {
                    cantrips: max_cantrips,
                    spells: max_spells,
                    ..
                },
                DecisionProgress::ReplaceSpells {
                    learned,
                    learnable,
                    replacements,
                },
                edit,
            ) => match edit {
                DecisionEdit::ReplaceSpell { old, new: None } => {
                    replacements.retain(|(replaced, _)| replaced != old)
                }
                DecisionEdit::ReplaceSpell {
                    old,
                    new: Some(new),
                } if learned.contains(old)
                    && learnable.contains(new)
                    && systems::spells::can_replace_spell(old, new)
                    && replacements.iter().all(|(_, taken)| taken != new) =>
                {
                    let is_cantrip = systems::spells::is_cantrip(old);
                    let max_replacements = if is_cantrip { max_cantrips } else { max_spells };
                    let replaced = replacements
                        .iter()
                        .filter(|(replaced, _)| systems::spells::is_cantrip(replaced) == is_cantrip)
                        .count();

                    if let Some((_, current)) = replacements
                        .iter_mut()
                        .find(|(replaced, _)| replaced == old)
                    {
                        *current = new.clone();
                    } else if replaced < *max_replacements as usize {
                        replacements.push((old.clone(), new.clone()));
                    }
                }
                DecisionEdit::Clear => replacements.clear(),
                _ => {}
            },

            _ => {}
        }
    }
}

/// Toggles `bonus` on `ability`, taking it off `other` since an ability can't
/// get both
fn toggle_bonus(bonus: &mut Option<Ability>, other: &mut Option<Ability>, ability: Ability) {
    if *bonus == Some(ability) {
        *bonus = None;
    } else {
        *bonus = Some(ability);
        if *other == Some(ability) {
            *other = None;
        }
    }
}

fn lowest_point_buy(costs: &HashMap<u8, u8>) -> HashMap<Ability, u8> {
    let lowest = costs.keys().min().copied().unwrap_or(0);
    Ability::iter().map(|ability| (ability, lowest)).collect()
}

fn default_progress(prompt: &LevelUpPrompt, world: &World, entity: Entity) -> DecisionProgress {
    let latest_class = systems::helpers::get_component::<CharacterLevels>(world, entity)
        .latest_class()
        .cloned();

    match prompt {
        LevelUpPrompt::Choice(spec) => {
            // Levelling up an existing character most likely means another
            // level in the class they took last
            let selected = latest_class
                .map(ChoiceItem::Class)
                .filter(|class| spec.options.contains(class))
                .into_iter()
                .collect();
            DecisionProgress::Choice(selected)
        }

        LevelUpPrompt::SkillProficiency { .. } => {
            let skill_set = systems::helpers::get_component::<SkillSet>(world, entity);
            let existing = Skill::iter()
                .filter_map(|skill| {
                    let proficiency = skill_set.get(&skill).proficiency().cloned()?;
                    Some((skill, proficiency))
                })
                .collect();
            DecisionProgress::SkillProficiency {
                selected: HashSet::new(),
                existing,
            }
        }

        LevelUpPrompt::AbilityScores { costs, .. } => {
            match latest_class.as_ref().and_then(ClassesRegistry::get) {
                Some(class) => DecisionProgress::AbilityScores {
                    scores: class.default_abilities.scores.clone(),
                    plus_2_bonus: Some(class.default_abilities.plus_2_bonus),
                    plus_1_bonus: Some(class.default_abilities.plus_1_bonus),
                },
                None => DecisionProgress::AbilityScores {
                    scores: lowest_point_buy(costs),
                    plus_2_bonus: None,
                    plus_1_bonus: None,
                },
            }
        }

        LevelUpPrompt::AbilityScoreImprovement { .. } => {
            let base_scores = systems::helpers::get_component::<AbilityScoreMap>(world, entity)
                .scores
                .iter()
                .map(|(ability, score)| (*ability, score.total() as u8))
                .collect();
            DecisionProgress::AbilityScoreImprovement {
                base_scores,
                points: HashMap::new(),
            }
        }

        LevelUpPrompt::ReplaceSpells { class, .. } => {
            let spellbook = systems::helpers::get_component::<Spellbook>(world, entity);
            let resources = systems::helpers::get_component::<ResourceMap>(world, entity);
            let (learned, learnable) =
                systems::spells::spell_replacements(&spellbook, &resources, class)
                    .unwrap_or_default();
            DecisionProgress::ReplaceSpells {
                learned,
                learnable,
                replacements: Vec::new(),
            }
        }
    }
}
