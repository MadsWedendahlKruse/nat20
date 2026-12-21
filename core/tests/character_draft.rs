extern crate nat20_core;

mod tests {
    use nat20_core::{
        components::{
            ability::{Ability, AbilityScoreMap},
            id::{ClassId, Name, SpeciesId, SubspeciesId},
            level::CharacterLevels,
            level_up::{ChoiceItem, LevelUpDecision, LevelUpPrompt},
            modifier::{FlatModifiable, ModifierSource},
            skill::{Skill, SkillSet},
        },
        entities::common::EntityTemplate,
        registry::registry::ClassesRegistry,
        systems::{
            self,
            level_up::{
                draft::CharacterDraft,
                progress::{DecisionEdit, DecisionProgress, PromptProgress},
            },
        },
        test_utils::fixtures,
    };
    use strum::IntoEnumIterator;

    fn fighter() -> ClassId {
        ClassId::new("nat20_core", "class.fighter")
    }

    fn wizard() -> ClassId {
        ClassId::new("nat20_core", "class.wizard")
    }

    fn draft() -> CharacterDraft {
        CharacterDraft::new_character(fixtures::engine::engine_state(), Name::new("Draft"))
    }

    fn find(draft: &CharacterDraft, predicate: impl Fn(&PromptProgress) -> bool) -> Option<usize> {
        draft.prompts().iter().position(predicate)
    }

    fn edit_where(
        draft: &mut CharacterDraft,
        predicate: impl Fn(&PromptProgress) -> bool,
        edit: DecisionEdit,
    ) {
        let index = find(draft, predicate).expect("No prompt matches");
        assert!(draft.edit(index, edit), "Edit changed nothing");
    }

    fn choose_class(draft: &mut CharacterDraft, class: ClassId) {
        edit_where(
            draft,
            |prompt| prompt.prompt() == &LevelUpPrompt::class(),
            DecisionEdit::ToggleChoice(ChoiceItem::Class(class)),
        );
    }

    fn is_skill_prompt(prompt: &PromptProgress) -> bool {
        matches!(prompt.prompt(), LevelUpPrompt::SkillProficiency { .. })
    }

    fn is_ability_scores(prompt: &PromptProgress) -> bool {
        matches!(prompt.prompt(), LevelUpPrompt::AbilityScores { .. })
    }

    /// Makes any valid choice for every open prompt until the level is complete.
    /// Some options are offered but rejected once replayed (a Fighting Style the
    /// background already granted), so each edit is only tried once.
    fn complete_level(draft: &mut CharacterDraft) {
        let mut tried: Vec<(LevelUpPrompt, DecisionEdit)> = Vec::new();
        while !draft.is_level_complete() {
            let (index, edit) = draft
                .prompts()
                .iter()
                .enumerate()
                .filter(|(_, prompt)| prompt.decision().is_none())
                .find_map(|(index, prompt)| {
                    let edits: Vec<DecisionEdit> = match (prompt.prompt(), prompt.progress()) {
                        (LevelUpPrompt::Choice(spec), DecisionProgress::Choice(selected)) => spec
                            .options
                            .iter()
                            .filter(|option| !selected.contains(option))
                            .cloned()
                            .map(DecisionEdit::ToggleChoice)
                            .collect(),

                        (
                            LevelUpPrompt::SkillProficiency { skills, .. },
                            DecisionProgress::SkillProficiency { selected, .. },
                        ) => skills
                            .difference(selected)
                            .copied()
                            .map(DecisionEdit::ToggleSkill)
                            .collect(),

                        (LevelUpPrompt::AbilityScoreImprovement { .. }, _) => {
                            Ability::iter().map(DecisionEdit::IncreaseAbility).collect()
                        }

                        (prompt, _) => panic!("Can't complete {:?}", prompt),
                    };

                    let edit = edits.into_iter().find(|edit| {
                        prompt.can_apply(edit)
                            && !tried.contains(&(prompt.prompt().clone(), edit.clone()))
                    })?;

                    Some((index, edit))
                })
                .unwrap_or_else(|| {
                    panic!(
                        "Level is incomplete but no prompt can be advanced: {:#?}",
                        draft.prompts()
                    )
                });

            tried.push((draft.prompts()[index].prompt().clone(), edit.clone()));
            draft.edit(index, edit);
        }
    }

    #[test]
    fn new_character_starts_with_species_background_and_class() {
        let draft = draft();

        let prompts: Vec<_> = draft.prompts().iter().map(PromptProgress::prompt).collect();
        assert_eq!(
            prompts,
            vec![
                &LevelUpPrompt::species(),
                &LevelUpPrompt::background(),
                &LevelUpPrompt::class()
            ]
        );
        assert!(!draft.is_level_complete());
        assert!(draft.template().is_none());
    }

    #[test]
    fn class_choice_recommends_its_ability_scores() {
        let mut draft = draft();
        assert!(find(&draft, is_ability_scores).is_none());

        choose_class(&mut draft, fighter());

        let ability_scores = &draft.prompts()[find(&draft, is_ability_scores).unwrap()];
        assert_eq!(
            ability_scores.decision(),
            Some(LevelUpDecision::AbilityScores(
                ClassesRegistry::get(&fighter())
                    .unwrap()
                    .default_abilities
                    .clone()
            ))
        );
        assert!(find(&draft, is_skill_prompt).is_some());
    }

    #[test]
    fn changing_class_drops_what_the_old_class_offered() {
        let mut draft = draft();
        choose_class(&mut draft, fighter());

        let skill = |draft: &CharacterDraft| match draft.prompts()
            [find(draft, is_skill_prompt).unwrap()]
        .prompt()
        {
            LevelUpPrompt::SkillProficiency { skills, .. } => *skills.iter().next().unwrap(),
            _ => unreachable!(),
        };
        let fighter_skill = skill(&draft);
        edit_where(
            &mut draft,
            is_skill_prompt,
            DecisionEdit::ToggleSkill(fighter_skill),
        );
        let fighter_prompts: Vec<_> = draft
            .prompts()
            .iter()
            .map(|prompt| prompt.prompt().clone())
            .collect();

        choose_class(&mut draft, wizard());

        for prompt in draft.prompts() {
            if let DecisionProgress::SkillProficiency { selected, .. } = prompt.progress() {
                assert!(
                    selected.is_empty(),
                    "Kept the fighter's skills: {selected:?}"
                );
            }
        }
        let fighting_style = fighter_prompts
            .iter()
            .find(|prompt| matches!(prompt, LevelUpPrompt::Choice(spec) if spec.id == "choice.fighting_style"))
            .expect("Fighters choose a fighting style");
        assert!(
            draft
                .prompts()
                .iter()
                .all(|prompt| prompt.prompt() != fighting_style)
        );
    }

    #[test]
    fn changing_class_keeps_decisions_it_didnt_affect() {
        let mut draft = draft();
        choose_class(&mut draft, fighter());

        let species = SpeciesId::new("nat20_core", "species.dragonborn");
        let subspecies = SubspeciesId::new("nat20_core", "subspecies.dragonborn.white");
        edit_where(
            &mut draft,
            |prompt| prompt.prompt() == &LevelUpPrompt::species(),
            DecisionEdit::ToggleChoice(ChoiceItem::Species(species.clone())),
        );
        // Chosen after the class, which used to drop it when the class changed
        edit_where(
            &mut draft,
            |prompt| prompt.prompt() == &LevelUpPrompt::subspecies(&species),
            DecisionEdit::ToggleChoice(ChoiceItem::Subspecies(subspecies.clone())),
        );

        choose_class(&mut draft, wizard());

        let index = find(&draft, |prompt| {
            prompt.prompt() == &LevelUpPrompt::subspecies(&species)
        })
        .unwrap();
        assert_eq!(
            draft.prompts()[index].progress(),
            &DecisionProgress::Choice(vec![ChoiceItem::Subspecies(subspecies)])
        );
    }

    #[test]
    fn untouched_ability_scores_follow_the_class() {
        let mut draft = draft();
        choose_class(&mut draft, fighter());
        choose_class(&mut draft, wizard());

        let ability_scores = &draft.prompts()[find(&draft, is_ability_scores).unwrap()];
        assert_eq!(
            ability_scores.decision(),
            Some(LevelUpDecision::AbilityScores(
                ClassesRegistry::get(&wizard())
                    .unwrap()
                    .default_abilities
                    .clone()
            ))
        );
    }

    #[test]
    fn assigned_ability_scores_survive_a_class_change() {
        let mut draft = draft();
        choose_class(&mut draft, fighter());
        edit_where(&mut draft, is_ability_scores, DecisionEdit::Clear);
        edit_where(
            &mut draft,
            is_ability_scores,
            DecisionEdit::IncreaseAbility(Ability::Charisma),
        );

        choose_class(&mut draft, wizard());

        let ability_scores = &draft.prompts()[find(&draft, is_ability_scores).unwrap()];
        assert_eq!(ability_scores.ability_score(Ability::Charisma), Some(9));
        assert_eq!(ability_scores.ability_score(Ability::Strength), Some(8));
    }

    #[test]
    fn revoking_a_decision_reopens_the_level() {
        let mut draft = draft();
        choose_class(&mut draft, fighter());
        complete_level(&mut draft);
        assert!(draft.template().is_some());

        let index = find(&draft, is_skill_prompt).unwrap();
        let DecisionProgress::SkillProficiency { selected, .. } = draft.prompts()[index].progress()
        else {
            unreachable!()
        };
        let skill = *selected.iter().next().unwrap();
        draft.edit(index, DecisionEdit::ToggleSkill(skill));

        assert!(!draft.is_level_complete());
        assert!(draft.template().is_none());
    }

    #[test]
    fn template_builds_the_drafted_character() {
        let mut draft = draft();
        choose_class(&mut draft, fighter());
        complete_level(&mut draft);
        assert!(draft.commit_level());

        // The next level defaults to the class taken last
        complete_level(&mut draft);
        let template = draft.template().unwrap();
        assert_eq!(template.levels, 2);

        let mut engine_state = fixtures::engine::engine_state();
        let character = template.spawn(&mut engine_state, None).unwrap();

        let levels = |world, entity| {
            systems::helpers::get_component::<CharacterLevels>(world, entity)
                .class_level(&fighter())
                .map(|progression| progression.level())
        };
        assert_eq!(levels(&engine_state.world, character), Some(2));
        assert_eq!(
            levels(&draft.engine_state().world, draft.character()),
            Some(2)
        );

        let scores = |world, entity| {
            let map = systems::helpers::get_component::<AbilityScoreMap>(world, entity);
            Ability::iter()
                .map(|ability| map.get(&ability).total())
                .collect::<Vec<_>>()
        };
        assert_eq!(
            scores(&engine_state.world, character),
            scores(&draft.engine_state().world, draft.character())
        );
    }

    #[test]
    fn point_buy_stays_within_budget_and_limits() {
        let mut draft = draft();
        choose_class(&mut draft, fighter());
        edit_where(&mut draft, is_ability_scores, DecisionEdit::Clear);

        let index = find(&draft, is_ability_scores).unwrap();
        let prompt = draft.prompts()[index].clone();
        assert_eq!(prompt.remaining_points(), Some(27));
        assert_eq!(prompt.ability_score(Ability::Strength), Some(8));
        assert!(!prompt.can_apply(&DecisionEdit::DecreaseAbility(Ability::Strength)));
        assert!(prompt.decision().is_none());

        for _ in 0..7 {
            draft.edit(index, DecisionEdit::IncreaseAbility(Ability::Strength));
        }
        let prompt = &draft.prompts()[index];
        assert_eq!(prompt.ability_score(Ability::Strength), Some(15));
        assert_eq!(prompt.remaining_points(), Some(18));
        assert!(!prompt.can_apply(&DecisionEdit::IncreaseAbility(Ability::Strength)));

        draft.edit(index, DecisionEdit::TogglePlusOne(Ability::Strength));
        draft.edit(index, DecisionEdit::TogglePlusTwo(Ability::Strength));
        let DecisionProgress::AbilityScores {
            plus_2_bonus,
            plus_1_bonus,
            ..
        } = draft.prompts()[index].progress()
        else {
            unreachable!()
        };
        assert_eq!(*plus_2_bonus, Some(Ability::Strength));
        assert_eq!(*plus_1_bonus, None);
        assert_eq!(
            draft.prompts()[index].ability_score(Ability::Strength),
            Some(17)
        );
    }

    #[test]
    fn skills_already_proficient_in_cant_be_picked() {
        let mut draft = draft();
        choose_class(&mut draft, fighter());
        complete_level(&mut draft);
        assert!(draft.commit_level());

        let world = &draft.engine_state().world;
        let skill_set = systems::helpers::get_component::<SkillSet>(world, draft.character());
        let (proficient, unproficient): (Vec<_>, Vec<_>) =
            Skill::iter().partition(|skill| skill_set.get(skill).proficiency().is_some());
        drop(skill_set);

        let prompt = PromptProgress::new(
            LevelUpPrompt::SkillProficiency {
                skills: Skill::iter().collect(),
                choices: 1,
                source: ModifierSource::Base,
            },
            world,
            draft.character(),
        );
        assert!(!prompt.can_apply(&DecisionEdit::ToggleSkill(proficient[0])));
        assert!(prompt.can_apply(&DecisionEdit::ToggleSkill(unproficient[0])));
    }
}
