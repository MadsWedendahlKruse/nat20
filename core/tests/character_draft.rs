extern crate nat20_core;

mod tests {
    use nat20_core::{
        components::{
            ability::{Ability, AbilityScoreMap},
            class::ClassAndSubclass,
            damage::DamageType,
            health::hit_points::HitPoints,
            id::{
                BackgroundId, ClassId, EffectId, FeatId, ItemId, Name, ResourceId, SpeciesId,
                SpellId, SubclassId, SubspeciesId,
            },
            level::CharacterLevels,
            level_up::{ChoiceItem, LevelUpDecision, LevelUpPrompt},
            modifier::{FlatModifiable, ModifierSource},
            skill::{Skill, SkillSet},
            spells::spellbook::{SpellSource, Spellbook},
        },
        engine::{
            command::{
                CharacterCommand, CharacterCommandError, Command, CommandError, DebugCommand,
            },
            event::EventKind,
        },
        entities::common::EntityTemplate,
        persistence::world::SavedComponentKey,
        registry::registry::{self, ClassesRegistry},
        systems::{
            self,
            level_up::{
                draft::CharacterDraft,
                gains::{Change, GainedEffect, ResourceChange},
                progress::{DecisionEdit, DecisionProgress, PromptProgress},
                session::ApplyLevelUpError,
            },
        },
        test_utils::{fixtures, scenario::Scenario},
    };
    use rstest::rstest;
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

    fn hit_points(draft: &CharacterDraft) -> (u32, u32) {
        let hit_points = systems::helpers::get_component::<HitPoints>(
            &draft.engine_state().world,
            draft.character(),
        );
        (hit_points.current(), hit_points.max())
    }

    /// The Constitution is only known after the class has been chosen
    #[test]
    fn hit_points_follow_constitution() {
        let mut draft = draft();
        choose_class(&mut draft, fighter());

        // The recommended Constitution is higher than the 10 everyone starts with
        let constitution_modifier = systems::helpers::get_component::<AbilityScoreMap>(
            &draft.engine_state().world,
            draft.character(),
        )
        .ability_modifier(&Ability::Constitution)
        .total();
        assert!(constitution_modifier > 0);
        let expected = 10 + constitution_modifier as u32;
        assert_eq!(hit_points(&draft), (expected, expected));

        // Constitution 8, with the 27 points spent on the others
        edit_where(&mut draft, is_ability_scores, DecisionEdit::Clear);
        let index = find(&draft, is_ability_scores).unwrap();
        for ability in [Ability::Strength, Ability::Dexterity, Ability::Wisdom] {
            for _ in 0..7 {
                draft.edit(index, DecisionEdit::IncreaseAbility(ability));
            }
        }
        draft.edit(index, DecisionEdit::TogglePlusTwo(Ability::Strength));
        draft.edit(index, DecisionEdit::TogglePlusOne(Ability::Dexterity));
        assert!(draft.prompts()[index].decision().is_some());
        assert_eq!(hit_points(&draft), (9, 9));
    }

    /// Constitution counts for every level, not only the one it was raised at
    #[test]
    fn constitution_improvement_raises_hit_points_of_every_level() {
        let mut scenario = Scenario::new();
        scenario.spawn_hero("hero", "hero.fighter").level(3).spawn();
        let hero = scenario.entity("hero");
        scenario.probe("hero").damage(5, DamageType::default());

        let mut draft = CharacterDraft::from_character(&scenario.engine_state, hero);
        let constitution = |draft: &CharacterDraft| {
            systems::helpers::get_component::<AbilityScoreMap>(
                &draft.engine_state().world,
                draft.character(),
            )
            .ability_modifier(&Ability::Constitution)
            .total()
        };
        let before = constitution(&draft);

        edit_where(
            &mut draft,
            |prompt| matches!(prompt.prompt(), LevelUpPrompt::Choice(spec) if spec.options.iter().any(|option| matches!(option, ChoiceItem::Feat(_)))),
            DecisionEdit::ToggleChoice(ChoiceItem::Feat(FeatId::new(
                "nat20_core",
                "feat.ability_score_improvement",
            ))),
        );
        let is_improvement = |prompt: &PromptProgress| {
            matches!(
                prompt.prompt(),
                LevelUpPrompt::AbilityScoreImprovement { .. }
            )
        };
        for _ in 0..2 {
            edit_where(
                &mut draft,
                is_improvement,
                DecisionEdit::IncreaseAbility(Ability::Constitution),
            );
        }
        assert_eq!(constitution(&draft), before + 1);

        // 10 base hit points + 3 levels of 6 hit points each + 4 times the Constitution
        // modifier after improvement
        let expected = (10 + 3 * 6 + 4 * (before + 1)) as u32;
        assert_eq!(hit_points(&draft), (expected - 5, expected));
    }

    fn effect(id: &str) -> EffectId {
        EffectId::new("nat20_core", id)
    }

    fn choose_equipment(draft: &mut CharacterDraft, predicate: impl Fn(&[(u8, ItemId)]) -> bool) {
        let (index, option) = draft
            .prompts()
            .iter()
            .enumerate()
            .filter(|(_, prompt)| prompt.decision().is_none())
            .find_map(|(index, prompt)| {
                let LevelUpPrompt::Choice(spec) = prompt.prompt() else {
                    return None;
                };
                let option = spec.options.iter().find(|option| {
                    matches!(option, ChoiceItem::Equipment { items, .. } if predicate(items))
                })?;
                Some((index, option.clone()))
            })
            .expect("No equipment matches");
        assert!(draft.edit(index, DecisionEdit::ToggleChoice(option)));
    }

    #[test]
    fn gains_of_a_new_character_come_from_every_choice() {
        let mut draft = draft();
        assert!(draft.gains().is_empty());

        let species = SpeciesId::new("nat20_core", "species.dragonborn");
        edit_where(
            &mut draft,
            |prompt| prompt.prompt() == &LevelUpPrompt::species(),
            DecisionEdit::ToggleChoice(ChoiceItem::Species(species.clone())),
        );
        edit_where(
            &mut draft,
            |prompt| prompt.prompt() == &LevelUpPrompt::subspecies(&species),
            DecisionEdit::ToggleChoice(ChoiceItem::Subspecies(SubspeciesId::new(
                "nat20_core",
                "subspecies.dragonborn.white",
            ))),
        );
        assert_eq!(
            draft.gains().effects,
            vec![GainedEffect {
                effect: effect("effect.dragonborn.draconic_ancestry.white"),
                replaces: None,
            }]
        );

        edit_where(
            &mut draft,
            |prompt| prompt.prompt() == &LevelUpPrompt::background(),
            DecisionEdit::ToggleChoice(ChoiceItem::Background(BackgroundId::new(
                "nat20_core",
                "background.soldier",
            ))),
        );
        choose_class(&mut draft, fighter());
        choose_equipment(&mut draft, |items| {
            items.contains(&(1, ItemId::new("nat20_core", "item.chain_mail")))
        });
        // Comes with clothes, which they shouldn't wear instead of the armor
        choose_equipment(&mut draft, |items| {
            items.contains(&(1, ItemId::new("nat20_core", "item.travelers_clothes")))
        });
        complete_level(&mut draft);

        let (_, max) = hit_points(&draft);
        let gains = draft.gains();
        assert_eq!(
            gains.max_hit_points,
            Some(Change {
                before: 0,
                after: max
            })
        );

        // Wearing the starting equipment isn't something the level gave them
        let stealth_disadvantage = effect("effect.item.armor_stealth_disadvantage");
        assert!(
            systems::effects::effects(&draft.engine_state().world, draft.character())
                .values()
                .any(|instance| instance.effect_id == stealth_disadvantage)
        );
        assert!(
            gains
                .effects
                .iter()
                .all(|gained| gained.effect != stealth_disadvantage)
        );

        // Only what's new counts for the next level
        assert!(draft.commit_level());
        let gains = draft.gains();
        assert_eq!(gains.max_hit_points.unwrap().before, max);
        assert_eq!(
            gains.resources,
            vec![ResourceChange {
                resource: ResourceId::new("nat20_core", "resource.fighter.action_surge"),
                tier: None,
                max_uses: Change {
                    before: 0,
                    after: 1
                },
            }]
        );
    }

    #[test]
    fn gains_show_what_was_improved() {
        let gains = |level| {
            let mut scenario = Scenario::new();
            scenario
                .spawn_hero("hero", "hero.fighter")
                .level(level)
                .spawn();
            CharacterDraft::from_character(&scenario.engine_state, scenario.entity("hero")).gains()
        };

        assert_eq!(
            gains(3).resources,
            vec![ResourceChange {
                resource: ResourceId::new("nat20_core", "resource.fighter.second_wind"),
                tier: None,
                max_uses: Change {
                    before: 2,
                    after: 3
                },
            }]
        );
        assert_eq!(
            gains(10).effects,
            vec![GainedEffect {
                effect: effect("effect.fighter.two_extra_attacks"),
                replaces: Some(effect("effect.extra_attack")),
            }]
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

    fn total_level(scenario: &Scenario, handle: &str) -> u8 {
        systems::helpers::get_component::<CharacterLevels>(
            &scenario.engine_state.world,
            scenario.entity(handle),
        )
        .total_level()
    }

    /// The draft can be started in combat, since its copy isn't in the encounter, but
    /// the level can only be taken after it
    #[test]
    fn existing_character_levels_up_through_a_draft() {
        let mut scenario = Scenario::new();
        scenario.spawn_hero("hero", "hero.fighter").level(1).spawn();
        scenario
            .spawn_monster("goblin", "monster.goblin_warrior")
            .spawn();
        scenario
            .encounter()
            .initiative_order(vec!["hero", "goblin"])
            .build();
        let hero = scenario.entity("hero");
        let encounter = *scenario.engine_state.encounters.keys().next().unwrap();

        let mut draft = CharacterDraft::from_character(&scenario.engine_state, hero);
        complete_level(&mut draft);
        assert_eq!(total_level(&scenario, "hero"), 1);

        let decisions = draft.decisions().unwrap();
        let level_up = || {
            Command::Character(CharacterCommand::LevelUp {
                entity: hero,
                decisions: decisions.clone(),
            })
        };

        let rejected = |result| {
            matches!(
                result,
                Err(CommandError::Character(
                    CharacterCommandError::CannotLevelUp(entity)
                )) if entity == hero
            )
        };
        assert!(rejected(level_up().apply(&mut scenario.engine_state)));
        assert_eq!(total_level(&scenario, "hero"), 1);

        Command::Debug(DebugCommand::AddExperience {
            entity: hero,
            amount: 300,
        })
        .apply(&mut scenario.engine_state)
        .unwrap();
        assert!(matches!(
            level_up().apply(&mut scenario.engine_state),
            Err(CommandError::Character(CharacterCommandError::LevelUpInCombat(entity)))
                if entity == hero
        ));
        assert_eq!(total_level(&scenario, "hero"), 1);

        systems::combat::end_encounter(&mut scenario.engine_state, &encounter);
        level_up().apply(&mut scenario.engine_state).unwrap();
        assert_eq!(total_level(&scenario, "hero"), 2);

        // 300 is only enough for one level
        assert!(rejected(level_up().apply(&mut scenario.engine_state)));
        assert_eq!(total_level(&scenario, "hero"), 2);

        // Only announced for the one that wasn't rejected
        let announced: Vec<_> = scenario
            .engine_state
            .event_log
            .events
            .iter()
            .filter_map(|event| match &event.kind {
                EventKind::LeveledUp { entity, level } => Some((entity.id(), *level)),
                _ => None,
            })
            .collect();
        assert_eq!(announced, vec![(hero, 2)]);
    }

    /// The level is taken before the missing subclass is noticed
    #[test]
    fn rejected_level_up_leaves_the_character_as_it_was() {
        let mut scenario = Scenario::new();
        scenario.spawn_hero("hero", "hero.fighter").level(2).spawn();
        let hero = scenario.entity("hero");
        Command::Debug(DebugCommand::AddExperience {
            entity: hero,
            amount: 600,
        })
        .apply(&mut scenario.engine_state)
        .unwrap();

        let components = |scenario: &Scenario| {
            let entity = scenario.engine_state.world.entity(hero).unwrap();
            SavedComponentKey::ALL
                .iter()
                .map(|key| serde_json::to_value(key.get(entity)).unwrap())
                .collect::<Vec<_>>()
        };
        let level_up = |decisions| {
            Command::Character(CharacterCommand::LevelUp {
                entity: hero,
                decisions,
            })
        };

        let class = LevelUpDecision::single_choice(ChoiceItem::Class(fighter()));
        let before = components(&scenario);
        assert!(matches!(
            level_up(vec![class.clone()]).apply(&mut scenario.engine_state),
            Err(CommandError::Character(
                CharacterCommandError::LevelUpFailed(ApplyLevelUpError::Incomplete { .. })
            ))
        ));
        assert_eq!(components(&scenario), before);

        let subclass = LevelUpDecision::single_choice(ChoiceItem::Subclass(SubclassId::new(
            "nat20_core",
            "subclass.fighter.champion",
        )));
        level_up(vec![class, subclass])
            .apply(&mut scenario.engine_state)
            .unwrap();
        assert_eq!(total_level(&scenario, "hero"), 3);
    }

    #[test]
    fn monsters_cant_level_up() {
        let mut scenario = Scenario::new();
        scenario
            .spawn_monster("goblin", "monster.goblin_warrior")
            .spawn();
        let result = Command::Character(CharacterCommand::LevelUp {
            entity: scenario.entity("goblin"),
            decisions: Vec::new(),
        })
        .apply(&mut scenario.engine_state);
        assert!(matches!(
            result,
            Err(CommandError::Character(
                CharacterCommandError::CannotLevelUp(_)
            ))
        ));
    }

    /// There are fewer spells than a level 20 character should know. Warlocks can also
    /// replace a spell every level, but don't have to.
    #[rstest]
    #[case("class.cleric")]
    #[case("class.warlock")]
    #[case("class.wizard")]
    fn spellcasters_can_reach_max_level(#[case] class: &str) {
        let mut draft = draft();
        choose_class(&mut draft, ClassId::new("nat20_core", class));
        for _ in 1..registry::rules().max_level() {
            complete_level(&mut draft);
            assert!(draft.commit_level());
        }
        complete_level(&mut draft);
        assert!(draft.template().is_some());
    }

    fn spell(id: &str) -> SpellId {
        SpellId::new("nat20_core", format!("spell.{id}"))
    }

    fn offers_spell(draft: &CharacterDraft, id: &str) -> bool {
        draft.prompts().iter().any(|prompt| match prompt.prompt() {
            LevelUpPrompt::Choice(spec) => spec
                .options
                .iter()
                .any(|item| matches!(item, ChoiceItem::Spell(offered, _) if offered == &spell(id))),
            _ => false,
        })
    }

    /// Clerics know their entire spell list, but that doesn't mean there's nothing to choose
    #[test]
    fn spells_from_a_known_class_list_are_chosen_once() {
        let mut draft = draft();
        choose_class(&mut draft, ClassId::new("nat20_core", "class.cleric"));
        // There are no level 2 spell slots yet
        assert!(!offers_spell(&draft, "hold_person"));
        for id in ["sacred_flame", "cure_wounds"] {
            learn(&mut draft, id);
        }

        for _ in 1..3 {
            complete_level(&mut draft);
            assert!(draft.commit_level());
        }
        assert!(offers_spell(&draft, "hold_person"));
        for id in ["sacred_flame", "cure_wounds"] {
            assert!(!offers_spell(&draft, id));
        }
    }

    fn is_replace_spells(prompt: &PromptProgress) -> bool {
        matches!(prompt.prompt(), LevelUpPrompt::ReplaceSpells { .. })
    }

    fn replace(old: &str, new: &str) -> DecisionEdit {
        DecisionEdit::ReplaceSpell {
            old: spell(old),
            new: Some(spell(new)),
        }
    }

    fn learn(draft: &mut CharacterDraft, id: &str) {
        let is_offered = |item: &ChoiceItem| matches!(item, ChoiceItem::Spell(offered, _) if offered == &spell(id));
        let (index, item) = draft
            .prompts()
            .iter()
            .enumerate()
            .find_map(|(index, prompt)| match prompt.prompt() {
                LevelUpPrompt::Choice(spec) => {
                    let item = spec.options.iter().find(|item| is_offered(item))?;
                    Some((index, item.clone()))
                }
                _ => None,
            })
            .expect("The spell isn't offered");
        assert!(draft.edit(index, DecisionEdit::ToggleChoice(item)));
    }

    /// Knows Expeditious Retreat, Hellish Rebuke and Hex, and at level 3 there's Hold
    /// Person and Misty Step to choose from
    fn level_2_warlock() -> Scenario {
        let mut scenario = Scenario::new();
        scenario.spawn_hero("hero", "hero.warlock").level(2).spawn();
        scenario
    }

    #[test]
    fn replacing_a_spell() {
        let mut scenario = level_2_warlock();
        let hero = scenario.entity("hero");
        let mut draft = CharacterDraft::from_character(&scenario.engine_state, hero);

        edit_where(&mut draft, is_replace_spells, replace("hex", "misty_step"));
        // Has to survive the changes to the rest of the level
        learn(&mut draft, "hold_person");
        complete_level(&mut draft);

        systems::helpers::get_component_mut::<CharacterLevels>(
            &mut scenario.engine_state.world,
            hero,
        )
        .add_experience(1_000_000);
        Command::Character(CharacterCommand::LevelUp {
            entity: hero,
            decisions: draft.decisions().unwrap(),
        })
        .apply(&mut scenario.engine_state)
        .unwrap();

        let world = &scenario.engine_state.world;
        let spellbook = systems::helpers::get_component::<Spellbook>(world, hero);
        let known = &spellbook
            .class_state(&ClassAndSubclass {
                class: ClassId::new("nat20_core", "class.warlock"),
                subclass: None,
            })
            .unwrap()
            .selections
            .learned_spells;
        assert!(!known.contains(&spell("hex")));
        assert!(known.contains(&spell("misty_step")));
        assert!(known.contains(&spell("hold_person")));
    }

    #[test]
    fn spell_replacements_follow_the_rules() {
        let scenario = level_2_warlock();
        let mut draft =
            CharacterDraft::from_character(&scenario.engine_state, scenario.entity("hero"));
        let can_apply = |draft: &CharacterDraft, edit: DecisionEdit| {
            draft.prompts()[find(draft, is_replace_spells).unwrap()].can_apply(&edit)
        };

        assert!(can_apply(&draft, replace("hex", "hold_person")));
        // Already known, not known, and a cantrip for a leveled spell
        assert!(!can_apply(&draft, replace("hex", "hellish_rebuke")));
        assert!(!can_apply(&draft, replace("misty_step", "hold_person")));
        assert!(!can_apply(&draft, replace("eldritch_blast", "hold_person")));

        // Only one per level, but it can be changed or taken back
        edit_where(&mut draft, is_replace_spells, replace("hex", "hold_person"));
        assert!(!can_apply(&draft, replace("hellish_rebuke", "misty_step")));
        assert!(can_apply(&draft, replace("hex", "misty_step")));
        let keep = DecisionEdit::ReplaceSpell {
            old: spell("hex"),
            new: None,
        };
        edit_where(&mut draft, is_replace_spells, keep);

        // Can't learn the same spell twice in one level
        learn(&mut draft, "hold_person");
        assert!(!can_apply(&draft, replace("hex", "hold_person")));
        assert!(can_apply(&draft, replace("hex", "misty_step")));
    }

    #[test]
    fn cantrips_and_spells_are_replaced_separately() {
        let mut scenario = level_2_warlock();
        let hero = scenario.entity("hero");
        let warlock = ClassAndSubclass {
            class: ClassId::new("nat20_core", "class.warlock"),
            subclass: None,
        };
        // There are only two warlock cantrips, so one has to be forgotten to have
        // something to replace the other with
        // TODO: Remove this when there are more than two warlock cantrips available
        systems::helpers::get_component_mut::<Spellbook>(&mut scenario.engine_state.world, hero)
            .remove_spell(&spell("poison_spray"), &SpellSource::Class(warlock.clone()))
            .unwrap();

        let mut draft = CharacterDraft::from_character(&scenario.engine_state, hero);
        let replace_spells = find(&draft, is_replace_spells).unwrap();
        assert!(
            !draft.prompts()[replace_spells].can_apply(&replace("hex", "poison_spray")),
            "A cantrip can't replace a leveled spell"
        );
        edit_where(&mut draft, is_replace_spells, replace("hex", "misty_step"));
        edit_where(
            &mut draft,
            is_replace_spells,
            replace("eldritch_blast", "poison_spray"),
        );
        learn(&mut draft, "hold_person");
        complete_level(&mut draft);

        let spellbook =
            systems::helpers::get_component::<Spellbook>(&draft.engine_state().world, hero);
        let selections = &spellbook.class_state(&warlock).unwrap().selections;
        assert_eq!(selections.cantrips.as_slice(), [spell("poison_spray")]);
        assert!(selections.learned_spells.contains(&spell("misty_step")));
        assert!(!selections.learned_spells.contains(&spell("hex")));
    }
}
