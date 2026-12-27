pub mod creatures {

    use hecs::{Entity, World};

    use crate::{
        components::{
            ability::Ability, level_up::LevelUpDecision, modifier::ModifierSource, skill::Skill,
        },
        systems,
    };

    pub mod heroes {
        use std::collections::{HashMap, HashSet};

        use crate::{
            components::{
                id::{
                    BackgroundId, ClassId, FeatId, ItemId, Name, SpeciesId, SpellId, SubclassId,
                    SubspeciesId,
                },
                level_up::ChoiceItem,
                modifier::KeyedModifiable,
                skill::SkillSet,
            },
            entities::creature::CharacterTemplate,
            registry::registry::ClassesRegistry,
        };

        use super::*;

        pub fn add_initiative(world: &mut World, entity: Entity) {
            systems::helpers::get_component_mut::<SkillSet>(world, entity).add_modifier(
                &Skill::Initiative,
                ModifierSource::Custom("Admin testing".to_string()),
                20,
            );
        }

        pub fn barbarian(levels: u8) -> CharacterTemplate {
            CharacterTemplate {
                name: Name::new("Conan the Barbarian"),
                levels,
                level_up_decisions: vec![
                    // Level 1
                    LevelUpDecision::single_choice(ChoiceItem::Species(SpeciesId::new(
                        "nat20_core",
                        "species.dragonborn",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Subspecies(SubspeciesId::new(
                        "nat20_core",
                        "subspecies.dragonborn.white",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Background(BackgroundId::new(
                        "nat20_core",
                        "background.soldier",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.barbarian",
                    ))),
                    LevelUpDecision::AbilityScores(
                        ClassesRegistry::get(&ClassId::new("nat20_core", "class.barbarian"))
                            .unwrap()
                            .default_abilities
                            .clone(),
                    ),
                    LevelUpDecision::SkillProficiency(HashSet::from([
                        Skill::Athletics,
                        Skill::Intimidation,
                    ])),
                    LevelUpDecision::single_choice_with_id(
                        "choice.starting_equipment.barbarian",
                        ChoiceItem::Equipment {
                            items: vec![
                                (1, ItemId::new("nat20_core", "item.greataxe")),
                                (4, ItemId::new("nat20_core", "item.handaxe")),
                            ],
                            money: "15 GP".to_string(),
                        },
                    ),
                    LevelUpDecision::single_choice_with_id(
                        "choice.starting_equipment.soldier",
                        ChoiceItem::Equipment {
                            items: Vec::new(),
                            money: "50 GP".to_string(),
                        },
                    ),
                    // Level 2
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.barbarian",
                    ))),
                    // Level 3
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.barbarian",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Subclass(SubclassId::new(
                        "nat20_core",
                        "subclass.barbarian.path_of_the_berserker",
                    ))),
                    LevelUpDecision::SkillProficiency(HashSet::from([Skill::Survival])),
                    // Level 4
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.barbarian",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Feat(FeatId::new(
                        "nat20_core",
                        "feat.ability_score_improvement",
                    ))),
                    LevelUpDecision::AbilityScoreImprovement(HashMap::from([(
                        Ability::Strength,
                        2,
                    )])),
                    // Level 5
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.barbarian",
                    ))),
                    // Level 6
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.barbarian",
                    ))),
                    // Level 7
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.barbarian",
                    ))),
                    // Level 8
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.barbarian",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Feat(FeatId::new(
                        "nat20_core",
                        "feat.ability_score_improvement",
                    ))),
                    LevelUpDecision::AbilityScoreImprovement(HashMap::from([(
                        Ability::Constitution,
                        2,
                    )])),
                    // Level 9
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.barbarian",
                    ))),
                    // Level 10
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.barbarian",
                    ))),
                    // Level 11
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.barbarian",
                    ))),
                    // Level 12
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.barbarian",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Feat(FeatId::new(
                        "nat20_core",
                        "feat.ability_score_improvement",
                    ))),
                    LevelUpDecision::AbilityScoreImprovement(HashMap::from([(
                        Ability::Constitution,
                        2,
                    )])),
                    // Level 13
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.barbarian",
                    ))),
                    // Level 14
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.barbarian",
                    ))),
                    // Level 15
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.barbarian",
                    ))),
                    // Level 16
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.barbarian",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Feat(FeatId::new(
                        "nat20_core",
                        "feat.ability_score_improvement",
                    ))),
                    LevelUpDecision::AbilityScoreImprovement(HashMap::from([(
                        Ability::Dexterity,
                        2,
                    )])),
                    // Level 17
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.barbarian",
                    ))),
                ],
            }
        }

        pub fn fighter(levels: u8) -> CharacterTemplate {
            CharacterTemplate {
                name: Name::new("Johnny Fighter"),
                levels,
                level_up_decisions: vec![
                    // Level 1
                    // TODO: Everyone is dragonborn for now
                    LevelUpDecision::single_choice(ChoiceItem::Species(SpeciesId::new(
                        "nat20_core",
                        "species.dragonborn",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Subspecies(SubspeciesId::new(
                        "nat20_core",
                        "subspecies.dragonborn.white",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Background(BackgroundId::new(
                        "nat20_core",
                        "background.soldier",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.fighter",
                    ))),
                    LevelUpDecision::AbilityScores(
                        ClassesRegistry::get(&ClassId::new("nat20_core", "class.fighter"))
                            .unwrap()
                            .default_abilities
                            .clone(),
                    ),
                    LevelUpDecision::single_choice_with_id(
                        "choice.fighting_style",
                        ChoiceItem::Feat(FeatId::new(
                            "nat20_core",
                            "feat.fighting_style.great_weapon_fighting",
                        )),
                    ),
                    LevelUpDecision::SkillProficiency(HashSet::from([
                        Skill::Acrobatics,
                        Skill::Perception,
                    ])),
                    LevelUpDecision::single_choice_with_id(
                        "choice.starting_equipment.fighter",
                        ChoiceItem::Equipment {
                            items: vec![
                                (1, ItemId::new("nat20_core", "item.chain_mail")),
                                (1, ItemId::new("nat20_core", "item.greatsword")),
                                (1, ItemId::new("nat20_core", "item.flail")),
                                (8, ItemId::new("nat20_core", "item.javelin")),
                            ],
                            money: "4 GP".to_string(),
                        },
                    ),
                    LevelUpDecision::single_choice_with_id(
                        "choice.starting_equipment.soldier",
                        ChoiceItem::Equipment {
                            items: Vec::new(),
                            money: "50 GP".to_string(),
                        },
                    ),
                    // Level 2
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.fighter",
                    ))),
                    // Level 3
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.fighter",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Subclass(SubclassId::new(
                        "nat20_core",
                        "subclass.fighter.champion",
                    ))),
                    // Level 4
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.fighter",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Feat(FeatId::new(
                        "nat20_core",
                        "feat.ability_score_improvement",
                    ))),
                    LevelUpDecision::AbilityScoreImprovement(HashMap::from([(
                        Ability::Strength,
                        2,
                    )])),
                    // Level 5
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.fighter",
                    ))),
                    // Level 6
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.fighter",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Feat(FeatId::new(
                        "nat20_core",
                        "feat.ability_score_improvement",
                    ))),
                    LevelUpDecision::AbilityScoreImprovement(HashMap::from([
                        (Ability::Strength, 1),
                        (Ability::Dexterity, 1),
                    ])),
                    // Level 7
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.fighter",
                    ))),
                    LevelUpDecision::single_choice_with_id(
                        "choice.fighting_style",
                        ChoiceItem::Feat(FeatId::new("nat20_core", "feat.fighting_style.defense")),
                    ),
                    // Level 8
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.fighter",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Feat(FeatId::new(
                        "nat20_core",
                        "feat.ability_score_improvement",
                    ))),
                    LevelUpDecision::AbilityScoreImprovement(HashMap::from([(
                        Ability::Dexterity,
                        2,
                    )])),
                    // Level 9
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.fighter",
                    ))),
                    // Level 10
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.fighter",
                    ))),
                    // Level 11
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.fighter",
                    ))),
                    // Level 12
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.fighter",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Feat(FeatId::new(
                        "nat20_core",
                        "feat.ability_score_improvement",
                    ))),
                    LevelUpDecision::AbilityScoreImprovement(HashMap::from([(
                        Ability::Dexterity,
                        2,
                    )])),
                    // Level 13
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.fighter",
                    ))),
                    // Level 14
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.fighter",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Feat(FeatId::new(
                        "nat20_core",
                        "feat.ability_score_improvement",
                    ))),
                    LevelUpDecision::AbilityScoreImprovement(HashMap::from([(
                        Ability::Constitution,
                        2,
                    )])),
                    // Level 15
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.fighter",
                    ))),
                    // Level 16
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.fighter",
                    ))),
                    // Level 14
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.fighter",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Feat(FeatId::new(
                        "nat20_core",
                        "feat.ability_score_improvement",
                    ))),
                    LevelUpDecision::AbilityScoreImprovement(HashMap::from([(
                        Ability::Constitution,
                        2,
                    )])),
                    // Level 17
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.fighter",
                    ))),
                    // Level 18
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.fighter",
                    ))),
                ],
            }
        }

        pub fn wizard(levels: u8) -> CharacterTemplate {
            CharacterTemplate {
                name: Name::new("Jimmy Wizard"),
                levels,
                level_up_decisions: vec![
                    // Level 1
                    // TODO: Everyone is dragonborn for now
                    LevelUpDecision::single_choice(ChoiceItem::Species(SpeciesId::new(
                        "nat20_core",
                        "species.dragonborn",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Subspecies(SubspeciesId::new(
                        "nat20_core",
                        "subspecies.dragonborn.red",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Background(BackgroundId::new(
                        "nat20_core",
                        "background.sage",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.wizard",
                    ))),
                    LevelUpDecision::AbilityScores(
                        ClassesRegistry::get(&ClassId::new("nat20_core", "class.wizard"))
                            .unwrap()
                            .default_abilities
                            .clone(),
                    ),
                    LevelUpDecision::SkillProficiency(HashSet::from([
                        Skill::Investigation,
                        Skill::Insight,
                    ])),
                    LevelUpDecision::single_choice_with_id(
                        "choice.starting_equipment.sage",
                        ChoiceItem::Equipment {
                            items: vec![
                                (1, ItemId::new("nat20_core", "item.quarterstaff")),
                                (1, ItemId::new("nat20_core", "item.robe")),
                            ],
                            money: "8 GP".to_string(),
                        },
                    ),
                    LevelUpDecision::spells(
                        "choice.cantrips",
                        &ClassId::new("nat20_core", "class.wizard"),
                        &None,
                        vec![
                            SpellId::new("nat20_core", "spell.fire_bolt"),
                            SpellId::new("nat20_core", "spell.acid_splash"),
                            SpellId::new("nat20_core", "spell.poison_spray"),
                        ],
                    ),
                    LevelUpDecision::spells(
                        "choice.spells",
                        &ClassId::new("nat20_core", "class.wizard"),
                        &None,
                        vec![
                            SpellId::new("nat20_core", "spell.magic_missile"),
                            SpellId::new("nat20_core", "spell.expeditious_retreat"),
                            SpellId::new("nat20_core", "spell.ice_knife"),
                            SpellId::new("nat20_core", "spell.burning_hands"),
                        ],
                    ),
                    // Level 2
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.wizard",
                    ))),
                    LevelUpDecision::spells(
                        "choice.spells",
                        &ClassId::new("nat20_core", "class.wizard"),
                        &None,
                        vec![SpellId::new("nat20_core", "spell.shield")],
                    ),
                    // Level 3
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.wizard",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Subclass(SubclassId::new(
                        "nat20_core",
                        "subclass.wizard.evoker",
                    ))),
                    LevelUpDecision::spells(
                        "choice.spells",
                        &ClassId::new("nat20_core", "class.wizard"),
                        &None,
                        vec![SpellId::new("nat20_core", "spell.scorching_ray")],
                    ),
                    // Level 4
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.wizard",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Feat(FeatId::new(
                        "nat20_core",
                        "feat.ability_score_improvement",
                    ))),
                    LevelUpDecision::AbilityScoreImprovement(HashMap::from([(
                        Ability::Intelligence,
                        2,
                    )])),
                    LevelUpDecision::spells(
                        "choice.cantrips",
                        &ClassId::new("nat20_core", "class.wizard"),
                        &None,
                        vec![SpellId::new("nat20_core", "spell.ray_of_frost")],
                    ),
                    LevelUpDecision::spells(
                        "choice.spells",
                        &ClassId::new("nat20_core", "class.wizard"),
                        &None,
                        vec![SpellId::new("nat20_core", "spell.false_life")],
                    ),
                    // Level 5
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.wizard",
                    ))),
                    LevelUpDecision::spells(
                        "choice.spells",
                        &ClassId::new("nat20_core", "class.wizard"),
                        &None,
                        vec![
                            SpellId::new("nat20_core", "spell.fireball"),
                            SpellId::new("nat20_core", "spell.counterspell"),
                        ],
                    ),
                    // Level 6
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.wizard",
                    ))),
                    LevelUpDecision::spells(
                        "choice.spells",
                        &ClassId::new("nat20_core", "class.wizard"),
                        &None,
                        vec![SpellId::new("nat20_core", "spell.lightning_bolt")],
                    ),
                    // Level 7
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.wizard",
                    ))),
                    LevelUpDecision::spells(
                        "choice.spells",
                        &ClassId::new("nat20_core", "class.wizard"),
                        &None,
                        vec![SpellId::new("nat20_core", "spell.thunderwave")],
                    ),
                ],
            }
        }

        pub fn warlock(levels: u8) -> CharacterTemplate {
            CharacterTemplate {
                name: Name::new("Bobby Warlock"),
                levels,
                level_up_decisions: vec![
                    // Level 1
                    // TODO: Everyone is dragonborn for now
                    LevelUpDecision::single_choice(ChoiceItem::Species(SpeciesId::new(
                        "nat20_core",
                        "species.dragonborn",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Subspecies(SubspeciesId::new(
                        "nat20_core",
                        "subspecies.dragonborn.black",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Background(BackgroundId::new(
                        "nat20_core",
                        "background.acolyte",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.warlock",
                    ))),
                    LevelUpDecision::AbilityScores(
                        ClassesRegistry::get(&ClassId::new("nat20_core", "class.warlock"))
                            .unwrap()
                            .default_abilities
                            .clone(),
                    ),
                    LevelUpDecision::SkillProficiency(HashSet::from([
                        Skill::Arcana,
                        Skill::Deception,
                    ])),
                    LevelUpDecision::single_choice_with_id(
                        "choice.starting_equipment.acolyte",
                        ChoiceItem::Equipment {
                            items: vec![(1, ItemId::new("nat20_core", "item.robe"))],
                            money: "8 GP".to_string(),
                        },
                    ),
                    LevelUpDecision::spells(
                        "choice.cantrips",
                        &ClassId::new("nat20_core", "class.warlock"),
                        &None,
                        vec![
                            SpellId::new("nat20_core", "spell.eldritch_blast"),
                            SpellId::new("nat20_core", "spell.poison_spray"),
                        ],
                    ),
                    LevelUpDecision::spells(
                        "choice.spells",
                        &ClassId::new("nat20_core", "class.warlock"),
                        &None,
                        vec![
                            SpellId::new("nat20_core", "spell.expeditious_retreat"),
                            SpellId::new("nat20_core", "spell.hellish_rebuke"),
                        ],
                    ),
                    LevelUpDecision::ReplaceSpells { spells: Vec::new() },
                    // Level 2
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.warlock",
                    ))),
                    LevelUpDecision::spells(
                        "choice.spells",
                        &ClassId::new("nat20_core", "class.warlock"),
                        &None,
                        vec![SpellId::new("nat20_core", "spell.hex")],
                    ),
                    LevelUpDecision::ReplaceSpells { spells: Vec::new() },
                    // Level 3
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.warlock",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Subclass(SubclassId::new(
                        "nat20_core",
                        "subclass.warlock.fiend_patron",
                    ))),
                    LevelUpDecision::spells(
                        "choice.spells",
                        &ClassId::new("nat20_core", "class.warlock"),
                        &None,
                        vec![SpellId::new("nat20_core", "spell.hold_person")],
                    ),
                    LevelUpDecision::ReplaceSpells { spells: Vec::new() },
                    // Level 4
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.warlock",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Feat(FeatId::new(
                        "nat20_core",
                        "feat.ability_score_improvement",
                    ))),
                    LevelUpDecision::AbilityScoreImprovement(HashMap::from([(
                        Ability::Charisma,
                        2,
                    )])),
                    LevelUpDecision::spells(
                        "choice.spells",
                        &ClassId::new("nat20_core", "class.warlock"),
                        &None,
                        vec![SpellId::new("nat20_core", "spell.misty_step")],
                    ),
                    LevelUpDecision::ReplaceSpells { spells: Vec::new() },
                    // Level 5
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.warlock",
                    ))),
                    LevelUpDecision::ReplaceSpells { spells: Vec::new() },
                    // There are no new spells to learn from here on
                    // Level 6
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.warlock",
                    ))),
                    LevelUpDecision::ReplaceSpells { spells: Vec::new() },
                    // Level 7
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.warlock",
                    ))),
                    LevelUpDecision::ReplaceSpells { spells: Vec::new() },
                    // Level 8
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.warlock",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Feat(FeatId::new(
                        "nat20_core",
                        "feat.ability_score_improvement",
                    ))),
                    LevelUpDecision::AbilityScoreImprovement(HashMap::from([
                        (Ability::Charisma, 1),
                        (Ability::Constitution, 1),
                    ])),
                    LevelUpDecision::ReplaceSpells { spells: Vec::new() },
                    // Level 9
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.warlock",
                    ))),
                    LevelUpDecision::ReplaceSpells { spells: Vec::new() },
                    // Level 10
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.warlock",
                    ))),
                    LevelUpDecision::ReplaceSpells { spells: Vec::new() },
                    // Level 11
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.warlock",
                    ))),
                    LevelUpDecision::ReplaceSpells { spells: Vec::new() },
                ],
            }
        }

        // There aren't that many Cleric spells yet, so there's nothing to choose between
        // and the prompts stop after level 3 when there are none left
        pub fn cleric(levels: u8) -> CharacterTemplate {
            CharacterTemplate {
                name: Name::new("Clark Cleric"),
                levels,
                level_up_decisions: vec![
                    // Level 1
                    // TODO: Everyone is dragonborn for now
                    LevelUpDecision::single_choice(ChoiceItem::Species(SpeciesId::new(
                        "nat20_core",
                        "species.dragonborn",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Subspecies(SubspeciesId::new(
                        "nat20_core",
                        "subspecies.dragonborn.white",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Background(BackgroundId::new(
                        "nat20_core",
                        "background.acolyte",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.cleric",
                    ))),
                    LevelUpDecision::AbilityScores(
                        ClassesRegistry::get(&ClassId::new("nat20_core", "class.cleric"))
                            .unwrap()
                            .default_abilities
                            .clone(),
                    ),
                    LevelUpDecision::SkillProficiency(HashSet::from([
                        Skill::Medicine,
                        Skill::Persuasion,
                    ])),
                    LevelUpDecision::single_choice_with_id(
                        "choice.starting_equipment.acolyte",
                        ChoiceItem::Equipment {
                            items: vec![(1, ItemId::new("nat20_core", "item.robe"))],
                            money: "8 GP".to_string(),
                        },
                    ),
                    LevelUpDecision::single_choice_with_id(
                        "choice.starting_equipment.cleric",
                        ChoiceItem::Equipment {
                            items: vec![
                                (1, ItemId::new("nat20_core", "item.chain_shirt")),
                                (1, ItemId::new("nat20_core", "item.shield")),
                                (1, ItemId::new("nat20_core", "item.mace")),
                            ],
                            money: "7 GP".to_string(),
                        },
                    ),
                    LevelUpDecision::spells(
                        "choice.cantrips",
                        &ClassId::new("nat20_core", "class.cleric"),
                        &None,
                        vec![SpellId::new("nat20_core", "spell.sacred_flame")],
                    ),
                    LevelUpDecision::spells(
                        "choice.spells",
                        &ClassId::new("nat20_core", "class.cleric"),
                        &None,
                        vec![
                            SpellId::new("nat20_core", "spell.cure_wounds"),
                            SpellId::new("nat20_core", "spell.guiding_bolt"),
                            SpellId::new("nat20_core", "spell.healing_word"),
                            SpellId::new("nat20_core", "spell.inflict_wounds"),
                        ],
                    ),
                    // Level 2
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.cleric",
                    ))),
                    // Level 3
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.cleric",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Subclass(SubclassId::new(
                        "nat20_core",
                        "subclass.cleric.life_domain",
                    ))),
                    LevelUpDecision::spells(
                        "choice.spells",
                        &ClassId::new("nat20_core", "class.cleric"),
                        &None,
                        vec![SpellId::new("nat20_core", "spell.hold_person")],
                    ),
                    // Level 4
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.cleric",
                    ))),
                    LevelUpDecision::single_choice(ChoiceItem::Feat(FeatId::new(
                        "nat20_core",
                        "feat.ability_score_improvement",
                    ))),
                    LevelUpDecision::AbilityScoreImprovement(HashMap::from([(Ability::Wisdom, 2)])),
                    // Level 5
                    LevelUpDecision::single_choice(ChoiceItem::Class(ClassId::new(
                        "nat20_core",
                        "class.cleric",
                    ))),
                    LevelUpDecision::spells(
                        "choice.spells",
                        &ClassId::new("nat20_core", "class.cleric"),
                        &None,
                        vec![
                            SpellId::new("nat20_core", "spell.revivify"),
                            SpellId::new("nat20_core", "spell.spirit_guardians"),
                        ],
                    ),
                ],
            }
        }
    }
}

pub mod engine {
    use crate::engine::{
        engine_state::EngineState,
        geometry::{WorldGeometry, WorldGeometrySource},
    };

    pub fn engine_state() -> EngineState {
        EngineState::new(
            WorldGeometry::try_from(WorldGeometrySource::Cached {
                identifier: "scenario_terrain".to_string(),
            })
            .unwrap(),
        )
    }
}
