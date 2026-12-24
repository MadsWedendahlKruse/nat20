use std::mem;

use hecs::{Entity, World};
use imgui::TabItemFlags;
use nat20_core::{
    components::{
        ability::Ability,
        id::{Name, SpellId},
        level::CharacterLevels,
        level_up::{ChoiceItem, ChoiceSpec, LevelUpPrompt},
        skill::Skill,
        spells::spellbook::SpellSource,
    },
    engine::{
        command::{CharacterCommand, Command},
        engine_state::EngineState,
    },
    registry::registry::SpellsRegistry,
    systems::{
        self,
        level_up::{
            draft::CharacterDraft,
            progress::{DecisionEdit, DecisionProgress, PromptProgress},
        },
    },
};
use strum::IntoEnumIterator;

use crate::{
    render::ui::{
        text::{TextKind, TextSegments, render_text_with_tooltip},
        utils::{
            ImguiRenderable, ImguiRenderableMutWithContext, ImguiRenderableWithContext,
            labels_max_width, render_button_disabled_conditionally, render_button_selectable,
            render_window_at_cursor,
        },
    },
    table_with_columns,
};

/// Renders a `CharacterDraft` and sends it as a `CharacterCommand::Create` or
/// `CharacterCommand::LevelUp` once it's finished
pub struct LevelUpWindow {
    mode: LevelUpMode,
    draft: CharacterDraft,
    level_up_complete: bool,
    /// imgui remembers the last selected tab, also across levels and windows, since
    /// their tabs have the same labels. Set at the start of a level to begin with the
    /// first one instead.
    select_first_tab: bool,
}

enum LevelUpMode {
    New,
    Existing,
}

impl LevelUpWindow {
    pub fn new(engine_state: &EngineState) -> Self {
        Self {
            mode: LevelUpMode::New,
            draft: CharacterDraft::new_character(engine_state.sandbox(), Name::new("Johnny Hero")),
            level_up_complete: false,
            select_first_tab: true,
        }
    }

    pub fn from_character(engine_state: &EngineState, character: Entity) -> Self {
        Self {
            mode: LevelUpMode::Existing,
            draft: CharacterDraft::from_character(engine_state, character),
            level_up_complete: false,
            select_first_tab: true,
        }
    }

    /// The character being leveled up, `None` if it's a new one
    pub fn existing_character(&self) -> Option<Entity> {
        match self.mode {
            LevelUpMode::New => None,
            LevelUpMode::Existing => Some(self.draft.character()),
        }
    }

    pub fn is_level_up_complete(&self) -> bool {
        self.level_up_complete
    }
}

impl ImguiRenderableMutWithContext<(&EngineState, &mut Vec<Command>)> for LevelUpWindow {
    fn render_mut_with_context(
        &mut self,
        ui: &imgui::Ui,
        (engine_state, commands): (&EngineState, &mut Vec<Command>),
    ) {
        // TODO: Kind of hacky
        if self.level_up_complete {
            return;
        }

        let mut name = self.draft.name();

        render_window_at_cursor(
            ui,
            &format!("Level Up - {}###LevelUp", name.to_string()),
            true,
            || {
                match self.mode {
                    LevelUpMode::New => {
                        ui.text("Name:");
                        if ui
                            .input_text("##", name.to_string_mut())
                            .enter_returns_true(true)
                            .build()
                        {
                            self.draft.set_name(name);
                        }
                    }

                    LevelUpMode::Existing => {
                        ui.text("Name:");
                        ui.text(name.to_string());
                    }
                }

                let world = &self.draft.engine_state().world;
                let character = self.draft.character();
                // render_species_if_present(ui, world, character);

                systems::helpers::get_component::<CharacterLevels>(world, character).render(ui);
                let gains = self.draft.gains();
                if !gains.is_empty() {
                    gains.render_with_context(ui, (world, character));
                }
                ui.separator();

                let mut edit = None;
                if let Some(tab_bar) = ui.tab_bar("CharacterTabs") {
                    let select_first_tab = mem::take(&mut self.select_first_tab);
                    for (i, prompt) in self.draft.prompts().iter().enumerate() {
                        let _style_tokens = prompt.decision().is_some().then(|| {
                            [
                                (imgui::StyleColor::Tab, [0.0, 0.6, 0.0, 1.0]),
                                (imgui::StyleColor::TabHovered, [0.0, 0.75, 0.0, 1.0]),
                                (imgui::StyleColor::TabSelected, [0.0, 0.75, 0.0, 1.0]),
                            ]
                            .iter()
                            .map(|(style, color)| ui.push_style_color(*style, *color))
                            .collect::<Vec<_>>()
                        });

                        let mut flags = TabItemFlags::empty();
                        flags.set(TabItemFlags::SET_SELECTED, select_first_tab && i == 0);

                        if let Some(tab) =
                            ui.tab_item_with_flags(prompt.prompt().to_string(), None, flags)
                        {
                            if let Some(prompt_edit) = render_prompt(ui, prompt, (world, character))
                            {
                                edit = Some((i, prompt_edit));
                            }
                            tab.end();
                        }
                    }
                    tab_bar.end();
                }

                if let Some((index, edit)) = edit {
                    self.draft.edit(index, edit);
                }

                let draft_incomplete = !self.draft.is_level_complete();
                let tooltip = "Please complete all required choices before proceeding.";

                ui.separator();

                match self.mode {
                    LevelUpMode::New => {
                        if render_button_disabled_conditionally(
                            ui,
                            "Level Up",
                            [200.0, 30.0],
                            draft_incomplete,
                            tooltip,
                        ) {
                            self.select_first_tab = self.draft.commit_level();
                        }

                        ui.separator();
                        if render_button_disabled_conditionally(
                            ui,
                            "Finish Character Creation",
                            [200.0, 30.0],
                            draft_incomplete,
                            tooltip,
                        ) && let Some(template) = self.draft.template()
                        {
                            commands
                                .push(Command::Character(CharacterCommand::Create { template }));
                            // TODO: Close the window?
                            self.level_up_complete = true;
                        }
                    }

                    LevelUpMode::Existing => {
                        // A fight can break out while the window is open
                        let in_combat =
                            systems::combat::is_in_combat(engine_state, self.draft.character());
                        if render_button_disabled_conditionally(
                            ui,
                            "Finish Level",
                            [200.0, 30.0],
                            draft_incomplete || in_combat,
                            if in_combat {
                                "You can't level up in combat. Your choices are kept until it's over."
                            } else {
                                tooltip
                            },
                        ) && let Some(decisions) = self.draft.decisions()
                        {
                            commands.push(Command::Character(CharacterCommand::LevelUp {
                                entity: self.draft.character(),
                                decisions,
                            }));
                            // TODO: Close the window?
                            self.level_up_complete = true;
                        }
                    }
                }
            },
        );
    }
}

fn spec_style(spec: &ChoiceSpec) -> ([f32; 2], usize) {
    match spec.id.as_str() {
        "choice.class" => ([200.0, 30.0], 4),
        _ => ([0.0, 0.0], 0), // Default style
    }
}

/// A button that's disabled while `edit` wouldn't change anything
fn edit_button(
    ui: &imgui::Ui,
    prompt: &PromptProgress,
    label: String,
    size: [f32; 2],
    edit: DecisionEdit,
) -> Option<DecisionEdit> {
    let _disabled = ui.begin_disabled(!prompt.can_apply(&edit));
    ui.button_with_size(label, size).then_some(edit)
}

fn edit_checkbox(
    ui: &imgui::Ui,
    prompt: &PromptProgress,
    label: String,
    checked: bool,
    edit: DecisionEdit,
) -> Option<DecisionEdit> {
    let _disabled = ui.begin_disabled(!prompt.can_apply(&edit));
    let mut checked = checked;
    ui.checkbox(label, &mut checked).then_some(edit)
}

fn spell_level(spell: &SpellId) -> u8 {
    SpellsRegistry::get(spell).map_or(0, |spell| spell.base_level())
}

fn spell_level_label(spell: &SpellId) -> String {
    match spell_level(spell) {
        0 => "Cantrip".to_string(),
        level => format!("Level {level}"),
    }
}

/// Spells come in no particular order
fn sorted_by_level(spells: &[SpellId]) -> Vec<&SpellId> {
    let mut spells: Vec<&SpellId> = spells.iter().collect();
    spells.sort_by_cached_key(|spell| (spell_level(spell), spell.to_string()));
    spells
}

/// The level of a spell, unless it's a cantrip
fn leveled_spell(option: &ChoiceItem) -> Option<u8> {
    let ChoiceItem::Spell(id, _) = option else {
        return None;
    };
    Some(spell_level(id)).filter(|level| *level > 0)
}

fn render_prompt(
    ui: &imgui::Ui,
    prompt: &PromptProgress,
    character: (&World, Entity),
) -> Option<DecisionEdit> {
    let mut edit = None;

    match (prompt.prompt(), prompt.progress()) {
        (LevelUpPrompt::Choice(spec), DecisionProgress::Choice(selected)) => {
            if spec.picks == 1 {
                ui.text("Select 1 item");
            } else {
                ui.text(format!(
                    "Select {} items ({}/{} selected)",
                    spec.picks,
                    selected.len(),
                    spec.picks
                ));
            }
            ui.separator();

            let (mut button_size, columns) = spec_style(spec);
            // TODO: If button size is [0.0, 0.0], calculate uniform size
            if (button_size, columns) == ([0.0, 0.0], 0) {
                button_size[0] =
                    labels_max_width(ui, spec.options.iter().map(|option| option.to_string()))
                        + 20.0;
            }

            let mut options: Vec<&ChoiceItem> = spec.options.iter().collect();
            // Spells come in no particular order. Everything else stays as it is.
            options.sort_by_cached_key(|option| match option {
                ChoiceItem::Spell(id, _) => Some((leveled_spell(option), id.to_string())),
                _ => None,
            });

            let mut previous_level = None;
            for (i, option) in options.into_iter().enumerate() {
                let level = leveled_spell(option);
                if level != previous_level
                    && let Some(level) = level
                {
                    ui.separator_with_text(format!("Level {level}"));
                }
                previous_level = level;

                if render_button_selectable(
                    ui,
                    option.to_string(),
                    button_size,
                    selected.contains(option),
                ) {
                    edit = Some(DecisionEdit::ToggleChoice(option.clone()));
                }
                // Money speaks for itself
                let has_tooltip =
                    !matches!(option, ChoiceItem::Equipment { items, .. } if items.is_empty());
                if has_tooltip && ui.is_item_hovered() {
                    ui.tooltip(|| option.render_with_context(ui, character));
                }

                if columns > 0 && (i + 1) % columns != 0 && i != spec.options.len() - 1 {
                    ui.same_line();
                }
            }
        }

        (
            LevelUpPrompt::AbilityScores { .. },
            DecisionProgress::AbilityScores {
                plus_2_bonus,
                plus_1_bonus,
                ..
            },
        ) => {
            ui.text(format!(
                "Remaining Budget: {}",
                prompt.remaining_points().unwrap_or(0)
            ));

            if ui.button("Clear##Abilities") {
                edit = Some(DecisionEdit::Clear);
            }

            ui.same_line();

            if ui.button("Recommended##Abilities") {
                edit = Some(DecisionEdit::Reset);
            }
            if ui.is_item_hovered() {
                ui.tooltip_text(
                    "Click to reset to recommended abilities for your class.\n\
                     This will clear any custom assignments.",
                );
            }

            if let Some(table) =
                table_with_columns!(ui, "Abilities", "Ability", "Score", "Mod", "+2", "+1",)
            {
                for ability in Ability::iter() {
                    ui.table_next_column();
                    ui.text(ability.to_string());

                    ui.table_next_column();
                    let score = prompt.ability_score(ability).unwrap_or(0);
                    edit = edit.or(render_score_stepper(ui, prompt, ability, score));

                    ui.table_next_column();
                    let modifier = (score as i8 - 10).div_euclid(2);
                    ui.text(format!("{:+}", modifier));

                    ui.table_next_column();
                    edit = edit.or(edit_checkbox(
                        ui,
                        prompt,
                        format!("##plus2_{}", ability),
                        *plus_2_bonus == Some(ability),
                        DecisionEdit::TogglePlusTwo(ability),
                    ));

                    ui.table_next_column();
                    edit = edit.or(edit_checkbox(
                        ui,
                        prompt,
                        format!("##plus1_{}", ability),
                        *plus_1_bonus == Some(ability),
                        DecisionEdit::TogglePlusOne(ability),
                    ));
                }

                table.end();
            }
        }

        (
            LevelUpPrompt::SkillProficiency {
                skills, choices, ..
            },
            DecisionProgress::SkillProficiency { selected, existing },
        ) => {
            ui.text(format!(
                "Select up to {} skills ({} selected):",
                choices,
                selected.len()
            ));

            if ui.button("Reset##Skills") {
                edit = Some(DecisionEdit::Clear);
            }

            if let Some(table) = table_with_columns!(ui, "Skills", "", "Skill", "") {
                for skill in Skill::iter() {
                    ui.table_next_column();
                    if let Some(proficiency) = existing.get(&skill) {
                        proficiency.render(ui);
                    }

                    ui.table_next_column();
                    ui.text(skill.to_string());

                    ui.table_next_column();
                    if !skills.contains(&skill) {
                        continue;
                    }

                    let already_proficient = existing.contains_key(&skill);
                    edit = edit.or(edit_checkbox(
                        ui,
                        prompt,
                        format!("##{}", skill),
                        selected.contains(&skill) || already_proficient,
                        DecisionEdit::ToggleSkill(skill),
                    ));

                    if already_proficient
                        && ui.is_item_hovered_with_flags(imgui::HoveredFlags::ALLOW_WHEN_DISABLED)
                    {
                        ui.tooltip(|| {
                            TextSegments::new(vec![
                                ("Already proficient in", TextKind::Normal),
                                (&format!("{}", skill), TextKind::Skill),
                            ])
                            .render(ui);
                        });
                    }
                }

                table.end();
            }
        }

        (
            LevelUpPrompt::AbilityScoreImprovement {
                feat, abilities, ..
            },
            DecisionProgress::AbilityScoreImprovement { .. },
        ) => {
            ui.separator_with_text(feat.to_string());

            ui.text(format!(
                "Remaining Points: {}",
                prompt.remaining_points().unwrap_or(0)
            ));

            if ui.button("Reset##ASI") {
                edit = Some(DecisionEdit::Clear);
            }

            if let Some(table) = table_with_columns!(ui, "Abilities", "Ability", "Score") {
                for ability in Ability::iter().filter(|ability| abilities.contains(ability)) {
                    ui.table_next_column();
                    ui.text(ability.to_string());

                    ui.table_next_column();
                    let score = prompt.ability_score(ability).unwrap_or(0);
                    edit = edit.or(render_score_stepper(ui, prompt, ability, score));
                }
                table.end();
            }
        }

        (
            LevelUpPrompt::ReplaceSpells {
                class,
                cantrips: max_cantrips,
                spells: max_spells,
            },
            DecisionProgress::ReplaceSpells {
                learned,
                learnable,
                replacements,
            },
        ) => {
            ui.text("You can replace some of your spells, but you don't have to.");

            if ui.button("Reset##ReplaceSpells") {
                edit = Some(DecisionEdit::Clear);
            }

            let source = SpellSource::Class(class.clone());
            let learnable = sorted_by_level(learnable);

            for (label, cantrips, max_replacements) in [
                ("Cantrips", true, max_cantrips),
                ("Prepared Spells", false, max_spells),
            ] {
                if *max_replacements == 0 {
                    continue;
                }
                let replaced = replacements
                    .iter()
                    .filter(|(old, _)| systems::spells::is_cantrip(old) == cantrips)
                    .count();
                ui.separator_with_text(format!("{label} ({replaced}/{max_replacements} replaced)"));

                if let Some(table) =
                    table_with_columns!(ui, label, "Level", "Spell", "Replace With")
                {
                    for old in sorted_by_level(learned)
                        .into_iter()
                        .filter(|spell| systems::spells::is_cantrip(spell) == cantrips)
                    {
                        ui.table_next_column();
                        ui.text(spell_level_label(old));

                        ui.table_next_column();
                        render_text_with_tooltip(ui, old, TextKind::Action, || {
                            ChoiceItem::Spell(old.clone(), source.clone())
                                .render_with_context(ui, character)
                        });

                        ui.table_next_column();
                        let new = replacements
                            .iter()
                            .find_map(|(replaced, new)| (replaced == old).then_some(new));
                        let options: Vec<&SpellId> = learnable
                            .iter()
                            .copied()
                            .filter(|option| {
                                Some(*option) == new
                                    || prompt.can_apply(&DecisionEdit::ReplaceSpell {
                                        old: old.clone(),
                                        new: Some((*option).clone()),
                                    })
                            })
                            .collect();

                        let disabled = ui.begin_disabled(options.is_empty());
                        ui.set_next_item_width(200.0);
                        let preview = new.map_or("Keep".to_string(), |new| new.to_string());
                        if let Some(combo) = ui.begin_combo(format!("##Replace{old}"), preview) {
                            edit = edit.or(render_replacement_options(
                                ui, old, new, &options, &source, character,
                            ));
                            combo.end();
                        }
                        // An open dropdown is a window of its own, so this has to wait until
                        // it has ended
                        disabled.end();

                        if options.is_empty()
                            && ui.is_item_hovered_with_flags(
                                imgui::HoveredFlags::ALLOW_WHEN_DISABLED,
                            )
                        {
                            ui.tooltip_text(if replaced >= *max_replacements as usize {
                                "You can't replace any more of these this level."
                            } else {
                                "There's nothing you could replace it with."
                            });
                        }
                    }
                    table.end();
                }
            }
        }

        (prompt, _) => {
            ui.text(format!("Mismatched progress type for {} prompt", prompt));
        }
    }

    edit
}

fn render_replacement_options(
    ui: &imgui::Ui,
    old: &SpellId,
    new: Option<&SpellId>,
    options: &[&SpellId],
    source: &SpellSource,
    character: (&World, Entity),
) -> Option<DecisionEdit> {
    let mut edit = None;
    let replace_with = |new: Option<&SpellId>| DecisionEdit::ReplaceSpell {
        old: old.clone(),
        new: new.cloned(),
    };

    if ui.selectable_config("Keep").selected(new.is_none()).build() {
        edit = Some(replace_with(None));
    }

    let mut previous_level = None;
    for option in options {
        let level = spell_level_label(option);
        if previous_level.as_ref() != Some(&level) {
            ui.separator_with_text(&level);
            previous_level = Some(level);
        }
        if ui
            .selectable_config(option.to_string())
            .selected(new == Some(*option))
            .build()
        {
            edit = Some(replace_with(Some(*option)));
        }
        if ui.is_item_hovered() {
            ui.tooltip(|| {
                ChoiceItem::Spell((*option).clone(), source.clone())
                    .render_with_context(ui, character)
            });
        }
    }

    edit
}

/// `- score +`, for point buy and Ability Score Improvements alike
fn render_score_stepper(
    ui: &imgui::Ui,
    prompt: &PromptProgress,
    ability: Ability,
    score: u8,
) -> Option<DecisionEdit> {
    let mut edit = None;

    ui.same_line();
    edit = edit.or(edit_button(
        ui,
        prompt,
        format!("-##{}", ability),
        [30.0, 0.0],
        DecisionEdit::DecreaseAbility(ability),
    ));

    ui.same_line();
    // Fixed width so the buttons don't move, e.g. " 8", "10", "14"
    ui.text(format!("{:^2}", score));

    ui.same_line();
    edit = edit.or(edit_button(
        ui,
        prompt,
        format!("+##{}", ability),
        [30.0, 0.0],
        DecisionEdit::IncreaseAbility(ability),
    ));

    edit
}

#[cfg(test)]
mod tests {
    use imgui::{Condition, MouseButton};
    use nat20_core::test_utils::scenario::Scenario;

    use crate::render::ui::utils::test_utils::{lock_imgui, windowless_imgui};

    use super::*;

    /// Clicks its way across the prompt, like a very determined player, since a dropdown
    /// only renders its contents while it's open
    #[test]
    fn spells_can_be_replaced_from_the_dropdowns() {
        let mut scenario = Scenario::new();
        scenario.spawn_hero("hero", "hero.warlock").level(2).spawn();
        let draft = CharacterDraft::from_character(&scenario.engine_state, scenario.entity("hero"));
        let character = (&draft.engine_state().world, draft.character());
        let prompt = draft
            .prompts()
            .iter()
            .find(|prompt| matches!(prompt.prompt(), LevelUpPrompt::ReplaceSpells { .. }))
            .unwrap();

        let _lock = lock_imgui();
        let mut imgui = windowless_imgui();
        let mut edits = Vec::new();
        let mut click = |position: [f32; 2]| {
            for mouse_down in [false, true, false] {
                let io = imgui.io_mut();
                io.add_mouse_pos_event(position);
                io.add_mouse_button_event(MouseButton::Left, mouse_down);

                let ui = imgui.new_frame();
                ui.window("Level Up")
                    .position([0.0, 0.0], Condition::Always)
                    .size([800.0, 400.0], Condition::Always)
                    .movable(false)
                    .build(|| edits.extend(render_prompt(ui, prompt, character)));
                imgui.render();
            }
        };
        for x in (0..800).step_by(50) {
            for y in (0..400).step_by(10) {
                let [x, y] = [x as f32, y as f32];
                click([x, y]);
                // Past "Keep" and the level, if that opened a dropdown
                click([x, y + 60.0]);
            }
        }

        assert!(
            edits
                .iter()
                .any(|edit| matches!(edit, DecisionEdit::ReplaceSpell { new: Some(_), .. })),
            "{edits:?}"
        );
    }
}
