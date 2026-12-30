use std::{ops::Deref, vec};

use hecs::{Entity, World};
use imgui::{MouseButton, TreeNodeFlags};
use nat20_core::{
    components::{
        ability::{Ability, AbilityScore, AbilityScoreMap},
        activity::ActivityState,
        d20::{D20CheckDC, D20CheckOutcome, D20CheckResult, RollMode},
        damage::{
            DamageComponent, DamageComponentMitigation, DamageComponentResult,
            DamageMitigationEffect, DamageMitigationResult, DamageResistances, DamageRoll,
            DamageRollResult, MitigationOperation,
        },
        effects::effect::{EffectInstance, EffectsMap},
        health::{hit_points::HitPoints, life_state::LifeState},
        id::{FeatId, Name, ResourceId, SpeciesId, SpellId, SubspeciesId},
        items::{
            equipment::{
                armor::{Armor, ArmorClass, ArmorDexterityBonus, ArmorType, Shield},
                loadout::Loadout,
                weapon::Weapon,
            },
            item::{Item, ItemRarity},
            money::MonetaryValue,
        },
        level::{ChallengeRating, CharacterLevels},
        modifier::{FlatModifiable, Modifiable, ModifierSource},
        proficiency::{Proficiency, ProficiencyLevel},
        resource::{ResourceAmount, ResourceAmountMap, ResourceBudgetKind, ResourceMap},
        saving_throw::{SavingThrowKind, SavingThrowSet},
        skill::{Skill, SkillSet},
        species::{CreatureSize, CreatureType},
        speed::EffectiveSpeed,
        spells::spellbook::Spellbook,
        time::{Lifetime, TimeDuration, TimeMode},
    },
    engine::engine_state::EngineState,
    registry::registry::{FeatsRegistry, rules},
    systems,
    systems::geometry::DisplacementTemplate,
};
use strum::IntoEnumIterator;
use uom::si::{length::meter, mass::kilogram};

use crate::{
    render::{
        common::{colors::Color, utils::Renderable},
        ui::{
            modifier::{ModifierRenderMode, modifiers_to_string},
            text::{TextKind, TextSegment, TextSegments, item_rarity_color},
            utils::{
                ImguiRenderable, ImguiRenderableMutWithContext, ImguiRenderableWithContext,
                ProgressBarColor, render_progress_bar, roman_numeral, signed_value,
            },
        },
    },
    state::gui_state::GuiState,
    table_with_columns,
};

impl ImguiRenderable for Name {
    fn render(&self, ui: &imgui::Ui) {
        ui.text(self.as_str());
    }
}

impl ImguiRenderable for CharacterLevels {
    fn render(&self, ui: &imgui::Ui) {
        let mut class_strings = Vec::new();
        for (class_id, level_progression) in self.all_classes() {
            let level = level_progression.level();
            let class_str = if let Some(subclass_id) = level_progression.subclass() {
                format!("Level {} {}", level, subclass_id)
            } else {
                format!("Level {} {}", level, class_id)
            };
            class_strings.push(class_str);
        }
        let all_classes = class_strings.join(", ");
        ui.text(all_classes);
    }
}

impl ImguiRenderableWithContext<bool> for CharacterLevels {
    fn render_with_context(&self, ui: &imgui::Ui, render_xp: bool) {
        self.render(ui);

        if render_xp {
            // Only render the XP from level n to n+1
            let xp_current_level = rules()
                .experience_per_level
                .get(&(self.total_level()))
                .copied()
                .unwrap_or(0);
            let xp_next_level = self.experience_for_next_level().unwrap_or(u32::MAX);
            let xp_progress = self.experience() - xp_current_level;
            let xp_total_needed = xp_next_level - xp_current_level;

            render_progress_bar(
                ui,
                xp_progress,
                xp_total_needed,
                None,
                xp_progress as f32 / xp_total_needed as f32,
                150.0,
                "XP",
                None,
                Some(ProgressBarColor {
                    color_full: [0.5, 0.0, 1.0, 1.0],
                    color_empty: [0.5, 0.0, 1.0, 1.0],
                    color_full_bg: [0.25, 0.0, 0.5, 1.0],
                    color_empty_bg: [0.25, 0.0, 0.5, 1.0],
                }),
            );

            if ui.is_item_hovered() {
                ui.tooltip(|| {
                    ui.separator_with_text("Experience");
                    ui.text(format!("Total XP: {}", self.experience()));
                    ui.text(format!(
                        "Total XP required for next level: {}",
                        xp_next_level
                    ));
                    ui.text(format!(
                        "Progress to next level: {}/{} ({:.2}%)",
                        xp_progress,
                        xp_total_needed,
                        xp_progress as f32 / xp_total_needed as f32 * 100.0
                    ));
                });
            }
        }
    }
}

impl ImguiRenderable for ChallengeRating {
    fn render(&self, ui: &imgui::Ui) {
        // TODO: Not sure if we should write level or challenge rating
        ui.text(format!("Challenge Rating {}", self));
    }
}

// TODO: Store all colors in one place?
pub static FULL_HEALTH_COLOR: [f32; 4] = [0.0, 0.7, 0.0, 1.0];
pub static FULL_HEALTH_BG_COLOR: [f32; 4] = [0.0, 0.2, 0.0, 1.0];
pub static LOW_HEALTH_COLOR: [f32; 4] = [0.7, 0.0, 0.0, 1.0];
pub static LOW_HEALTH_BG_COLOR: [f32; 4] = [0.2, 0.0, 0.0, 1.0];

impl ImguiRenderable for HitPoints {
    fn render(&self, ui: &imgui::Ui) {
        render_progress_bar(
            ui,
            self.current(),
            self.max(),
            self.temp().map(|temp| temp.amount()),
            self.current() as f32 / self.max() as f32,
            150.0,
            "HP",
            None,
            Some(ProgressBarColor {
                color_full: FULL_HEALTH_COLOR,
                color_empty: LOW_HEALTH_COLOR,
                color_full_bg: FULL_HEALTH_BG_COLOR,
                color_empty_bg: LOW_HEALTH_BG_COLOR,
            }),
        );
    }
}

impl ImguiRenderable for LifeState {
    fn render(&self, ui: &imgui::Ui) {
        match self {
            LifeState::Normal => {}
            LifeState::Unconscious(death_saving_throws) => {
                // Render something like [++|-] where + is a success and - is a failure
                let mut segments = Vec::new();
                segments.push(("Unconscious: ".to_string(), TextKind::Details));
                segments.push(("[".to_string(), TextKind::Details));
                segments.push((
                    "+".repeat(death_saving_throws.successes() as usize)
                        .to_string(),
                    TextKind::Green,
                ));
                segments.push(("|".to_string(), TextKind::Details));
                segments.push((
                    "-".repeat(death_saving_throws.failures() as usize)
                        .to_string(),
                    TextKind::Red,
                ));
                segments.push(("]".to_string(), TextKind::Details));
                TextSegments::new(segments).render(ui);
            }
            _ => {
                TextSegment::new(format!("{:?}", self), TextKind::Details).render(ui);
            }
        }
    }
}

fn proficiency_icon(proficiency: &ProficiencyLevel) -> &'static str {
    match proficiency {
        ProficiencyLevel::Half => "½",
        ProficiencyLevel::Proficient => "*",
        ProficiencyLevel::Expertise => "**",
    }
}

impl ImguiRenderableWithContext<&str> for Proficiency {
    fn render_with_context(&self, ui: &imgui::Ui, context: &str) {
        let level = self.level();
        ui.text(proficiency_icon(level));
        if ui.is_item_hovered() {
            ui.tooltip(|| {
                let mut segments = vec![
                    (format!("{}", level), TextKind::Normal),
                    (format!("({})", self.source()), TextKind::Details),
                ];
                if !context.is_empty() {
                    segments.push((context.to_string(), TextKind::Details));
                }
                TextSegments::new(segments).render(ui);
            });
        }
    }
}

impl ImguiRenderable for Proficiency {
    fn render(&self, ui: &imgui::Ui) {
        self.render_with_context(ui, "");
    }
}

impl ImguiRenderable for AbilityScore {
    fn render(&self, ui: &imgui::Ui) {
        ui.separator_with_text(self.ability.to_string());

        let modifier = self.ability_modifier().total();
        TextSegments::new(vec![
            (format!("Total: {}", self.total()), TextKind::Normal),
            (
                format!("(Modifier: {})", signed_value(&modifier)),
                TextKind::Details,
            ),
        ])
        .render(ui);

        ui.indent();
        TextSegments::new(vec![
            (self.base.to_string(), TextKind::Normal),
            ("Base".to_string(), TextKind::Details),
        ])
        .render(ui);
        ui.unindent();

        self.modifiers()
            .render_with_context(ui, ModifierRenderMode::List(true));
    }
}

impl ImguiRenderableWithContext<(&EngineState, Entity)> for AbilityScoreMap {
    fn render_with_context(&self, ui: &imgui::Ui, (engine_state, entity): (&EngineState, Entity)) {
        ui.separator_with_text("Abilities");

        let saving_throws =
            systems::helpers::get_component::<SavingThrowSet>(&engine_state.world, entity);

        let style = ui.push_style_var(imgui::StyleVar::ButtonTextAlign([0.5, 0.5]));
        for (i, ability) in Ability::iter().enumerate() {
            let ability_score = self.get(&ability);
            let saving_throw_kind = SavingThrowKind::Ability(ability);
            let saving_throw_proficiency = saving_throws.get(&saving_throw_kind).proficiency();

            if i > 0 {
                ui.same_line();
            }
            ui.button_with_size(
                format!("{}\n{}", ability.acronym(), ability_score.total()),
                [30.0, 30.0],
            );
            if ui.is_item_hovered() {
                ui.tooltip(|| {
                    ability_score.render(ui);

                    ui.separator_with_text("Saving Throw");

                    if let Some(saving_throw_proficiency) = saving_throw_proficiency {
                        TextSegments::new(vec![
                            (
                                format!("{}", saving_throw_proficiency.level()),
                                TextKind::Normal,
                            ),
                            (
                                format!("({})", saving_throw_proficiency.source()),
                                TextKind::Details,
                            ),
                        ])
                        .render(ui);
                    }
                    let result = saving_throws.check(&saving_throw_kind, engine_state, entity);
                    let modifiers = &result.check.modifiers();
                    let range = modifiers.range();
                    ui.text(format!("Bonus: {}", range));
                    modifiers.render_with_context(ui, ModifierRenderMode::List(true));
                });
            }
        }
        style.pop();
    }
}

impl ImguiRenderableWithContext<(&EngineState, Entity)> for SkillSet {
    fn render_with_context(&self, ui: &imgui::Ui, (engine_state, entity): (&EngineState, Entity)) {
        // Empty column is for proficiency
        if let Some(table) = table_with_columns!(ui, "Skills", "", "Skill", "Bonus") {
            // Skills are ordered by ability, so if the ability changes, we can
            // render a separator. Since the first skill is Athletics, we just
            // have to start with anything other than Strength.
            let mut prev_ability = Ability::Charisma;

            for skill in Skill::iter() {
                let ability = skill.ability();

                // If the ability has changed, render a separator
                if ability != prev_ability {
                    ui.table_next_row_with_flags(imgui::TableRowFlags::empty());
                    ui.table_next_column();
                    ui.table_next_column();

                    let label = format!("{}", ability);
                    ui.text_colored([0.7, 0.7, 0.7, 1.0], &label);
                    prev_ability = ability;

                    ui.table_next_column();
                }

                // Proficiency column
                ui.table_next_column();
                if let Some(proficiency) = self.get(&skill).proficiency() {
                    proficiency.render(ui);
                }
                // Skill name
                ui.table_next_column();
                ui.text(skill.to_string());
                // Bonus column
                ui.table_next_column();
                // TODO: Avoid doing an actual skill check here every time
                let result = self.check(&skill, engine_state, entity);
                result
                    .modifiers()
                    .render_with_context(ui, ModifierRenderMode::Hoverable);
            }

            table.end();
        }
    }
}

static EMPTY_RESOURCE_ICON: &str = "X"; // Placeholder for empty resource icon
static FILLED_RESOURCE_ICON: &str = "O"; // Placeholder for filled resource icon

impl ImguiRenderable for ResourceMap {
    fn render(&self, ui: &imgui::Ui) {
        // Split resources into flat and tiered
        let flat_resources: Vec<(&ResourceId, &ResourceBudgetKind)> = self
            .iter()
            .filter(|(_, r)| matches!(r, ResourceBudgetKind::Flat(_)))
            .collect();
        let tiered_resources: Vec<(&ResourceId, &ResourceBudgetKind)> = self
            .iter()
            .filter(|(_, r)| matches!(r, ResourceBudgetKind::Tiered { .. }))
            .collect();

        if let Some(table) = table_with_columns!(ui, "Resources", "Resource", "Count", "Recharge") {
            for (resource_id, resource) in flat_resources.iter() {
                // Resource ID column
                ui.table_next_column();
                if let Some(sources) = self.is_resource_disabled(resource_id) {
                    TextSegment::new(resource_id.to_string(), TextKind::Red).render(ui);

                    if ui.is_item_hovered() {
                        ui.tooltip(|| {
                            TextSegments::new(vec![
                                ("Disabled by:".to_string(), TextKind::Normal),
                                (
                                    sources
                                        .iter()
                                        .map(|s| s.to_string())
                                        .collect::<Vec<_>>()
                                        .join(", "),
                                    TextKind::Details,
                                ),
                            ])
                            .render(ui);
                        });
                    }
                } else {
                    ui.text(resource_id.to_string());
                }

                // Resource count column
                ui.table_next_column();
                match resource {
                    ResourceBudgetKind::Flat(budget) => {
                        ui.text(format!(
                            "{}/{}",
                            budget.current_uses(),
                            budget.max_uses_total()
                        ));

                        if ui.is_item_hovered() {
                            ui.tooltip(|| {
                                budget
                                    .max_uses()
                                    .render_with_context(ui, ModifierRenderMode::List(false));
                            });
                        }
                    }
                    _ => {
                        ui.text("Expected ResourceKind::Flat");
                    }
                }
                // let mut text = String::new();
                // for i in (0..max).rev() {
                //     if i < current {
                //         text.push_str(FILLED_RESOURCE_ICON);
                //     } else {
                //         text.push_str(EMPTY_RESOURCE_ICON);
                //     }
                // }
                // ui.text(text);
                // Recharge column
                ui.table_next_column();
                ui.text(format!(
                    "{}",
                    systems::resources::recharge_rule(resource_id)
                ));
            }
            table.end();
        }

        for (resource_id, resource) in tiered_resources {
            ui.separator_with_text(resource_id.to_string());
            if let Some(table) = table_with_columns!(ui, resource_id.to_string(), "Level", "Slots")
            {
                match resource {
                    ResourceBudgetKind::Tiered(budgets) => {
                        for (tier, budget) in budgets {
                            // Level column
                            ui.table_next_column();
                            ui.text(roman_numeral(*tier));
                            // Current uses column
                            ui.table_next_column();
                            ui.text(format!(
                                "{}/{}",
                                budget.current_uses(),
                                budget.max_uses_total()
                            ));
                        }
                    }
                    _ => {
                        ui.text("Expected ResourceKind::Tiered");
                    }
                }
                table.end();
            }
        }
    }
}

#[derive(Debug)]
enum SpellbookUiAction {
    Prepare(SpellId),
    Unprepare(SpellId),
}

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
enum RenderMode {
    ReadOnly,
    Editable,
}

fn render_spellbook_ui(
    ui: &imgui::Ui,
    spellbook: &Spellbook,
    _resources: &ResourceMap,
    _mode: RenderMode,
) -> Vec<SpellbookUiAction> {
    let actions = Vec::new();

    ui.text(format!("{:#?}", spellbook));

    // if spellbook.is_empty() {
    //     ui.text("No spells known.");
    //     return actions;
    // }

    // // --- Cantrips ---
    // ui.separator_with_text("Cantrips");
    // for spell_id in spellbook.all_spells() {
    //     let spell = SpellsRegistry::get(spell_id).unwrap();
    //     if spell.is_cantrip() {
    //         let _disabled = match mode {
    //             RenderMode::ReadOnly => Some(ui.begin_disabled(true)),
    //             RenderMode::Editable => None,
    //         };
    //         if ui.button(spell_id.to_string()) {
    //             // (e.g. open inspector) -> if you later add an inspect action, push it here.
    //         }
    //     }
    // }

    // // --- Prepared Spells ---
    // ui.separator_with_text("Prepared Spells");
    // let prepared_spells: HashSet<SpellId> = spellbook.prepared_spells().clone();
    // let mut rendered = 0;
    // for spell_id in &prepared_spells {
    //     let spell = SpellsRegistry::get(spell_id).unwrap();
    //     let label = format!("{} ({})", spell_id, roman_numeral(spell.base_level()));

    //     let _disabled = match mode {
    //         RenderMode::ReadOnly => Some(ui.begin_disabled(true)),
    //         RenderMode::Editable => None,
    //     };
    //     if ui.button(label) {
    //         if matches!(mode, RenderMode::Editable) {
    //             actions.push(SpellbookUiAction::Unprepare(spell_id.clone()));
    //         }
    //     }
    //     rendered += 1;
    // }
    // for i in rendered..spellbook.max_prepared_spells() {
    //     render_empty_button(ui, &format!("Empty##{}", i));
    // }

    // // --- All Spells ---
    // ui.separator_with_text("All Spells");

    // if let Some(table) = table_with_columns!(ui, "Spells", "Level", "Spells", "Slots") {
    //     // group by level
    //     let mut spells_by_level: HashMap<u8, Vec<&SpellId>> = HashMap::new();
    //     let all_spells = spellbook.all_spells().clone();
    //     for spell_id in &all_spells {
    //         let spell = SpellsRegistry::get(spell_id).unwrap();
    //         spells_by_level
    //             .entry(spell.base_level())
    //             .or_default()
    //             .push(spell_id);
    //     }
    //     let max_level = spells_by_level.keys().max().cloned().unwrap_or(0);

    //     let slots = resources
    //         .get(&ResourceId::new("nat20_core", "resource.spell_slot"))
    //         .and_then(|r| match r {
    //             ResourceBudgetKind::Tiered(budgets) => Some(budgets),
    //             _ => panic!("Expected ResourceKind::Tiered for SPELL_SLOT"),
    //         })
    //         .unwrap();

    //     for level in 1..=max_level {
    //         // Level
    //         ui.table_next_column();
    //         ui.text(roman_numeral(level));

    //         // Spells
    //         ui.table_next_column();
    //         if let Some(spells) = spells_by_level.get(&level) {
    //             for spell_id in spells {
    //                 let label = spell_id.to_string();
    //                 let is_prepared = spellbook.is_spell_prepared(spell_id);

    //                 let prepared_style = is_prepared.then(|| {
    //                     ui.push_style_color(imgui::StyleColor::Button, SELECTED_BUTTON_COLOR)
    //                 });
    //                 let _disabled = match mode {
    //                     RenderMode::ReadOnly => Some(ui.begin_disabled(true)),
    //                     RenderMode::Editable => None,
    //                 };

    //                 if ui.button(label) {
    //                     if matches!(mode, RenderMode::Editable) {
    //                         actions.push(SpellbookUiAction::Prepare((*spell_id).clone()));
    //                     }
    //                 }

    //                 if let Some(s) = prepared_style {
    //                     s.pop();
    //                 }
    //                 ui.same_line();
    //             }
    //         }

    //         // Slots
    //         ui.table_next_column();
    //         if let Some(budget) = slots.get(&level) {
    //             ui.text(format!("{}/{}", budget.current_uses, budget.max_uses));
    //         } else {
    //             ui.text("0/0");
    //         }
    //     }
    //     table.end();
    // }

    actions
}

impl ImguiRenderableWithContext<&ResourceMap> for Spellbook {
    fn render_with_context(&self, ui: &imgui::Ui, resources: &ResourceMap) {
        // Read-only: render and ignore any clicks (they’re disabled anyway)
        let _ = render_spellbook_ui(ui, self, resources, RenderMode::ReadOnly);
    }
}

impl ImguiRenderableMutWithContext<&ResourceMap> for Spellbook {
    fn render_mut_with_context(&mut self, ui: &imgui::Ui, resources: &ResourceMap) {
        // Mutable: render, then apply the collected intents
        let _actions = render_spellbook_ui(ui, self, resources, RenderMode::Editable);
        // for a in actions {
        //     match a {
        //         SpellbookUiAction::Prepare(id) => self.prepare_spell(&id),
        //         SpellbookUiAction::Unprepare(id) => self.unprepare_spell(&id),
        //     };
        // }
    }
}

pub fn render_effect(ui: &imgui::Ui, effect: &EffectInstance, all_effects: &EffectsMap) {
    let _root_id = ui.push_id(effect.effect_id.to_string());

    // Render every frame in case it has been opened
    ui.popup("effect_tooltip_debug", || {
        let debug_text = format!("{:#?}", effect);
        let size = ui.calc_text_size(&debug_text);
        ui.child_window("Effect Debug Info")
            .size([size[0] + 10.0, f32::min(size[1], 400.0)])
            .build(|| {
                ui.text(debug_text);
            });
    });

    if effect.children.is_empty() {
        ui.text(effect.effect_id.to_string());
        if ui.is_item_hovered() {
            render_effect_tooltip(ui, effect);
        }
        return;
    }

    ui.tree_node_config(effect.effect_id.to_string())
        .flags(TreeNodeFlags::empty())
        .build(|| {
            for effect_id in &effect.children {
                if let Some(child_effect) = all_effects.get(effect_id) {
                    render_effect(ui, child_effect, all_effects);
                }
            }
        });

    if ui.is_item_hovered() {
        render_effect_tooltip(ui, effect);
    }
}

fn render_effect_tooltip(ui: &imgui::Ui, effect: &EffectInstance) {
    if ui.is_mouse_clicked(MouseButton::Right) {
        ui.open_popup("effect_tooltip_debug");
    }

    ui.tooltip(|| {
        ui.separator_with_text(effect.effect_id.to_string());
        TextSegment::new(effect.effect().description.as_str(), TextKind::Details)
            .wrap_text(true)
            .render(ui);
    });
}

impl ImguiRenderableWithContext<(&World, &TimeMode)> for EffectsMap {
    fn render_with_context(&self, ui: &imgui::Ui, (world, time_mode): (&World, &TimeMode)) {
        let (permanent_effects, temporary_effects): (Vec<&EffectInstance>, Vec<&EffectInstance>) =
            self.values().partition(|e| e.is_permanent());

        ui.separator_with_text("Conditions");
        if let Some(table) = table_with_columns!(ui, "Conditions", "Effect", "Source", "Duration") {
            for effect in &temporary_effects {
                if effect.parent.is_some() {
                    // Skip child effects; they will be rendered under their parent
                    continue;
                }

                // Effect ID column
                ui.table_next_column();
                render_effect(ui, effect, self);
                // Source column
                ui.table_next_column();
                ui.text(effect.source.to_string());
                // Duration column
                ui.table_next_column();
                effect.lifetime.render_with_context(ui, (world, time_mode));
            }
            table.end();
        }

        ui.separator_with_text("Permanent Effects");
        if let Some(table) = table_with_columns!(ui, "Permanent Effects", "Effect", "Source") {
            for effect in &permanent_effects {
                if effect.parent.is_some() {
                    // Skip child effects; they will be rendered under their parent
                    continue;
                }

                // Effect ID column
                ui.table_next_column();
                render_effect(ui, effect, self);
                // Source column
                ui.table_next_column();
                ui.text(effect.source.to_string());
            }
            table.end();
        }
    }
}

impl ImguiRenderable for Vec<FeatId> {
    fn render(&self, ui: &imgui::Ui) {
        if let Some(table) = table_with_columns!(ui, "Feats", "Feat") {
            for feat in self {
                ui.table_next_column();
                ui.text(feat.to_string());
                if ui.is_item_hovered() {
                    ui.tooltip(|| {
                        let feat = FeatsRegistry::get(feat).unwrap();
                        ui.separator_with_text(feat.id().to_string());
                        TextSegment::new(feat.description(), TextKind::Details)
                            .wrap_text(true)
                            .render(ui);
                    });
                }
            }
            table.end();
        }
    }
}

impl ImguiRenderable for MonetaryValue {
    fn render(&self, ui: &imgui::Ui) {
        ui.text(self.to_string());
    }
}

fn render_item_misc(ui: &imgui::Ui, item: &Item) {
    ui.text_colored([0.7, 0.7, 0.7, 1.0], &item.description);
    // Fake right-aligned text for weight and value
    let text = format!("{:.2} kg, {}", item.weight.get::<kilogram>(), item.value);
    let text_width = ui.calc_text_size(&text)[0];
    let available_width = ui.content_region_avail()[0];
    ui.set_cursor_pos([available_width - text_width, ui.cursor_pos()[1] + 10.0]);
    ui.text(text);
}

fn render_item_name(ui: &imgui::Ui, item: &Item) {
    let token = ui.push_style_color(imgui::StyleColor::Text, item_rarity_color(&item.rarity));
    ui.separator_with_text(&item.name);
    token.pop();
}

impl ImguiRenderableWithContext<(&World, Entity)> for Weapon {
    fn render_with_context(&self, ui: &imgui::Ui, context: (&World, Entity)) {
        let (world, entity) = context;
        render_item_name(ui, self.item());
        self.item().rarity.render(ui);
        let damage_roll = self.damage_roll(
            systems::helpers::get_component::<AbilityScoreMap>(world, entity).deref(),
            systems::helpers::get_component::<Loadout>(world, entity)
                .is_wielding_weapon_with_both_hands(self.kind()),
        );
        damage_roll.render(ui);
        ui.separator();
        ui.text(format!("{}", self.category()));
        for property in self.properties() {
            ui.text(format!("{}", property));
        }
        ui.separator();
        render_item_misc(ui, self.item());
    }
}

impl ImguiRenderableWithContext<(&World, Entity)> for Armor {
    fn render_with_context(&self, ui: &imgui::Ui, context: (&World, Entity)) {
        let (world, entity) = context;
        render_item_name(ui, &self.item);
        self.item.rarity.render(ui);
        self.armor_type.render(ui);
        let armor_class = self
            .armor_class(systems::helpers::get_component::<AbilityScoreMap>(world, entity).deref());
        armor_class.render(ui);
        ui.same_line();
        ui.text("Armor Class");
        ui.separator();
        armor_class.dexterity_bonus.render(ui);
        if armor_class.dexterity_bonus != ArmorDexterityBonus::Unlimited {
            ui.indent();
            TextSegment::new(format!("({} Armor)", self.armor_type), TextKind::Details).render(ui);
            ui.unindent();
            ui.separator();
        }
        render_item_misc(ui, &self.item);
    }
}

impl ImguiRenderable for Shield {
    fn render(&self, ui: &imgui::Ui) {
        render_item_name(ui, &self.item);
        self.item.rarity.render(ui);
        ui.text(format!("+{} Armor Class", self.armor_class_bonus));
        ui.separator();
        render_item_misc(ui, &self.item);
    }
}

impl ImguiRenderable for ArmorDexterityBonus {
    fn render(&self, ui: &imgui::Ui) {
        if self != &ArmorDexterityBonus::Unlimited {
            ui.indent();
            let max_dexterity_bonus = self.max_bonus();
            if max_dexterity_bonus == 0 {
                TextSegments::new(vec![
                    ("No Armor Class bonus from", TextKind::Details),
                    ("Dexterity", TextKind::Ability),
                ])
                .render(ui);
            } else {
                TextSegments::new(vec![
                    ("Armor Class bonus from", TextKind::Details),
                    ("Dexterity", TextKind::Ability),
                    (
                        format!("is limited to {}", max_dexterity_bonus).as_str(),
                        TextKind::Details,
                    ),
                ])
                .render(ui);
            }
            ui.unindent();
        }
    }
}

impl ImguiRenderable for ArmorType {
    fn render(&self, ui: &imgui::Ui) {
        let mut segments = vec![(self.to_string(), TextKind::Details)];
        if self != &ArmorType::Clothing {
            segments.push(("Armor".to_string(), TextKind::Details));
        }
        TextSegments::new(segments).render(ui);
    }
}

impl ImguiRenderable for ItemRarity {
    fn render(&self, ui: &imgui::Ui) {
        // TextSegment::new(self.to_string(), TextKind::Item(self.clone())).render(ui);
        TextSegment::new(self.to_string(), TextKind::Details).render(ui);
    }
}

impl ImguiRenderable for ArmorClass {
    fn render(&self, ui: &imgui::Ui) {
        ui.text(format!("{}", self.total()));
        if ui.is_item_hovered() {
            ui.tooltip(|| {
                ui.text(format!("Total AC: {}", self.total()));
                self.dexterity_bonus.render(ui);
                self.modifiers()
                    .render_with_context(ui, ModifierRenderMode::List(true));
            });
        }
    }
}

impl ImguiRenderable for DamageComponent {
    fn render(&self, ui: &imgui::Ui) {
        TextSegment::new(
            format!(
                "{} {}",
                modifiers_to_string(self.modifiers()),
                self.damage_type
            ),
            TextKind::Damage(self.damage_type),
        )
        .render(ui);
    }
}

impl ImguiRenderable for DamageRoll {
    fn render(&self, ui: &imgui::Ui) {
        let min_max_rolls = self.min_max_rolls();
        let min_damage = min_max_rolls
            .iter()
            .map(|(min_roll, _, _)| min_roll)
            .sum::<i32>();
        let max_damage = min_max_rolls
            .iter()
            .map(|(_, max_roll, _)| max_roll)
            .sum::<i32>();
        ui.text(format!("{}-{} Damage", min_damage, max_damage));

        for component in &self.components {
            ui.indent();
            component.render(ui);
            ui.unindent();
        }
    }
}

impl ImguiRenderable for DamageComponentResult {
    fn render(&self, ui: &imgui::Ui) {
        TextSegments::new(vec![
            (
                format!("{} {}", self.result.total(), self.damage_type),
                TextKind::Damage(self.damage_type),
            ),
            (
                format!("({})", modifiers_to_string(&self.result)),
                TextKind::Details,
            ),
        ])
        .render(ui);
    }
}

impl ImguiRenderable for DamageRollResult {
    fn render(&self, ui: &imgui::Ui) {
        for (i, component) in self.components.iter().enumerate() {
            if i > 0 {
                ui.same_line();
                ui.text("+");
                ui.same_line();
            }
            component.render(ui);
        }
        ui.same_line();
        ui.text(format!("= {}", self.total));
    }
}

impl ImguiRenderable for D20CheckResult {
    fn render(&self, ui: &imgui::Ui) {
        let mut segments = vec![
            (self.selected_roll.to_string(), TextKind::Normal),
            ("(1d20)".to_string(), TextKind::Details),
        ];
        if self.advantage_tracker().roll_mode() != RollMode::Normal {
            segments.push((
                format!(
                    "({}, {}, {:?})",
                    self.rolls[0],
                    self.rolls[1],
                    self.advantage_tracker().roll_mode()
                ),
                TextKind::Details,
            ));
        }
        match self.outcome {
            Some(D20CheckOutcome::CriticalSuccess) => {
                segments.push(("(Critical Success!)".to_string(), TextKind::Green));
            }
            Some(D20CheckOutcome::CriticalFailure) => {
                segments.push(("(Critical Failure!)".to_string(), TextKind::Red));
            }
            _ => { /* No outcome to render */ }
        }
        TextSegments::new(segments).render(ui);
        if !self.modifiers().is_empty() {
            ui.same_line();
            self.modifiers()
                .render_with_context(ui, ModifierRenderMode::Line);
        }
        ui.same_line();
        ui.text(format!("= {}", self.total()));
    }
}

impl ImguiRenderable for DamageComponentMitigation {
    fn render(&self, ui: &imgui::Ui) {
        let text_kind = TextKind::Damage(self.damage_type);

        if self.original.total() == self.after_mods {
            // No mitigation applied
            TextSegment::new(
                format!("{} {}", self.original.total(), self.damage_type),
                text_kind,
            )
            .render(ui);
            return;
        }

        let mut amount = self.original.total().to_string();
        for modifier in &self.modifiers {
            let explanation = match modifier.operation {
                MitigationOperation::FlatReduction(_) => format!("{}", modifier.source),
                _ => format!("{:?}", modifier.operation),
            };
            amount = format!("({} {} ({}))", amount, modifier.operation, explanation);
        }
        TextSegments::new(vec![
            (
                format!("{} {}", self.after_mods, self.damage_type),
                text_kind,
            ),
            (amount, TextKind::Details),
        ])
        .render(ui);
    }
}

impl ImguiRenderableWithContext<(&str, &Option<D20CheckResult>)> for DamageComponentMitigation {
    fn render_with_context(
        &self,
        ui: &imgui::Ui,
        (target_name, attack_roll): (&str, &Option<D20CheckResult>),
    ) {
        let mut segments = vec![
            (target_name.to_string(), TextKind::Target),
            ("was hit for".to_string(), TextKind::Normal),
            (
                format!("{} {} damage", self.after_mods, self.damage_type),
                TextKind::Damage(self.damage_type),
            ),
        ];
        if let Some(attack_roll) = attack_roll
            && matches!(attack_roll.outcome, Some(D20CheckOutcome::CriticalSuccess))
        {
            segments.push(("(Critical Hit!)".to_string(), TextKind::Details));
        }
        TextSegments::new(segments).render(ui);
    }
}

impl ImguiRenderableWithContext<(&str, &str, Option<D20CheckResult>)>
    for Option<DamageMitigationResult>
{
    fn render_with_context(
        &self,
        ui: &imgui::Ui,
        (target_name, no_damage_text, attack_roll): (&str, &str, Option<D20CheckResult>),
    ) {
        ui.group(|| match self {
            // Some damage was taken
            Some(result) => {
                for component in &result.components {
                    component.render_with_context(ui, (target_name, &attack_roll));
                }
            }
            // No damage was taken
            None => {
                let mut segments = vec![
                    (target_name.to_string(), TextKind::Target),
                    (no_damage_text.to_string(), TextKind::Normal),
                ];
                if let Some(attack_roll) = attack_roll
                    && matches!(attack_roll.outcome, Some(D20CheckOutcome::CriticalFailure))
                {
                    segments.push(("(Critical Miss!)".to_string(), TextKind::Details));
                }
                TextSegments::new(segments).render(ui);
            }
        });
    }
}

impl ImguiRenderable for DamageMitigationResult {
    fn render(&self, ui: &imgui::Ui) {
        for (i, component) in self.components.iter().enumerate() {
            if i > 0 {
                ui.same_line();
                ui.text("+");
                ui.same_line();
            }
            component.render(ui);
        }
        ui.same_line();
        ui.text(format!("= {}", self.total));
    }
}

pub fn new_life_state_text(
    entity: &str,
    new_state: &LifeState,
    actor: Option<&str>,
) -> Vec<(String, TextKind)> {
    let entity_component = (entity.to_string(), TextKind::Target);
    let actor_component = actor.map(|a| (a.to_string(), TextKind::Actor));

    match new_state {
        LifeState::Normal => {
            if let Some(actor_component) = actor_component {
                vec![
                    entity_component,
                    ("was revived by".to_string(), TextKind::Normal),
                    actor_component,
                ]
            } else {
                vec![
                    entity_component,
                    ("was revived".to_string(), TextKind::Normal),
                ]
            }
        }

        LifeState::Unconscious(_) => {
            if let Some(actor_component) = actor_component {
                vec![
                    entity_component,
                    ("was knocked unconscious by".to_string(), TextKind::Normal),
                    actor_component,
                ]
            } else {
                vec![
                    entity_component,
                    ("fell unconscious".to_string(), TextKind::Normal),
                ]
            }
        }

        LifeState::Stable => {
            if let Some(actor_component) = actor_component {
                vec![
                    entity_component,
                    ("was stabilized by".to_string(), TextKind::Normal),
                    actor_component,
                ]
            } else {
                vec![
                    entity_component,
                    ("was stabilized".to_string(), TextKind::Normal),
                ]
            }
        }

        LifeState::Dead => {
            if let Some(actor_component) = actor_component {
                vec![
                    entity_component,
                    ("was killed by".to_string(), TextKind::Normal),
                    actor_component,
                ]
            } else {
                vec![entity_component, ("died".to_string(), TextKind::Normal)]
            }
        }
    }
}

impl ImguiRenderable for (&Option<DamageRollResult>, &Option<DamageMitigationResult>) {
    fn render(&self, ui: &imgui::Ui) {
        let (damage_roll, damage_taken) = self;

        let Some(damage_roll) = damage_roll else {
            ui.text("No damage roll.");
            return;
        };

        ui.text("Damage Roll:");
        ui.same_line();
        damage_roll.render(ui);

        if let Some(damage_taken) = damage_taken {
            ui.text("");
            ui.text("Damage Taken:");
            ui.same_line();
            damage_taken.render(ui);
        } else {
            ui.text("No damage taken.");
        }
    }
}

impl ImguiRenderable for D20CheckDC {
    fn render(&self, ui: &imgui::Ui) {
        match self {
            D20CheckDC::SavingThrow { saving_throw, dc } => {
                dc.render_with_context(ui, ModifierRenderMode::Line);
                ui.same_line();
                TextSegments::new(vec![
                    (format!("({})", saving_throw), TextKind::Ability),
                    (format!("= {}", dc.total()), TextKind::Normal),
                ])
                .render(ui);
            }

            D20CheckDC::Skill { skill, dc } => {
                dc.render_with_context(ui, ModifierRenderMode::Line);
                ui.same_line();
                TextSegments::new(vec![
                    (format!("({})", skill), TextKind::Skill),
                    (format!("= {}", dc.total()), TextKind::Normal),
                ])
                .render(ui);
            }

            D20CheckDC::AttackRoll { armor_class, .. } => {
                armor_class.render(ui);
            }
        }
    }
}

impl ImguiRenderable for (SpeciesId, Option<SubspeciesId>) {
    fn render(&self, ui: &imgui::Ui) {
        let (species, subspecies) = self;
        let text = if subspecies.is_some() {
            subspecies.as_ref().unwrap().to_string()
        } else {
            species.to_string()
        };
        TextSegment::new(text, TextKind::Details).render(ui);
    }
}

impl ImguiRenderable for DamageResistances {
    fn render(&self, ui: &imgui::Ui) {
        ui.separator_with_text("Restistances");

        if self.is_empty() {
            ui.text("None");
            return;
        }

        if let Some(table) = table_with_columns!(ui, "Resistances", "Type", "Effect") {
            for (damage_type, resistances) in self.effects.iter() {
                if resistances.is_empty() {
                    continue; // Skip empty resistances
                }

                // TODO: Multiple resistances for the same damage type?
                let effective_resistance = self.effective_resistance(*damage_type).unwrap();

                ui.table_next_column();
                TextSegment::new(damage_type.to_string(), TextKind::Damage(*damage_type))
                    .render(ui);

                ui.table_next_column();

                effective_resistance.render(ui);
            }
            table.end();
        }
    }
}

impl ImguiRenderable for DamageMitigationEffect {
    fn render(&self, ui: &imgui::Ui) {
        ui.text(format!("{:?}", self.operation));
        if ui.is_item_hovered() {
            ui.tooltip(|| {
                TextSegment::new(format!("{}", self.source), TextKind::Details).render(ui);
            });
        }
    }
}

impl ImguiRenderableWithContext<(&World, &TimeMode)> for Lifetime {
    fn render_with_context(&self, ui: &imgui::Ui, (world, time_mode): (&World, &TimeMode)) {
        match self {
            Lifetime::TurnBoundary { duration, .. } => {
                if let Some(remaining) = self.remaining(world) {
                    remaining.render_with_context(ui, time_mode);
                    ui.same_line();
                    TextSegment::new("/", TextKind::Details).render(ui);
                    ui.same_line();
                }
                duration.render_with_context(ui, time_mode);
            }
            // TODO: Render zone ID?
            Lifetime::WhileInside { .. } => {
                TextSegment::new("While inside", TextKind::Details).render(ui)
            }
            // TODO: Does it make sense to render the other durations?
            Lifetime::Permanent => {}
        }
    }
}

impl ImguiRenderableWithContext<&TimeMode> for TimeDuration {
    fn render_with_context(&self, ui: &imgui::Ui, time_mode: &TimeMode) {
        match time_mode {
            TimeMode::RealTime => {
                let seconds = self.as_seconds();
                render_seconds(ui, &seconds);
            }

            TimeMode::TurnBased { .. } => {
                let turns = self.as_turns();
                render_turns(ui, &turns);
            }

            TimeMode::Paused => {
                let turns = self.as_turns();
                render_turns(ui, &turns);
            }
        }
    }
}

fn render_seconds(ui: &imgui::Ui, seconds: &f32) {
    let seconds = *seconds as u32;
    let minutes = seconds / 60;
    let remaining_seconds = seconds % 60;
    let mut segments = Vec::new();
    if minutes > 0 {
        segments.push((format!("{} minutes", minutes), TextKind::Details))
    }
    if seconds > 0 || minutes == 0 {
        segments.push((format!("{} seconds", remaining_seconds), TextKind::Details))
    }
    TextSegments::new(segments).render(ui);
}

fn render_turns(ui: &imgui::Ui, turns: &u32) {
    TextSegment::new(format!("{} turns", turns), TextKind::Details).render(ui);
}

impl ImguiRenderable for CreatureSize {
    fn render(&self, ui: &imgui::Ui) {
        TextSegment::new(self.to_string(), TextKind::Details).render(ui);
    }
}

impl ImguiRenderable for CreatureType {
    fn render(&self, ui: &imgui::Ui) {
        TextSegment::new(self.to_string(), TextKind::Details).render(ui);
    }
}

impl ImguiRenderable for ResourceAmountMap {
    fn render(&self, ui: &imgui::Ui) {
        if self.is_empty() {
            ui.text("No cost");
            return;
        }

        for (resource, amount) in self.iter() {
            let amount_text = match amount {
                ResourceAmount::Flat(amount) => amount.to_string(),
                ResourceAmount::Tiered { tier, amount } => format!("{} Level {}", amount, tier),
            };
            ui.text(format!("{} {}", amount_text, resource));
        }
    }
}

pub static SPEED_COLOR: [f32; 4] = [0.3, 0.7, 0.8, 1.0];
pub static SPEED_COLOR_BG: [f32; 4] = [0.15, 0.35, 0.4, 1.0];

impl ImguiRenderable for EffectiveSpeed {
    fn render(&self, ui: &imgui::Ui) {
        let total_speed = self.total_speed();
        let total_movement = self.total_movement();
        let remaining_movement = self.remaining_movement();
        render_progress_bar(
            ui,
            remaining_movement.value,
            total_movement.value,
            None,
            remaining_movement.value / total_movement.value,
            150.0,
            "Speed",
            Some("m"),
            Some(ProgressBarColor {
                color_full: SPEED_COLOR,
                color_empty: LOW_HEALTH_COLOR,
                color_full_bg: SPEED_COLOR_BG,
                color_empty_bg: LOW_HEALTH_BG_COLOR,
            }),
        );

        if ui.is_item_hovered() {
            ui.tooltip(|| {
                TextSegments::new(vec![
                    ("Total speed:".to_string(), TextKind::Details),
                    (format!("{:.1} m", total_speed.value), TextKind::Normal),
                ])
                .render(ui);

                ui.separator_with_text("Flat bonus");
                let flat_bonuses = self.flat_bonuses();
                TextSegments::new(vec![
                    ("Total:".to_string(), TextKind::Details),
                    (
                        format!("{:.1} m", flat_bonuses.values().sum::<f32>()),
                        TextKind::Normal,
                    ),
                ])
                .render(ui);
                for (source, flat_bonus) in flat_bonuses {
                    ui.indent();
                    TextSegments::new(vec![
                        (format!("{:.1} m", flat_bonus), TextKind::Normal),
                        (source.to_string(), TextKind::Details),
                    ])
                    .render(ui);
                    ui.unindent();
                }

                let multipliers = self.multipliers();
                if !multipliers.is_empty() {
                    ui.separator_with_text("Multipliers");
                    TextSegments::new(vec![
                        ("Total:".to_string(), TextKind::Details),
                        (
                            format!("x{:.2}", multipliers.values().product::<f32>()),
                            TextKind::Normal,
                        ),
                    ])
                    .render(ui);
                    for (source, multiplier) in self.multipliers() {
                        ui.indent();
                        TextSegments::new(vec![
                            (format!("x{:.2}", multiplier), TextKind::Normal),
                            (source.to_string(), TextKind::Details),
                        ])
                        .render(ui);
                        ui.unindent();
                    }
                }

                let extra_movement = self.extra_movement();
                if !extra_movement.is_empty() {
                    ui.separator_with_text("Extra movement");
                    for (source, fraction) in extra_movement {
                        ui.indent();
                        TextSegments::new(vec![
                            (
                                format!("{:.1} m", (total_speed * *fraction).get::<meter>()),
                                TextKind::Normal,
                            ),
                            (source.to_string(), TextKind::Details),
                        ])
                        .render(ui);
                        ui.unindent();
                    }
                }

                let free_movement_multipliers = self.free_movement_multipliers();
                if !free_movement_multipliers.is_empty() {
                    ui.separator_with_text("Free movement");
                    TextSegments::new(vec![
                        ("Remaining:".to_string(), TextKind::Details),
                        (
                            format!("{:.1} m", self.free_movement_remaining().get::<meter>()),
                            TextKind::Normal,
                        ),
                    ])
                    .render(ui);
                    for (source, multiplier) in self.free_movement_multipliers() {
                        ui.indent();
                        TextSegments::new(vec![
                            (format!("x{:.2}", multiplier), TextKind::Normal),
                            (source.to_string(), TextKind::Details),
                        ])
                        .render(ui);
                        ui.unindent();
                    }
                }
            });
        }
    }
}

impl Renderable for ActivityState {
    fn render(&self, _ui: &imgui::Ui, gui_state: &mut GuiState) {
        if let ActivityState::Moving { path, .. } = &self {
            let points = path
                .points
                .iter()
                .map(|p| [p.x, p.y, p.z])
                .collect::<Vec<[f32; 3]>>();
            gui_state.line_renderer.add_path(path, Color::White);
            gui_state
                .line_renderer
                .add_circle(*points.last().unwrap(), 0.5, Color::White);
        }
    }
}

impl ImguiRenderable for ModifierSource {
    fn render(&self, ui: &imgui::Ui) {
        match self {
            ModifierSource::Base => todo!(),
            ModifierSource::Background(_background_id) => todo!(),
            ModifierSource::Item(_item_id) => todo!(),
            ModifierSource::Class(_class_id) => todo!(),
            ModifierSource::Subclass(_subclass_id) => todo!(),
            ModifierSource::Action(_action_id) => todo!(),
            ModifierSource::Effect(effect_id) | ModifierSource::EffectInstance(effect_id, _) => {
                TextSegment::new(format!("{}", effect_id), TextKind::Effect).render(ui);
            }
            ModifierSource::Ability(_ability) => todo!(),
            ModifierSource::Proficiency(_proficiency_level) => todo!(),
            ModifierSource::Feat(_feat_id) => todo!(),
            ModifierSource::FeatRepeatable(_feat_id, _uuid) => todo!(),
            ModifierSource::Custom(_) => todo!(),
            ModifierSource::Species(_species_id) => todo!(),
            ModifierSource::Subspecies(_subspecies_id) => todo!(),
        }
    }
}

impl ImguiRenderable for DisplacementTemplate {
    fn render(&self, ui: &imgui::Ui) {
        match self {
            DisplacementTemplate::Teleport => {
                TextSegment::new("Teleport", TextKind::Details).render(ui);
            }
            DisplacementTemplate::Push { distance } => {
                let distance = distance.get::<meter>();
                TextSegment::new(format!("Push ({:.1} m)", distance), TextKind::Details).render(ui);
            }
            DisplacementTemplate::Pull { distance } => {
                let distance = distance.get::<meter>();
                TextSegment::new(format!("Pull ({:.1} m)", distance), TextKind::Details).render(ui);
            }
        }
    }
}
