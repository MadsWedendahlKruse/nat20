use std::{
    collections::{BTreeSet, HashMap},
    fmt::Display,
};

use hecs::{Entity, World};
use nat20_core::{
    components::{
        actions::action::ActionContext,
        class::{Class, ClassBase},
        id::{ActionId, EffectId, FeatId},
        level_up::ChoiceItem,
    },
    registry::registry::{
        ActionsRegistry, BackgroundsRegistry, ClassesRegistry, EffectsRegistry, FeatsRegistry,
        ItemsRegistry, SpeciesRegistry, SpellsRegistry, SubclassesRegistry, SubspeciesRegistry,
    },
    systems,
};

use crate::render::ui::{
    text::{TextKind, TextSegment, TextSegments},
    utils::{ImguiRenderable, ImguiRenderableWithContext},
};

pub const TOOLTIP_WIDTH: f32 = 400.0;

/// What the choice gives `Entity`, meant for a tooltip. Damage, AC and so on are the
/// ones they'd get with their current ability scores.
impl ImguiRenderableWithContext<(&World, Entity)> for ChoiceItem {
    fn render_with_context(&self, ui: &imgui::Ui, (world, entity): (&World, Entity)) {
        let _wrap = ui.push_text_wrap_pos_with_pos(TOOLTIP_WIDTH);

        match self {
            ChoiceItem::Spell(id, source) => {
                let Some(spell) = SpellsRegistry::get(id) else {
                    return;
                };
                let action = spell.action();
                let context = ActionContext::spell(id.clone(), source.clone(), spell.base_level());
                (action.id(), &context, action.resource_cost())
                    .render_with_context(ui, (world, entity, None, None));
            }

            ChoiceItem::Equipment { items, .. } => {
                for item in items.iter().filter_map(|(_, id)| ItemsRegistry::get(id)) {
                    item.render_with_context(ui, (world, entity));
                }
            }

            ChoiceItem::Action(id) => render_action_tooltip(ui, world, entity, id),
            ChoiceItem::Effect(id) => render_effect(ui, id),
            ChoiceItem::Feat(id) => render_feat(ui, id),

            ChoiceItem::Class(id) => {
                ui.separator_with_text(id.to_string());
                if let Some(class) = ClassesRegistry::get(id) {
                    render_class(ui, class);
                }
            }

            ChoiceItem::Subclass(id) => {
                ui.separator_with_text(id.to_string());
                if let Some(subclass) = SubclassesRegistry::get(id) {
                    render_class_base(ui, &subclass.base);
                    render_features(
                        ui,
                        &subclass.base.effects_by_level,
                        &subclass.base.actions_by_level,
                    );
                }
            }

            ChoiceItem::Background(id) => {
                ui.separator_with_text(id.to_string());
                if let Some(background) = BackgroundsRegistry::get(id) {
                    render_list(ui, "Skills", &background.skill_proficiencies);
                    render_feat(ui, &background.feat);
                }
            }

            ChoiceItem::Species(id) => {
                ui.separator_with_text(id.to_string());
                if let Some(species) = SpeciesRegistry::get(id) {
                    render_list(ui, "Size", [&species.size]);
                    render_list(ui, "Creature Type", [&species.creature_type]);
                    render_features(
                        ui,
                        &species.base.effects_by_level,
                        &species.base.actions_by_level,
                    );
                }
            }

            ChoiceItem::Subspecies(id) => {
                ui.separator_with_text(id.to_string());
                if let Some(subspecies) = SubspeciesRegistry::get(id) {
                    render_features(
                        ui,
                        &subspecies.base.effects_by_level,
                        &subspecies.base.actions_by_level,
                    );
                }
            }
        }
    }
}

/// Without the features, since there are far too many of them for a tooltip
fn render_class(ui: &imgui::Ui, class: &Class) {
    render_list(ui, "Hit Die", [format!("d{}", class.hit_die as u32)]);
    render_list(ui, "Saving Throws", &class.saving_throw_proficiencies);
    render_class_base(ui, &class.base);
}

fn render_class_base(ui: &imgui::Ui, base: &ClassBase) {
    render_list(ui, "Weapons", &base.weapon_proficiencies);
    render_list(ui, "Armor", &base.armor_proficiencies);
    if let Some(spellcasting) = &base.spellcasting {
        render_list(ui, "Spellcasting", [&spellcasting.spellcasting_ability]);
    }
}

fn render_features(
    ui: &imgui::Ui,
    effects_by_level: &HashMap<u8, Vec<EffectId>>,
    actions_by_level: &HashMap<u8, Vec<ActionId>>,
) {
    let levels: BTreeSet<&u8> = effects_by_level
        .keys()
        .chain(actions_by_level.keys())
        .collect();
    for level in levels {
        TextSegment::new(format!("Level {level}"), TextKind::Normal).render(ui);
        for effect in effects_by_level.get(level).into_iter().flatten() {
            render_effect(ui, effect);
        }
        for action in actions_by_level.get(level).into_iter().flatten() {
            render_action(ui, action);
        }
    }
}

/// The same tooltip as in the action bar, also for an action `entity` doesn't have yet.
/// Only the name and description if they aren't holding the weapon it needs, since
/// there's no damage or range to show.
pub fn render_action_tooltip(ui: &imgui::Ui, world: &World, entity: Entity, id: &ActionId) {
    let Some(action) = ActionsRegistry::get(id) else {
        return;
    };
    let context = if action.contexts.is_empty() {
        Some(ActionContext::default())
    } else {
        let loadout = systems::loadout::loadout(world, entity);
        action
            .contexts
            .iter()
            .find(|context| context.attack.is_none() || loadout.is_valid_context(context))
            .cloned()
    };

    match context {
        Some(context) => (id, &context, action.resource_cost())
            .render_with_context(ui, (world, entity, None, None)),
        None => {
            let _wrap = ui.push_text_wrap_pos_with_pos(TOOLTIP_WIDTH);
            render_action(ui, id);
        }
    }
}

fn render_action(ui: &imgui::Ui, id: &ActionId) {
    if let Some(action) = ActionsRegistry::get(id) {
        render_described(ui, id, &action.description);
    }
}

pub fn render_effect(ui: &imgui::Ui, id: &EffectId) {
    if let Some(effect) = EffectsRegistry::get(id) {
        render_described(ui, id, &effect.description);
    }
}

fn render_feat(ui: &imgui::Ui, id: &FeatId) {
    if let Some(feat) = FeatsRegistry::get(id) {
        render_described(ui, id, feat.description());
    }
}

fn render_described(ui: &imgui::Ui, name: &impl Display, description: &str) {
    ui.separator_with_text(name.to_string());
    TextSegment::new(description, TextKind::Details).render(ui);
}

/// Sorted, since most of these come from a set. Nothing if there aren't any.
fn render_list<T: Display>(ui: &imgui::Ui, label: &str, values: impl IntoIterator<Item = T>) {
    let mut values: Vec<String> = values.into_iter().map(|value| value.to_string()).collect();
    if values.is_empty() {
        return;
    }
    values.sort();
    TextSegments::new([
        (format!("{label}:"), TextKind::Details),
        (values.join(", "), TextKind::Normal),
    ])
    .render(ui);
}

#[cfg(test)]
mod tests {
    use nat20_core::{
        components::{
            class::ClassAndSubclass, level_up::LevelUpPrompt, spells::spellbook::SpellSource,
        },
        registry::registry::{ClassesRegistry, SpeciesRegistry},
        test_utils::scenario::Scenario,
    };

    use crate::render::ui::utils::test_utils::{lock_imgui, windowless_imgui};

    use super::*;

    /// Everything on offer, including what the character couldn't take themselves
    fn all_choices() -> Vec<ChoiceItem> {
        let mut choices = Vec::new();
        let mut add = |prompt: &LevelUpPrompt| {
            if let LevelUpPrompt::Choice(spec) = prompt {
                choices.extend(spec.options.iter().cloned());
            }
        };

        add(&LevelUpPrompt::species());
        add(&LevelUpPrompt::background());
        add(&LevelUpPrompt::class());
        for species in SpeciesRegistry::keys() {
            add(&LevelUpPrompt::subspecies(species));
        }
        for background in BackgroundsRegistry::keys() {
            let background = BackgroundsRegistry::get(background).unwrap();
            add(&LevelUpPrompt::Choice(background.equipment.clone()));
        }
        for class in ClassesRegistry::keys() {
            let class = ClassesRegistry::get(class).unwrap();
            class
                .base
                .prompts_by_level
                .values()
                .flatten()
                .for_each(&mut add);
        }

        choices.extend(ActionsRegistry::keys().cloned().map(ChoiceItem::Action));
        choices.extend(FeatsRegistry::keys().cloned().map(ChoiceItem::Feat));
        for class in ClassesRegistry::keys() {
            let class = ClassesRegistry::get(class).unwrap();
            let Some(spellcasting) = &class.base.spellcasting else {
                continue;
            };
            let source = SpellSource::Class(ClassAndSubclass {
                class: class.id.clone(),
                subclass: None,
            });
            choices.extend(
                spellcasting
                    .spell_list
                    .iter()
                    .map(|spell| ChoiceItem::Spell(spell.clone(), source.clone())),
            );
        }
        choices
    }

    /// Rendering works out the damage, saves and so on, for a character who doesn't
    /// have what's being rendered yet
    #[test]
    fn every_choice_can_be_rendered() {
        let mut scenario = Scenario::new();
        scenario.spawn_hero("hero", "hero.wizard").level(1).spawn();
        let world = &scenario.engine_state.world;
        let hero = scenario.entity("hero");

        let _lock = lock_imgui();
        let mut imgui = windowless_imgui();

        let choices = all_choices();
        assert!(
            choices
                .iter()
                .any(|choice| matches!(choice, ChoiceItem::Spell(..)))
        );
        for choice in choices {
            let ui = imgui.new_frame();
            ui.tooltip(|| choice.render_with_context(ui, (world, hero)));
            imgui.render();
        }
    }
}
