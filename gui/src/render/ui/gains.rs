use hecs::{Entity, World};
use nat20_core::{
    components::resource::RechargeRule,
    systems::{
        self,
        level_up::gains::{Change, GainedEffect, LevelUpGains, ResourceChange},
        time::RestKind,
    },
};

use crate::render::ui::{
    choice::{TOOLTIP_WIDTH, render_action_tooltip, render_effect},
    text::{TextKind, TextSegments, render_text_with_tooltip},
    utils::{ImguiRenderable, ImguiRenderableWithContext, roman_numeral},
};

/// The entity is the character after the level, who has everything they gained
impl ImguiRenderableWithContext<(&World, Entity)> for LevelUpGains {
    fn render_with_context(&self, ui: &imgui::Ui, (world, entity): (&World, Entity)) {
        ui.separator_with_text("Gained this level");

        if let Some(Change { before, after }) = self.max_hit_points {
            ui.bullet_text(format!("Hit Points: {before} -> {after}"));
        }

        if !self.actions.is_empty() {
            ui.separator();
            for action in &self.actions {
                render_label(ui, "Action:");
                render_text_with_tooltip(ui, action, TextKind::Action, || {
                    render_action_tooltip(ui, world, entity, action)
                });
            }
        }

        if !self.effects.is_empty() {
            ui.separator();
            for gained in &self.effects {
                render_label(ui, "Effect:");
                render_text_with_tooltip(ui, &gained.effect, TextKind::Effect, || {
                    render_effect_tooltip(ui, gained)
                });
                if let Some(replaced) = &gained.replaces {
                    ui.same_line();
                    ui.text(format!("(replaces {replaced})"));
                }
            }
        }

        if !self.resources.is_empty() {
            ui.separator();
            for change in &self.resources {
                let ResourceChange {
                    resource,
                    tier,
                    max_uses: Change { before, after },
                } = change;
                let tier = tier
                    .map(|tier| format!(" {}", roman_numeral(tier)))
                    .unwrap_or_default();
                render_label(ui, "Resource:");
                render_text_with_tooltip(ui, format!("{resource}{tier}"), TextKind::Normal, || {
                    render_resource_tooltip(ui, change)
                });
                ui.same_line();
                ui.text(format!("{before} -> {after}"));
            }
        }
    }
}

fn render_label(ui: &imgui::Ui, label: &str) {
    ui.bullet_text(label);
    ui.same_line();
}

/// Includes the replaced effect, so it's possible to see what got better
fn render_effect_tooltip(ui: &imgui::Ui, gained: &GainedEffect) {
    let _wrap = ui.push_text_wrap_pos_with_pos(TOOLTIP_WIDTH);
    render_effect(ui, &gained.effect);
    if let Some(replaced) = &gained.replaces {
        ui.spacing();
        ui.text("Replaces:");
        render_effect(ui, replaced);
    }
}

fn render_resource_tooltip(ui: &imgui::Ui, change: &ResourceChange) {
    let recharges = match systems::resources::recharge_rule(&change.resource) {
        RechargeRule::Turn => "Every turn",
        RechargeRule::Rest(RestKind::Short) => "On a Short or Long Rest",
        RechargeRule::Rest(RestKind::Long) => "On a Long Rest",
        RechargeRule::Daily => "Every day",
        RechargeRule::Never => "Never",
    };
    ui.separator_with_text(change.resource.to_string());
    TextSegments::new([
        ("Recharges:", TextKind::Details),
        (recharges, TextKind::Normal),
    ])
    .render(ui);
}

#[cfg(test)]
mod tests {
    use nat20_core::{systems::level_up::draft::CharacterDraft, test_utils::scenario::Scenario};

    use crate::render::ui::utils::test_utils::{lock_imgui, windowless_imgui};

    use super::*;

    #[test]
    fn every_gain_has_a_tooltip_that_can_be_rendered() {
        let _lock = lock_imgui();
        let mut imgui = windowless_imgui();

        let (mut actions, mut effects, mut resources) = (0, 0, 0);
        // The highest level each hero can be drafted from
        for (hero, max_level) in [
            ("hero.barbarian", 17),
            ("hero.fighter", 18),
            ("hero.wizard", 7),
            ("hero.warlock", 11),
        ] {
            for level in 1..=max_level {
                let mut scenario = Scenario::new();
                scenario.spawn_hero("hero", hero).level(level).spawn();
                let draft =
                    CharacterDraft::from_character(&scenario.engine_state, scenario.entity("hero"));
                let world = &draft.engine_state().world;
                let gains = draft.gains();

                let ui = imgui.new_frame();
                gains.render_with_context(ui, (world, draft.character()));
                ui.tooltip(|| {
                    for action in &gains.actions {
                        render_action_tooltip(ui, world, draft.character(), action);
                    }
                    for effect in &gains.effects {
                        render_effect_tooltip(ui, effect);
                    }
                    for resource in &gains.resources {
                        render_resource_tooltip(ui, resource);
                    }
                });
                imgui.render();

                actions += gains.actions.len();
                effects += gains.effects.len();
                resources += gains.resources.len();
            }
        }
        assert!(actions > 0 && effects > 0 && resources > 0);
    }
}
