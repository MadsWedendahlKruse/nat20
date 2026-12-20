use std::collections::BTreeMap;

use hecs::Entity;
use nat20_core::{
    engine::{
        command::{CharacterCommand, Command, PlayerId},
        engine_state::EngineState,
    },
    systems,
};
use strum::IntoEnumIterator;

use crate::{
    render::ui::{
        entities::CreatureRenderMode,
        utils::{
            ImguiRenderableMutWithContext, ImguiRenderableWithContext, render_uniform_buttons,
        },
    },
    windows::{creature_debug::CreatureDebugWindow, multiplayer::player_label},
};

pub enum CreatureRightClickState {
    MainMenu,
    InspectCreature(CreatureRenderMode),
    DebugCreature(CreatureDebugWindow),
    TransferControl,
}

pub struct CreatureRightClickWindow {
    pub state: CreatureRightClickState,
    pub entity: Entity,
}

impl CreatureRightClickWindow {
    pub fn new(entity: Entity) -> Self {
        Self {
            state: CreatureRightClickState::MainMenu,
            entity,
        }
    }
}

impl
    ImguiRenderableMutWithContext<(
        &EngineState,
        &mut Vec<Command>,
        &BTreeMap<PlayerId, String>,
        PlayerId,
    )> for CreatureRightClickWindow
{
    fn render_mut_with_context(
        &mut self,
        ui: &imgui::Ui,
        (engine_state, commands, players, player): (
            &EngineState,
            &mut Vec<Command>,
            &BTreeMap<PlayerId, String>,
            PlayerId,
        ),
    ) {
        let others: Vec<_> = players.iter().filter(|(id, _)| **id != player).collect();
        let can_transfer = !others.is_empty()
            && systems::control::controller(&engine_state.world, self.entity) == Some(player);

        match &mut self.state {
            CreatureRightClickState::MainMenu => {
                let mut labels = vec!["Inspect", "Debug"];
                if can_transfer {
                    labels.push("Give to");
                }
                if let Some(index) = render_uniform_buttons(ui, labels) {
                    match index {
                        0 => {
                            self.state = CreatureRightClickState::InspectCreature(
                                CreatureRenderMode::Inspect,
                            );
                        }
                        1 => {
                            self.state = CreatureRightClickState::DebugCreature(
                                CreatureDebugWindow::new(self.entity),
                            );
                        }
                        2 => self.state = CreatureRightClickState::TransferControl,
                        _ => {}
                    }
                }
            }
            CreatureRightClickState::InspectCreature(render_mode) => {
                let mut current_render_mode = render_mode.clone() as usize;
                let width_token = ui.push_item_width(100.0);
                if ui.combo(
                    "Render Mode",
                    &mut current_render_mode,
                    &CreatureRenderMode::iter().collect::<Vec<_>>()[..],
                    |lvl| lvl.to_string().into(),
                ) {
                    *render_mode = current_render_mode.into();
                }
                width_token.end();

                ui.separator();

                self.entity
                    .render_with_context(ui, (engine_state, &*render_mode));
            }
            CreatureRightClickState::DebugCreature(debug_gui) => {
                debug_gui.render_mut_with_context(ui, (engine_state, commands, players));
            }
            CreatureRightClickState::TransferControl => {
                // Either can change while this is open
                if !can_transfer {
                    ui.close_current_popup();
                    return;
                }
                ui.separator_with_text("Give to");
                let labels: Vec<_> = others
                    .iter()
                    .map(|(id, name)| player_label(**id, name))
                    .collect();
                if let Some(index) = render_uniform_buttons(ui, &labels) {
                    commands.push(Command::Character(CharacterCommand::TransferControl {
                        entity: self.entity,
                        player: *others[index].0,
                    }));
                    ui.close_current_popup();
                }
            }
        }
    }
}
