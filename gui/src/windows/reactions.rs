use std::collections::HashMap;

use hecs::Entity;
use nat20_core::{
    components::{activity::Activity, id::Name},
    engine::{
        action_prompt::{ActionData, ActionDecision, ActionDecisionKind, ActionPromptId},
        command::{ActionCommand, Command, PlayerId},
        engine_state::EngineState,
        event::Event,
    },
    systems,
};
use tracing::{error, info};

use crate::{
    render::{
        common::utils::RenderableMutWithContext,
        ui::{
            engine::LogLevel,
            utils::{ImguiRenderableWithContext, render_button_selectable},
        },
    },
    state::gui_state::GuiState,
    windows::anchor::{AUTO_RESIZE, CENTER},
};

pub enum ReactionWindowState {
    Active {
        prompt_id: ActionPromptId,
        event: Event,
        options: HashMap<Entity, Vec<ActionData>>,
    },
    Pending,
}

pub struct ReactionsWindow {
    state: ReactionWindowState,
}

impl ReactionsWindow {
    pub fn new() -> Self {
        Self {
            state: ReactionWindowState::Pending,
        }
    }

    pub fn is_active(&self) -> bool {
        matches!(self.state, ReactionWindowState::Active { .. })
    }

    pub fn activate(
        &mut self,
        prompt_id: ActionPromptId,
        event: &Event,
        options: &HashMap<Entity, Vec<ActionData>>,
    ) {
        info!("Activating reactions window for prompt {:?}", prompt_id);
        self.state = ReactionWindowState::Active {
            prompt_id,
            event: event.clone(),
            options: options.clone(),
        };
    }
}

impl RenderableMutWithContext<(&EngineState, &mut Vec<Command>, PlayerId)> for ReactionsWindow {
    fn render_mut_with_context(
        &mut self,
        ui: &imgui::Ui,
        gui_state: &mut GuiState,
        (engine_state, commands, player): (&EngineState, &mut Vec<Command>, PlayerId),
    ) {
        let mut new_state = None;

        match &self.state {
            ReactionWindowState::Pending => return,
            ReactionWindowState::Active {
                prompt_id,
                event,
                options,
            } => gui_state.window_manager.render_window(
                ui,
                "Reactions",
                &CENTER,
                AUTO_RESIZE,
                &mut true,
                || {
                    if options.is_empty() {
                        error!(
                            "No reactions available for the current prompt: {:?}",
                            prompt_id
                        );
                        new_state = Some(ReactionWindowState::Pending);
                        return;
                    }

                    if options
                        .keys()
                        .any(|reactor| !engine_state.world.contains(*reactor))
                    {
                        new_state = Some(ReactionWindowState::Pending);
                        return;
                    }

                    let Some(scope) =
                        engine_state.scope_for_entity(*options.keys().next().unwrap())
                    else {
                        new_state = Some(ReactionWindowState::Pending);
                        return;
                    };

                    let Some(decisions) = scope.decisions_for_prompt(prompt_id) else {
                        new_state = Some(ReactionWindowState::Pending);
                        return;
                    };

                    event.render_with_context(ui, &(engine_state, &LogLevel::Debug));

                    ui.text("Choose how to react:");

                    let (mut button_clicked, mut entity, mut choice) = (false, None, None);

                    for (reactor, options) in options {
                        if systems::control::controller(&engine_state.world, *reactor)
                            != Some(player)
                        {
                            continue;
                        }

                        ui.separator_with_text(
                            systems::helpers::get_component_clone::<Name>(
                                &engine_state.world,
                                *reactor,
                            )
                            .as_str(),
                        );

                        for option in options {
                            let option_selected = if let Some(decision) = decisions.get(reactor) {
                                match &decision.kind {
                                    ActionDecisionKind::Reaction { choice, .. } => {
                                        choice.as_ref() == Some(option)
                                    }
                                    ActionDecisionKind::Action { .. } => false,
                                }
                            } else {
                                false
                            };

                            if render_button_selectable(
                                ui,
                                format!(
                                    "{}##{:?}{:?}{:?}",
                                    option.action_id, option.resource_cost, option.context, reactor
                                ),
                                [0., 0.],
                                option_selected,
                            ) {
                                (button_clicked, entity, choice) =
                                    (true, Some(reactor), Some(option.clone()));
                            }

                            if ui.is_item_hovered() {
                                ui.tooltip(|| {
                                    (&option.action_id, &option.context, &option.resource_cost)
                                        .render_with_context(
                                            ui,
                                            (
                                                &engine_state.world,
                                                *reactor,
                                                None,
                                                option.variant.as_ref(),
                                            ),
                                        );
                                });
                            }
                        }

                        if !options.is_empty() {
                            ui.separator();
                            if ui.button(format!("Don't react##{:?}", reactor)) {
                                (button_clicked, entity, choice) = (true, Some(reactor), None);
                            }
                        }
                    }

                    ui.separator();

                    if button_clicked && let Some(reactor) = entity {
                        info!("Submitting reaction decision for reactor {:?}...", reactor);

                        commands.push(Command::Action(ActionCommand::Activity(Activity::Act {
                            action: ActionDecision {
                                response_to: *prompt_id,
                                kind: ActionDecisionKind::Reaction {
                                    event: event.id,
                                    reactor: *reactor,
                                    choice,
                                },
                            },
                        })));
                    }
                },
            ),
        }

        if let Some(state) = new_state {
            self.state = state;
        }
    }
}
