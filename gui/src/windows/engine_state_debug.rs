use imgui::TreeNodeFlags;
use nat20_core::{
    components::{
        actions::execution::{ActionExecution, ExecutionMailbox},
        activity::ActivityState,
    },
    engine::{
        command::{Command, DebugCommand},
        engine_state::EngineState,
    },
    systems::{self, entities::EntityKind},
};

use crate::{
    render::common::utils::RenderableMutWithContext,
    state::{self, gui_state::GuiState},
    windows::anchor,
};

pub struct EngineStateDebugWindow {
    step_size: f32,
}

impl EngineStateDebugWindow {
    pub fn new() -> Self {
        Self { step_size: 0.1 }
    }
}

impl RenderableMutWithContext<(&EngineState, &mut Vec<Command>)> for EngineStateDebugWindow {
    fn render_mut_with_context(
        &mut self,
        ui: &imgui::Ui,
        gui_state: &mut GuiState,
        (engine_state, commands): (&EngineState, &mut Vec<Command>),
    ) {
        let mut engine_state_debug_open = *gui_state
            .settings
            .get::<bool>(state::parameters::RENDER_ENGINE_STATE_DEBUG);

        if !engine_state_debug_open {
            return;
        }

        gui_state.window_manager.render_window(
            ui,
            "Engine State Debug",
            &anchor::TOP_RIGHT,
            [0.0, 500.0],
            &mut engine_state_debug_open,
            || {
                ui.checkbox(
                    "Update Engine State",
                    gui_state
                        .settings
                        .get_mut::<bool>(state::parameters::UPDATE_ENGINE_STATE),
                );

                ui.set_next_item_width(60.0);
                ui.input_float("Step size [s]", &mut self.step_size).build();
                ui.same_line();
                if ui.button("Step") {
                    commands.push(Command::Debug(DebugCommand::Update {
                        delta_time: self.step_size,
                    }));
                }

                ui.separator();

                render_entities(ui, engine_state);

                render_encounters(ui, engine_state);

                render_prompt_manager(ui, engine_state);

                render_event_log(ui, engine_state);

                render_event_dispatcher(ui, engine_state);

                // TODO: Since these are no longer stored on the EngineState, should
                // they live somewhere else?
                if ui.collapsing_header("Action Executions", TreeNodeFlags::empty()) {
                    for (actor, (execution,)) in
                        engine_state.world.query::<(&ActionExecution,)>().iter()
                    {
                        ui.indent();
                        if ui.collapsing_header(
                            format!("Action Instance {:?}", actor),
                            TreeNodeFlags::empty(),
                        ) {
                            ui.text(format!("{:#?}", execution));
                        }
                        ui.unindent();
                    }
                }

                if ui.collapsing_header("Execution Mailbox", TreeNodeFlags::empty()) {
                    for (actor, (mailbox,)) in
                        engine_state.world.query::<(&ExecutionMailbox,)>().iter()
                    {
                        ui.indent();
                        if ui.collapsing_header(
                            format!("Mailbox for {:?}", actor),
                            TreeNodeFlags::empty(),
                        ) {
                            ui.text(format!("{:#?}", mailbox));
                        }
                        ui.unindent();
                    }
                }
            },
        );
    }
}

fn render_entities(ui: &imgui::Ui, engine_state: &EngineState) {
    if ui.collapsing_header("Entities", TreeNodeFlags::empty()) {
        let entities = engine_state
            .world
            .query::<&EntityKind>()
            .iter()
            .filter_map(|(entity, kind)| {
                if kind.is_creature() {
                    Some(entity)
                } else {
                    None
                }
            })
            .collect::<Vec<_>>();

        for entity in entities {
            ui.text(format!("Entity {:?}", entity));

            let activity_state =
                systems::helpers::get_component::<ActivityState>(&engine_state.world, entity);

            ui.text(format!("Activity State: {:#?}", activity_state));

            ui.separator();
        }
    }
}

fn render_encounters(ui: &imgui::Ui, engine_state: &EngineState) {
    if ui.collapsing_header("Encounters", TreeNodeFlags::empty()) {
        ui.indent();
        for (id, encounter) in engine_state.encounters.iter() {
            if ui.collapsing_header(format!("Encounter {:?}", id), TreeNodeFlags::empty()) {
                ui.text(format!("{:#?}", encounter));
            }
        }
        ui.unindent();
    }
}

fn render_prompt_manager(ui: &imgui::Ui, engine_state: &EngineState) {
    if ui.collapsing_header("Prompt Manager", TreeNodeFlags::empty()) {
        ui.indent();
        for (id, scope) in engine_state.prompts.scopes() {
            if ui.collapsing_header(format!("Scope {:?}", id), TreeNodeFlags::empty()) {
                ui.indent();
                if ui.collapsing_header("Pending Prompts", TreeNodeFlags::empty()) {
                    for prompt in scope.pending_prompts() {
                        ui.indent();
                        if ui.collapsing_header(
                            format!("Prompt {:?}", prompt.id),
                            TreeNodeFlags::empty(),
                        ) {
                            ui.text(format!("{:#?}", prompt));
                        }

                        if ui.collapsing_header(
                            format!("Decisions for prompt {:?}", prompt.id),
                            TreeNodeFlags::empty(),
                        ) {
                            if let Some(decisions) = scope.decisions_for_prompt(&prompt.id) {
                                ui.text(format!("{:#?}", decisions));
                            }
                        }
                        ui.unindent();
                    }
                }

                if ui.collapsing_header("Pending Events", TreeNodeFlags::empty()) {
                    for (i, event) in scope.pending_events().iter().enumerate() {
                        ui.indent();
                        if ui.collapsing_header(
                            format!("Event {}: {:?}", i, event.event.id),
                            TreeNodeFlags::empty(),
                        ) {
                            ui.text(format!("{:#?}", event));
                        }
                        ui.unindent();
                    }
                }
                ui.unindent();
            }
        }
        ui.unindent();
    }
}

fn render_event_log(ui: &imgui::Ui, engine_state: &EngineState) {
    if ui.collapsing_header("Event Log", TreeNodeFlags::empty()) {
        ui.indent();
        if ui.collapsing_header("Events", TreeNodeFlags::empty()) {
            for (i, event) in engine_state.event_log.events.iter().enumerate() {
                ui.indent();
                if ui.collapsing_header(
                    format!("Event {}: {:?}", i, event.id),
                    TreeNodeFlags::empty(),
                ) {
                    ui.text(format!("{:#?}", event));
                }
                ui.unindent();
            }
        }

        if ui.collapsing_header("Reactors", TreeNodeFlags::empty()) {
            for (event_id, reactors) in engine_state.event_log.reactors.iter() {
                ui.indent();
                if ui.collapsing_header(
                    format!("Event {:?} Reactors", event_id),
                    TreeNodeFlags::empty(),
                ) {
                    for reactor in reactors {
                        ui.text(format!("{:?}", reactor));
                    }
                }
                ui.unindent();
            }
        }

        if ui.collapsing_header("Action Events", TreeNodeFlags::empty()) {
            for (action_instance_id, event_id) in engine_state.event_log.action_events.iter() {
                ui.text(format!(
                    "Action Instance {:?} -> Event {:?}",
                    action_instance_id, event_id
                ));
            }
        }
        ui.unindent();
    }
}

fn render_event_dispatcher(ui: &imgui::Ui, engine_state: &EngineState) {
    if ui.collapsing_header("Event Dispatcher", TreeNodeFlags::empty()) {
        ui.indent();

        if ui.collapsing_header("Listeners", TreeNodeFlags::empty()) {
            for (listener_id, listener) in engine_state.event_dispatcher.listeners() {
                ui.indent();
                if ui.collapsing_header(
                    format!("Listener {:?}:", listener_id),
                    TreeNodeFlags::empty(),
                ) {
                    ui.text(format!("source: {:#?}", listener.source));
                    ui.text(format!("kinds: {:#?}", listener.kinds));
                    ui.text(format!("one_shot: {:#?}", listener.one_shot));
                }
                ui.unindent();
            }
        }

        ui.unindent();
    }
}
