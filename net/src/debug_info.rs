use hecs::Entity;
use nat20_core::{
    components::{
        actions::execution::{ActionExecution, ExecutionMailbox},
        id::Name,
    },
    engine::engine_state::EngineState,
};
use serde::{Deserialize, Serialize};

/// Something about the engine that isn't replicated, but is useful to see when
/// debugging it. Just text, since most of it contains closures and can't be sent.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct DebugSection {
    pub title: String,
    pub entries: Vec<DebugEntry>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct DebugEntry {
    /// Unique within the section
    pub label: String,
    pub text: String,
}

/// Anything added here shows up in the GUI by itself
pub(crate) fn debug_info(engine_state: &EngineState) -> Vec<DebugSection> {
    vec![
        section("Action Executions", action_executions(engine_state)),
        section("Execution Mailboxes", execution_mailboxes(engine_state)),
        section("Reactors", reactors(engine_state)),
        section("Event Listeners", event_listeners(engine_state)),
    ]
}

fn section(title: &str, entries: Vec<(String, String)>) -> DebugSection {
    DebugSection {
        title: title.to_string(),
        entries: entries
            .into_iter()
            .map(|(label, text)| DebugEntry { label, text })
            .collect(),
    }
}

fn action_executions(engine_state: &EngineState) -> Vec<(String, String)> {
    engine_state
        .world
        .query::<&Option<ActionExecution>>()
        .iter()
        .filter_map(|(actor, execution)| {
            let execution = execution.as_ref()?;
            let label = format!(
                "{}: {}",
                entity_label(engine_state, actor),
                execution.action.action_id
            );
            Some((label, format!("{execution:#?}")))
        })
        .collect()
}

fn execution_mailboxes(engine_state: &EngineState) -> Vec<(String, String)> {
    engine_state
        .world
        .query::<&ExecutionMailbox>()
        .iter()
        .filter_map(|(actor, mailbox)| {
            let payload = mailbox.as_ref()?;
            Some((entity_label(engine_state, actor), format!("{payload:#?}")))
        })
        .collect()
}

fn reactors(engine_state: &EngineState) -> Vec<(String, String)> {
    let event_log = &engine_state.event_log;
    event_log
        .events
        .iter()
        .filter_map(|event| {
            let reactors: Vec<_> = event_log
                .reactors
                .get(&event.id)?
                .iter()
                .map(|reactor| entity_label(engine_state, *reactor))
                .collect();
            Some((format!("Event {:?}", event.id), reactors.join("\n")))
        })
        .collect()
}

fn event_listeners(engine_state: &EngineState) -> Vec<(String, String)> {
    let mut listeners: Vec<_> = engine_state
        .event_dispatcher
        .listeners()
        .map(|(id, listener)| {
            let text = format!(
                "source: {:#?}\nkinds: {:#?}\none_shot: {}",
                listener.source, listener.kinds, listener.one_shot
            );
            (format!("Listener {id:?}"), text)
        })
        .collect();
    // They're in a map, and would otherwise jump around
    listeners.sort();
    listeners
}

/// The entity can be gone already
fn entity_label(engine_state: &EngineState, entity: Entity) -> String {
    match engine_state.world.get::<&Name>(entity) {
        Ok(name) => format!("{} ({entity:?})", name.as_str()),
        Err(_) => format!("{entity:?}"),
    }
}
