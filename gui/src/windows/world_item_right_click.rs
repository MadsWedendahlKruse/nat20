use hecs::Entity;
use nat20_core::{
    components::{
        actions::{
            action_builder::ActionBuilder,
            targeting::{TargetInstance, TargetingCheck},
        },
        id::{ActionId, EntityIdentifier},
    },
    engine::{
        command::{ActionCommand, Command},
        engine_state::EngineState,
    },
    entities::item::WorldItem,
    systems::{self, actions::ActionUsabilityCheck},
};
use tracing::error;

use crate::render::ui::utils::{ImguiRenderable, ImguiRenderableMutWithContext};

pub struct WorldItemRightClickWindow {
    pub item: Entity,
}

impl WorldItemRightClickWindow {
    pub fn new(item: Entity) -> Self {
        Self { item }
    }
}

/// Context: the engine state and the creature that would pick the item up
impl ImguiRenderableMutWithContext<(&EngineState, &mut Vec<Command>, Option<Entity>)>
    for WorldItemRightClickWindow
{
    fn render_mut_with_context(
        &mut self,
        ui: &imgui::Ui,
        (engine_state, commands, actor): (&EngineState, &mut Vec<Command>, Option<Entity>),
    ) {
        let Some(world_item) = engine_state
            .world
            .get::<&WorldItem>(self.item)
            .ok()
            .map(|world_item| world_item.item.clone())
        else {
            // The world item no longer exists
            ui.close_current_popup();
            return;
        };

        ui.separator_with_text(world_item.to_string());

        let Some(actor) = actor else {
            ui.text_disabled("Pick up");
            if ui.is_item_hovered() {
                ui.tooltip_text("Select a creature to pick it up");
            }
            return;
        };

        let pick_up = ActionId::from("action.pick_up");
        let target =
            TargetInstance::entity(EntityIdentifier::from_world(&engine_state.world, self.item));

        let usable = systems::actions::all_actions(engine_state, actor)
            .get(&pick_up)
            .and_then(|contexts| contexts.first().cloned())
            .map(|(context, resource_cost)| {
                systems::actions::action_usable_on_targets(
                    engine_state,
                    actor,
                    &pick_up,
                    None,
                    &context,
                    &resource_cost,
                    &[target],
                    // Same as the action bar: walking up to the item is part of picking it up
                    &[ActionUsabilityCheck::Targeting(vec![
                        TargetingCheck::Range,
                        TargetingCheck::LineOfSight,
                    ])],
                )
            });

        match usable {
            Some(Ok(())) => {
                if ui.selectable("Pick up") {
                    let result = ActionBuilder::available(engine_state, actor)
                        .action(engine_state, &pick_up)
                        .target_entity(engine_state, self.item)
                        .build(engine_state);
                    match result {
                        Ok(activity) => commands
                            .push(Command::Action(ActionCommand::Activity(activity.clone()))),
                        Err(error) => {
                            error!("Failed to pick up {}: {:?}", world_item.to_string(), error);
                        }
                    }
                    ui.close_current_popup();
                }
            }
            Some(Err(error)) => {
                ui.text_disabled("Pick up");
                if ui.is_item_hovered() {
                    ui.tooltip(|| error.render(ui));
                }
            }
            None => {
                ui.text_disabled("Pick up");
                if ui.is_item_hovered() {
                    ui.tooltip_text("This creature can't pick things up");
                }
            }
        }
    }
}
