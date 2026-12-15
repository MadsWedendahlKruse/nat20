use std::sync::{
    Arc,
    atomic::{AtomicBool, Ordering},
};

use hecs::Entity;
use imgui::{ChildFlags, HoveredFlags, MouseButton};
use nat20_core::{
    components::{
        actions::{
            action::{
                ActionCondition, ActionContext, ActionPayloadComponent, ActionResultComponent,
                ActionResultComponentKind, AttackRollFunction, EffectResultKind,
                SavingThrowFunction,
            },
            action_builder::{ActionBuilder, ActionBuilderState},
            targeting::{TargetInstance, TargetingContext, TargetingError, TargetingKind},
        },
        activity::{Activity, ActivityState},
        d20::{AdvantageType, D20Check, D20CheckDC, D20CheckOutcome, RollMode},
        id::{ActionId, ActionVariantId},
        modifier::{FlatModifiable, Modifiable, ModifierSource},
        range::Range,
        resource::{ResourceAmountMap, ResourceMap},
        time::TurnBoundary,
    },
    engine::{
        action_prompt::{ActionData, ActionPromptKind},
        engine_state::EngineState,
        event::{
            CallbackResult, EventCallback, EventFilter, EventKind, EventKindTag, EventListener,
            EventListenerId, ListenerSource,
        },
    },
    registry::registry::EffectsRegistry,
    systems::{
        self,
        actions::{ActionUsabilityCheck, ActionUsabilityError},
        geometry::{Displacement, DisplacementTemplate, RaycastHitKind},
        movement::TargetPathFindingResult,
    },
};
use parry3d::shape::ShapeType;
use tracing::{debug, error, info};
use uom::si::length::meter;

use crate::{
    render::{
        common::{
            colors::Color,
            utils::{Renderable, RenderableMutWithContext, RenderableWithContext},
        },
        ui::{
            modifier::ModifierRenderMode,
            text::{TextKind, TextSegment, TextSegments},
            utils::{
                ImguiRenderable, ImguiRenderableWithContext, render_button_disabled_conditionally,
                render_button_with_padding, render_capacity_meter, roman_numeral,
            },
        },
        world::{mesh::MeshRenderMode, shapes::get_mesh_key},
    },
    state::gui_state::GuiState,
    windows::{
        action_bar::movement_preview::MovementPreview,
        anchor::{AUTO_RESIZE, BOTTOM_CENTER, WindowManager},
    },
};

/// Max number of actions (including variants) to show in the action bar before
/// it starts scrolling. This is mostly just to prevent the action bar from
/// getting too big and blocking the screen
const MAX_ACTIONS: usize = 8;
/// TODO: Just guessing the height here
const ACTION_HEIGHT: f32 = 25.0;
const ACTION_LIST_HEIGHT: f32 = MAX_ACTIONS as f32 * ACTION_HEIGHT;

pub struct ActionBarWindow {
    pub builder: ActionBuilder,
    pub movement_preview: MovementPreview,
    invalidated: Arc<AtomicBool>,
    listener_id: EventListenerId,
}

impl RenderableMutWithContext<&mut EngineState> for ActionBarWindow {
    fn render_mut_with_context(
        &mut self,
        ui: &imgui::Ui,
        gui_state: &mut GuiState,
        engine_state: &mut EngineState,
    ) {
        let disabled_token = ui.begin_disabled(self.is_disabled(engine_state));

        let window_manager_ptr =
            unsafe { &mut *(&mut gui_state.window_manager as *mut WindowManager) };

        let mut opened = true;

        if matches!(self.builder.state(), Ok(ActionBuilderState::Action { .. }))
            && self.invalidated.swap(false, Ordering::Relaxed)
        {
            self.builder = ActionBuilder::all(engine_state, self.actor());
        }

        window_manager_ptr.render_window(
            ui,
            &engine_state.entity_name(&self.builder.actor()).to_string(),
            &BOTTOM_CENTER,
            AUTO_RESIZE,
            &mut opened,
            || {
                let mut move_on_click = true;

                match self.builder.state() {
                    Ok(state) => match state {
                        ActionBuilderState::Action { .. } => {
                            self.render_actions(ui, engine_state);
                            ui.same_line();
                            self.render_resources(ui, engine_state);
                            ui.separator();
                            self.render_end_turn(ui, engine_state);
                            self.movement_preview
                                .update(ui, gui_state, engine_state, None);
                            self.movement_preview
                                .render_with_context(ui, gui_state, engine_state);
                        }

                        ActionBuilderState::Variant { .. } => {
                            self.render_variants(ui, engine_state);
                            ui.separator();
                            self.right_click_cancel(ui, gui_state, engine_state);
                            self.movement_preview
                                .update(ui, gui_state, engine_state, None);
                            self.movement_preview
                                .render_with_context(ui, gui_state, engine_state);
                        }

                        ActionBuilderState::Context { .. } => {
                            self.render_context_selection(ui, gui_state, engine_state);
                            self.movement_preview
                                .update(ui, gui_state, engine_state, None);
                            self.movement_preview
                                .render_with_context(ui, gui_state, engine_state);
                        }

                        ActionBuilderState::Targets { .. } => {
                            move_on_click = false;
                            self.render_target_selection(ui, gui_state, engine_state);
                        }
                    },

                    Err(error) => {
                        // TODO: Would be cool if this was a pop up?
                        error!("Error building action: {:#?}", error);
                        self.builder = ActionBuilder::all(engine_state, self.builder.actor().id());
                    }
                }

                if move_on_click
                    && ui.is_mouse_clicked(MouseButton::Left)
                    && let Some(cursor_ray_result) = &gui_state.cursor_ray_result
                    && let Some(closest) = cursor_ray_result.closest()
                    && closest.kind == RaycastHitKind::World
                {
                    let movement_result = engine_state.submit_activity(Activity::Move {
                        entity: self.actor(),
                        goal: closest.poi,
                    });

                    match movement_result {
                        Ok(()) => {
                            debug!(
                                "Submitted movement for entity {:?} to point {:?}",
                                self.actor(),
                                closest.poi
                            );
                        }
                        Err(err) => {
                            error!("Failed to submit movement: {:?}", err);
                        }
                    }

                    gui_state.cursor_ray_result.take();
                }
            },
        );

        disabled_token.end();

        // TODO: Only works if you close the Action Bar, not if you just switch to another entity
        if !opened {
            gui_state.selected_entity.take();
            engine_state
                .event_dispatcher
                .remove_listener_by_id(&self.listener_id);
        }
    }
}

impl ActionBarWindow {
    pub fn new(engine_state: &mut EngineState, entity: Entity) -> Self {
        let invalidated = Arc::new(AtomicBool::new(false));
        let flag = Arc::clone(&invalidated);

        // Register a listerner to check if any effects applied to the entity give
        // new actions/spells, and if so invalidate the action bar so it can be rebuilt
        let listener = EventListener::new(
            EventFilter::new(|_event| {
                // I think we can just do all the filtering in the callback?
                true
            }),
            EventCallback::new(move |_engine_state, event, _source| match &event.kind {
                EventKind::ActionResult { result, actor, .. } => {
                    if let Some(actor) = actor
                        && actor.id() == entity
                    {
                        flag.store(true, Ordering::Relaxed);
                        return CallbackResult::None;
                    }

                    if result.target.id() == entity {
                        let components = result.components_kind(ActionResultComponentKind::Effect);
                        for component in components {
                            let ActionResultComponent::Effect(effect_result) = component else {
                                continue;
                            };
                            if let Some(effect) = EffectsRegistry::get(effect_result.root())
                                && !effect.actions.is_empty()
                                && effect_result.result != EffectResultKind::None
                            {
                                flag.store(true, Ordering::Relaxed);
                                return CallbackResult::None;
                            }
                        }
                    }

                    CallbackResult::None
                }

                EventKind::EquipmentChanged {
                    entity: event_entity,
                    item,
                    equipped,
                } if event_entity.id() == entity => {
                    flag.store(true, Ordering::Relaxed);
                    CallbackResult::None
                }

                EventKind::TurnBoundary {
                    entity: event_entity,
                    boundary,
                } if event_entity.id() == entity && *boundary == TurnBoundary::Start => {
                    flag.store(true, Ordering::Relaxed);
                    CallbackResult::None
                }

                _ => CallbackResult::None,
            }),
            ListenerSource::Other,
            false,
        )
        .with_kinds(vec![
            EventKindTag::ActionResult,
            EventKindTag::EquipmentChanged,
        ]);
        let listener_id = listener.id;

        engine_state.event_dispatcher.register_listener(listener);

        Self {
            builder: ActionBuilder::all(engine_state, entity),
            movement_preview: MovementPreview::new(entity),
            invalidated,
            listener_id,
        }
    }

    pub fn actor(&self) -> Entity {
        self.builder.actor().id()
    }

    pub fn is_disabled(&self, engine_state: &EngineState) -> bool {
        if let Some(encounter) = engine_state.encounter_for_entity(self.builder.actor().id()) {
            if encounter.current_entity() != self.builder.actor().id() {
                return true;
            }
            if let Some(prompt) = engine_state.next_prompt_entity(self.builder.actor().id())
                && matches!(prompt.kind, ActionPromptKind::Reactions { .. })
            {
                return true;
            }
        }

        if systems::helpers::get_component::<ActivityState>(&engine_state.world, self.actor())
            .is_acting()
        {
            return true;
        }

        false
    }

    fn render_actions(&mut self, ui: &imgui::Ui, engine_state: &mut EngineState) {
        ui.child_window("Actions")
            .child_flags(
                ChildFlags::ALWAYS_AUTO_RESIZE
                    | ChildFlags::AUTO_RESIZE_X
                    | ChildFlags::AUTO_RESIZE_Y,
            )
            .build(|| {
                ui.separator_with_text("Actions");

                ui.child_window("ActionsList")
                    .child_flags(
                        ChildFlags::ALWAYS_AUTO_RESIZE
                            | ChildFlags::AUTO_RESIZE_X
                            | ChildFlags::BORDERS,
                    )
                    .size([0.0, ACTION_LIST_HEIGHT])
                    .build(|| {
                        self.render_actions_list(ui, engine_state);
                    });
            });
    }

    fn render_actions_list(&mut self, ui: &imgui::Ui, engine_state: &mut EngineState) {
        let actor = self.builder.actor().id();

        let actions = match self.builder.state().ok().unwrap() {
            ActionBuilderState::Action { actions } => actions,
            _ => panic!("Invalid state for rendering actions list"),
        };

        let mut selected_action = None;

        for (action_id, contexts_and_costs) in actions {
            // The variant, if the action has any, is chosen in the next step
            let (contexts_usability, first_usable_context) =
                usable_contexts(engine_state, actor, action_id, None, contexts_and_costs);

            let disabled_token = ui.begin_disabled(first_usable_context.is_none());

            if ui.button(action_id.to_string()) {
                selected_action = Some(action_id.clone());
            }

            disabled_token.end();

            if ui.is_item_hovered_with_flags(HoveredFlags::ALLOW_WHEN_DISABLED) {
                ui.tooltip(|| {
                    let context_index = first_usable_context.unwrap_or(0);
                    let (context, cost) = &contexts_and_costs[context_index];
                    let usability = &contexts_usability[context_index];
                    (action_id, context, cost).render_with_context(
                        ui,
                        (&engine_state.world, actor, usability.as_ref().err(), None),
                    );
                });
            }
        }

        if let Some(action_id) = selected_action {
            self.builder.action(engine_state, &action_id);
        }
    }

    fn render_variants(&mut self, ui: &imgui::Ui, engine_state: &mut EngineState) {
        ui.child_window("Variants")
            .child_flags(
                ChildFlags::ALWAYS_AUTO_RESIZE
                    | ChildFlags::AUTO_RESIZE_X
                    | ChildFlags::AUTO_RESIZE_Y,
            )
            .build(|| {
                ui.separator_with_text("Variants");

                ui.child_window("VariantsList")
                    .child_flags(
                        ChildFlags::ALWAYS_AUTO_RESIZE
                            | ChildFlags::AUTO_RESIZE_X
                            | ChildFlags::BORDERS,
                    )
                    .size([0.0, ACTION_LIST_HEIGHT])
                    .build(|| {
                        self.render_variants_list(ui, engine_state);
                    });
            });
    }

    fn render_variants_list(&mut self, ui: &imgui::Ui, engine_state: &mut EngineState) {
        let ActionBuilderState::Variant {
            action,
            variants,
            contexts_and_costs,
        } = self.builder.state().ok().unwrap()
        else {
            panic!("Invalid state for rendering variants list");
        };

        let mut selected_variant = None;
        for variant_id in variants {
            if ui.button(variant_id.to_string()) {
                selected_variant = Some(variant_id.clone());
            }

            if ui.is_item_hovered_with_flags(HoveredFlags::ALLOW_WHEN_DISABLED) {
                ui.tooltip(|| {
                    let (contexts_usability, first_usable_context) = usable_contexts(
                        engine_state,
                        self.actor(),
                        action,
                        None,
                        contexts_and_costs,
                    );

                    let context_index = first_usable_context.unwrap_or(0);
                    let (context, cost) = &contexts_and_costs[context_index];
                    let usability = &contexts_usability[context_index];
                    (action, context, cost).render_with_context(
                        ui,
                        (
                            &engine_state.world,
                            self.actor(),
                            usability.as_ref().err(),
                            Some(variant_id),
                        ),
                    );
                });
            }
        }

        if let Some(variant_id) = selected_variant {
            self.builder.variant(&engine_state.world, &variant_id);
        }
    }

    fn render_end_turn(&self, ui: &imgui::Ui, engine_state: &mut EngineState) {
        let entity = self.builder.actor().id();
        if systems::combat::is_in_combat(&engine_state, entity) && ui.button("End Turn") {
            systems::combat::end_turn(engine_state, entity);
        }
    }

    fn render_resources(&self, ui: &imgui::Ui, engine_state: &mut EngineState) {
        ui.child_window("Resources")
            .child_flags(
                ChildFlags::ALWAYS_AUTO_RESIZE
                    | ChildFlags::AUTO_RESIZE_X
                    | ChildFlags::AUTO_RESIZE_Y,
            )
            .build(|| {
                let entity = self.builder.actor().id();

                ui.separator_with_text("Resources");
                systems::helpers::get_component::<ResourceMap>(&engine_state.world, entity)
                    .render(ui);

                ui.separator_with_text("Speed");
                systems::movement::speed(engine_state, entity).render(ui);
            });
    }

    fn render_context_selection(
        &mut self,
        ui: &imgui::Ui,
        gui_state: &mut GuiState,
        engine_state: &mut EngineState,
    ) {
        let actor = self.builder.actor().id();

        let (action, variant, contexts_and_costs) = match self.builder.state().ok().unwrap() {
            ActionBuilderState::Context {
                action,
                variant,
                contexts_and_costs,
            } => (action, variant, contexts_and_costs),
            _ => panic!("Invalid state for rendering context selection"),
        };

        TextSegments::new(vec![
            ("Select context for action:".to_string(), TextKind::Normal),
            (action.to_string(), TextKind::Action),
        ])
        .render(ui);

        let mut selected_context = None;

        for (i, (context, cost)) in contexts_and_costs.iter().enumerate() {
            if i > 0 {
                ui.same_line();
            }

            let disabled_token = ui.begin_disabled(
                systems::actions::action_usable(
                    engine_state,
                    actor,
                    action,
                    variant.as_ref(),
                    context,
                    cost,
                    &[],
                )
                .is_err(),
            );

            let clicked = if let Some(spell) = &context.spell {
                let level = spell.level;
                {
                    let style = ui.push_style_var(imgui::StyleVar::ButtonTextAlign([0.5, 0.5]));
                    let clicked = ui.button_with_size(roman_numeral(level), [30.0, 30.0]);
                    style.pop();
                    clicked
                }
            } else if context.attack.is_some() {
                let label = if let Some(slot) = context.equipped_slot() {
                    format!("{}", slot)
                } else {
                    "Unarmed".to_string()
                };
                render_button_with_padding(ui, label.as_str(), [10.0, 10.0])
            } else {
                render_button_with_padding(ui, "Default", [10.0, 10.0])
            };

            if clicked {
                selected_context = Some(i);
            }

            disabled_token.end();

            if ui.is_item_hovered() {
                ui.tooltip(|| {
                    (action, context, cost).render_with_context(
                        ui,
                        (&engine_state.world, actor, None, variant.as_ref()),
                    );
                });
            }
        }

        ui.separator();

        if let Some(context_index) = selected_context {
            self.builder
                .context_index(&engine_state.world, context_index);
        }

        self.right_click_cancel(ui, gui_state, engine_state);
    }

    fn right_click_cancel(
        &mut self,
        ui: &imgui::Ui,
        gui_state: &mut GuiState,
        engine_state: &mut EngineState,
    ) {
        let right_click_cancel =
            if gui_state.cursor_ray_result.is_some() && ui.is_mouse_clicked(MouseButton::Right) {
                gui_state.cursor_ray_result.take();
                true
            } else {
                false
            };

        if ui.button("Cancel") || right_click_cancel {
            self.builder = ActionBuilder::all(engine_state, self.builder.actor().id());
        }
    }

    fn render_target_selection(
        &mut self,
        ui: &imgui::Ui,
        gui_state: &mut GuiState,
        engine_state: &mut EngineState,
    ) {
        let action = match self.builder.state().ok().unwrap() {
            ActionBuilderState::Targets { action, .. } => action,
            _ => panic!("Invalid state for rendering target selection"),
        };
        let num_targets = action.targets.len();

        let targeting_context =
            systems::actions::targeting_context_data(&engine_state.world, action);

        let mut submit = Self::render_targeting_ui(ui, action, &targeting_context);

        Self::render_range_preview(gui_state, engine_state, action, &targeting_context);

        if !ui.io().want_capture_mouse {
            self.handle_cursor_targeting(
                ui,
                gui_state,
                engine_state,
                num_targets,
                targeting_context,
                &mut submit,
            );
        }

        if submit {
            gui_state.cursor_ray_result.take();
            // TODO: Could be cleaner
            let action = match self.builder.state() {
                Ok(ActionBuilderState::Targets { action, .. }) => action.clone(),
                other => panic!("Invalid state for submitting action: {:#?}", other),
            };
            let result = self.builder.perform(engine_state);
            match result {
                Ok(()) => {
                    info!("Successfully submitted action: {:?}", action);
                }
                Err(err) => {
                    error!("Failed to submit action: {:?}", err);
                }
            }
            self.builder = ActionBuilder::all(engine_state, self.builder.actor().id());
        }

        self.right_click_cancel(ui, gui_state, engine_state);
    }

    fn handle_cursor_targeting(
        &mut self,
        ui: &imgui::Ui,
        gui_state: &mut GuiState,
        engine_state: &mut EngineState,
        num_targets: usize,
        targeting_context: TargetingContext,
        submit: &mut bool,
    ) {
        // TODO: Avoid cloning every frame
        let Some(cursor_ray_result) = &gui_state.cursor_ray_result.clone() else {
            return;
        };

        match &targeting_context.kind {
            TargetingKind::SelfTarget => {
                if ui.is_mouse_clicked(MouseButton::Left) {
                    *submit = true;
                }
            }

            TargetingKind::Single => {
                self.handle_single_target(ui, gui_state, engine_state, submit, cursor_ray_result);
            }

            TargetingKind::Multiple { max_targets, .. } => {
                ui.tooltip(|| {
                    ui.text("Targets:");
                    ui.same_line();
                    render_capacity_meter(
                        ui,
                        "action_bar_target_capacity",
                        num_targets,
                        *max_targets,
                    );
                });

                if num_targets > 0 && ui.is_mouse_clicked(MouseButton::Right) {
                    gui_state.cursor_ray_result.take();
                    self.builder.remove_latest_target();
                    return;
                }

                let Some(closest) = cursor_ray_result.closest() else {
                    return;
                };

                let target = closest.target_instance(&engine_state.world);

                let action = match self.builder.state().ok().unwrap() {
                    ActionBuilderState::Targets { action, .. } => action.clone(),
                    _ => panic!("Invalid state for single target selection"),
                };

                let mut targets = action.targets.clone();
                targets.push(target.clone());

                // Calculate line of sight manually so we can render the raycast
                let line_of_sight = systems::geometry::line_of_sight_entity_target(
                    &engine_state.world,
                    &engine_state.geometry,
                    self.actor(),
                    &target,
                    &targeting_context.line_of_sight,
                );
                line_of_sight.render(ui, gui_state);

                let usable_on_target = systems::actions::action_usable_on_targets(
                    engine_state,
                    self.actor(),
                    &action.action_id,
                    action.variant.as_ref(),
                    &action.context,
                    &action.resource_cost,
                    &[target.clone()],
                    &[],
                );

                match usable_on_target {
                    Ok(()) => {}
                    Err(err) => {
                        if let ActionUsabilityError::TargetingError(targeting_error) = err {
                            match targeting_error {
                                // We can recover from these two (hopefully) with path_to_target
                                TargetingError::OutOfRange { .. }
                                | TargetingError::NoLineOfSight { .. } => {}

                                other => {
                                    ui.tooltip(|| {
                                        other.render(ui);
                                    });
                                    return;
                                }
                            }
                        } else {
                            ui.tooltip(|| {
                                err.render(ui);
                            });
                            return;
                        }
                    }
                };

                render_target_chance_tooltips(ui, engine_state, &action, &target);

                if ui.is_mouse_clicked(MouseButton::Left) {
                    self.builder.target(engine_state, target);
                    gui_state.cursor_ray_result.take();
                    if num_targets + 1 == *max_targets {
                        *submit = true;
                    }
                }
            }

            TargetingKind::Area {
                shape,
                fixed_on_actor,
                ..
            } => {
                let Some(closest) = cursor_ray_result.closest() else {
                    return;
                };

                let shape_transform = shape.parry3d_shape(
                    &engine_state.world,
                    self.actor(),
                    *fixed_on_actor,
                    &closest.poi,
                );

                match shape_transform.shape.shape_type() {
                    ShapeType::Ball => {
                        let ball = shape_transform.shape.as_ball().unwrap();
                        let mut center: [f32; 3] = shape_transform.transform.translation.into();
                        center[1] += 0.1; // Lift the center slightly above the ground to avoid z-fighting
                        gui_state
                            .line_renderer
                            .add_circle(center, ball.radius, Color::White);
                    }

                    _ => {
                        shape_transform.render_with_context(
                            ui,
                            gui_state,
                            (
                                Color::White.into(),
                                &MeshRenderMode::WireFrameOnly {
                                    color: Color::White.into(),
                                    width: 0.1,
                                },
                            ),
                        );
                    }
                }

                let action = match self.builder.state().ok().unwrap() {
                    ActionBuilderState::Targets { action, .. } => action,
                    _ => panic!("Invalid state for area targeting"),
                };

                let target = closest.target_instance(&engine_state.world);

                render_target_chance_tooltips(ui, engine_state, action, &target);

                let displacement = get_displacement_component(engine_state, action);

                let affected_entities = systems::actions::get_targeted_entities(
                    engine_state,
                    action,
                    Some(vec![target.clone()]),
                );

                for entity in affected_entities {
                    gui_state.creature_render_mode.insert(
                        entity,
                        MeshRenderMode::MeshWithWireFrame {
                            color: [0.0, 1.0, 0.0, 0.5],
                            width: 3.0,
                        },
                    );

                    if let Some(displacement) = &displacement
                        && let Some(displacement) =
                            displacement.instantiate(engine_state, action, entity)
                    {
                        displacement.render(ui, gui_state);
                    }
                }

                if *fixed_on_actor {
                    if ui.is_mouse_clicked(MouseButton::Left) {
                        self.builder.target(engine_state, target);
                        *submit = true;
                    }
                } else {
                    self.handle_single_target(
                        ui,
                        gui_state,
                        engine_state,
                        submit,
                        cursor_ray_result,
                    );
                }
            }
        }
    }

    fn handle_single_target(
        &mut self,
        ui: &imgui::Ui,
        gui_state: &mut GuiState,
        engine_state: &mut EngineState,
        submit: &mut bool,
        cursor_ray_result: &systems::geometry::RaycastResult,
    ) {
        let Some(closest) = cursor_ray_result.closest() else {
            return;
        };

        let mut action = match self.builder.state().ok().unwrap() {
            ActionBuilderState::Targets { action, .. } => action.clone(),
            _ => panic!("Invalid state for single target selection"),
        };

        let target = closest.target_instance(&engine_state.world);

        let usable_on_target = systems::actions::action_usable_on_targets(
            engine_state,
            self.actor(),
            &action.action_id,
            action.variant.as_ref(),
            &action.context,
            &action.resource_cost,
            &[target.clone()],
            &[],
        );

        match usable_on_target {
            Ok(()) => {}
            Err(err) => {
                if let ActionUsabilityError::TargetingError(targeting_error) = err {
                    match targeting_error {
                        // We can recover from these two (hopefully) with path_to_target
                        TargetingError::OutOfRange { .. }
                        | TargetingError::NoLineOfSight { .. } => {}

                        other => {
                            ui.tooltip(|| {
                                other.render(ui);
                            });
                            return;
                        }
                    }
                } else {
                    ui.tooltip(|| {
                        err.render(ui);
                    });
                    return;
                }
            }
        };

        render_target_chance_tooltips(ui, engine_state, &action, &target);

        if let TargetInstance::Entity { entity, .. } = &target {
            let displacement = get_displacement_component(engine_state, &action);

            if let Some(displacement) = &displacement
                && let Some(displacement) =
                    displacement.instantiate(engine_state, &action, entity.id())
            {
                displacement.render(ui, gui_state);
            }
        }

        action.targets.push(target.clone());

        match systems::movement::path_to_target(engine_state, &action) {
            Ok(path_result) => {
                match path_result {
                    TargetPathFindingResult::AlreadyInRange(line_of_sight_result) => {
                        line_of_sight_result.render(ui, gui_state);
                    }

                    TargetPathFindingResult::PathFound(path_in_range_of_point_result) => {
                        let Some(goal) = path_in_range_of_point_result.path_result.taken_path.end()
                        else {
                            return;
                        };

                        self.movement_preview
                            .update(ui, gui_state, engine_state, Some(*goal));
                        self.movement_preview
                            .render_with_context(ui, gui_state, engine_state);

                        if let Some(shape_at_point) = systems::geometry::get_shape_at_point(
                            &engine_state.world,
                            &engine_state.geometry,
                            action.actor.id(),
                            goal,
                        ) && let Some(mesh) = gui_state
                            .mesh_cache
                            .get(&get_mesh_key(&shape_at_point.shape))
                        {
                            let color = Color::White.with_alpha(0.75);
                            mesh.draw(
                                gui_state.ig_renderer.gl_context(),
                                &gui_state.program,
                                &shape_at_point.transform.to_homogeneous(),
                                color,
                                &MeshRenderMode::WireFrameOnly { color, width: 2.0 },
                            );
                        }

                        if path_in_range_of_point_result.path_result.reaches_goal() {
                            path_in_range_of_point_result
                                .line_of_sight_result
                                .render(ui, gui_state);
                        } else {
                            ui.tooltip(|| {
                                TextSegment::new("Cannot reach target".to_string(), TextKind::Red)
                                    .render(ui);
                            });
                            return;
                        }
                    }
                }

                if ui.is_mouse_clicked(MouseButton::Left) {
                    self.builder.target(engine_state, target);
                    *submit = true;
                }
            }

            Err(path_error) => {
                ui.tooltip(|| {
                    TextSegment::new(format!("Cannot target: {path_error:#?}"), TextKind::Red)
                        .render(ui);
                });
            }
        }
    }

    fn render_targeting_ui(
        ui: &imgui::Ui,
        action: &ActionData,
        targeting_context: &TargetingContext,
    ) -> bool {
        if !ui.io().want_capture_mouse {
            ui.tooltip(|| {
                ui.separator_with_text(action.action_id.to_string());
            });
        }

        TextSegments::new(vec![
            ("Select targets for action:".to_string(), TextKind::Normal),
            (action.action_id.to_string(), TextKind::Action),
        ])
        .render(ui);

        ui.separator();

        targeting_context.kind.render(ui);

        ui.separator();

        render_button_disabled_conditionally(
            ui,
            "Confirm Targets",
            [0.0, 0.0],
            action.targets.is_empty(),
            "Must select at least one target",
        )
    }

    fn render_range_preview(
        gui_state: &mut GuiState,
        engine_state: &mut EngineState,
        action: &ActionData,
        targeting_context: &TargetingContext,
    ) {
        let normal_range = targeting_context.range.normal().get::<meter>();
        let max_range = targeting_context.range.max().get::<meter>();
        // Take the size of the actor into account when rendering the range.
        // This is mostly relevant for melee attacks
        let Some(actor_shape) =
            systems::geometry::get_shape(&engine_state.world, action.actor.id())
        else {
            return;
        };
        let Some(actor_capsule) = actor_shape.shape.as_capsule() else {
            return;
        };
        let actor_radius = actor_capsule.radius;
        let mut actor_position: [f32; 3] = actor_shape.translation().into();
        // Put the circle on the ground, but avoid z-fighting
        actor_position[1] -= actor_capsule.half_height() + 0.1;

        gui_state.line_renderer.add_circle(
            actor_position,
            actor_radius + normal_range,
            Color::White,
        );
        if normal_range < max_range {
            gui_state.line_renderer.add_circle(
                actor_position,
                actor_radius + max_range,
                Color::Gray,
            );
        }
    }
}

fn usable_contexts(
    engine_state: &EngineState,
    actor: Entity,
    action_id: &ActionId,
    variant_id: Option<&ActionVariantId>,
    contexts_and_costs: &Vec<(ActionContext, ResourceAmountMap)>,
) -> (Vec<Result<(), ActionUsabilityError>>, Option<usize>) {
    let mut contexts_usability = Vec::new();
    let mut first_usable_context = None;

    for (i, (context, cost)) in contexts_and_costs.iter().enumerate() {
        let usability = systems::actions::action_usable(
            engine_state,
            actor,
            action_id,
            variant_id,
            context,
            cost,
            &[ActionUsabilityCheck::Variant],
        );
        if usability.is_ok() && first_usable_context.is_none() {
            first_usable_context.replace(i);
        }
        contexts_usability.push(usability);
    }

    (contexts_usability, first_usable_context)
}

impl ImguiRenderable for TargetingError {
    fn render(&self, ui: &imgui::Ui) {
        match self {
            TargetingError::NoTargetsProvided => {
                TextSegment::new("No targets provided".to_string(), TextKind::Red).render(ui)
            }

            TargetingError::ExceedsMaxTargets => TextSegment::new(
                "Exceeds maximum number of targets".to_string(),
                TextKind::Red,
            )
            .render(ui),

            TargetingError::NotSelf { .. } => {
                TextSegment::new("Must target self".to_string(), TextKind::Red).render(ui)
            }

            TargetingError::DuplicateTargetNotAllowed { target } => TextSegment::new(
                format!("Duplicate target not allowed: {target:?}"),
                TextKind::Red,
            )
            .render(ui),

            TargetingError::OutOfRange {
                distance,
                max_range,
                ..
            } => TextSegments::new(vec![(
                format!(
                    "Out of range ({:.1} m/{:.1} m)",
                    distance.get::<meter>(),
                    max_range.get::<meter>()
                ),
                TextKind::Red,
            )])
            .render(ui),

            TargetingError::NoLineOfSight { .. } => {
                TextSegment::new("No line of sight".to_string(), TextKind::Red).render(ui)
            }

            TargetingError::InvalidTarget {
                violated_filters, ..
            } => TextSegment::new(
                format!(
                    "Invalid target: {}",
                    violated_filters
                        .iter()
                        .map(|f| format!("{f:?}"))
                        .collect::<Vec<_>>()
                        .join(", ")
                ),
                TextKind::Red,
            )
            .render(ui),
        }
    }
}

/// Renders "hit chance" or "success chance" tooltips depending on action condition.
/// Only runs when the hovered potential target is an Entity.
fn render_target_chance_tooltips(
    ui: &imgui::Ui,
    engine_state: &mut EngineState,
    action: &ActionData,
    target: &TargetInstance,
) {
    let TargetInstance::Entity { entity, .. } = target else {
        return;
    };

    let Some(action_def) = systems::actions::get_action(&action.action_id) else {
        return;
    };

    for phase in action_def.kind().phases(action.variant.as_ref()) {
        match &phase.condition {
            ActionCondition::AttackRoll(attack_roll) => {
                render_attack_hit_chance_tooltip(
                    ui,
                    engine_state,
                    action,
                    entity.id(),
                    attack_roll,
                );
            }
            ActionCondition::SavingThrow(saving_throw) => {
                render_save_success_chance_tooltip(
                    ui,
                    engine_state,
                    action,
                    entity.id(),
                    saving_throw,
                );
            }
            _ => {}
        }
    }
}

fn render_attack_hit_chance_tooltip(
    ui: &imgui::Ui,
    engine_state: &mut EngineState,
    action: &ActionData,
    target: Entity,
    attack_roll_fn: &Arc<AttackRollFunction>,
) {
    let (_source, mut attack_roll) = attack_roll_fn(
        &engine_state.world,
        action.actor.id(),
        target,
        &action.context,
    );
    attack_roll.set_action(action.action_id.clone());

    systems::d20::preview_attack_roll(engine_state, action.actor.id(), target, &mut attack_roll);

    let target_ac = systems::loadout::armor_class(engine_state, target);

    let hit_chance = attack_roll
        .success_probability(target_ac.total() as u32)
        .scale(100.0);

    ui.tooltip(|| {
        ui.separator_with_text("Hit chance");

        render_forced_outcome_or_advantage(ui, &attack_roll, hit_chance, false);

        ui.separator();

        ui.child_window("Attack Roll")
            .child_flags(
                ChildFlags::ALWAYS_AUTO_RESIZE
                    | ChildFlags::AUTO_RESIZE_X
                    | ChildFlags::AUTO_RESIZE_Y
                    | ChildFlags::BORDERS,
            )
            .size([0.0, 0.0])
            .build(|| {
                ui.separator_with_text("Attack Roll");
                render_d20_modifiers(ui, attack_roll);
            });

        ui.child_window("Armor Class")
            .child_flags(
                ChildFlags::ALWAYS_AUTO_RESIZE
                    | ChildFlags::AUTO_RESIZE_X
                    | ChildFlags::AUTO_RESIZE_Y
                    | ChildFlags::BORDERS,
            )
            .size([0.0, 0.0])
            .build(|| {
                ui.separator_with_text("Armor Class");

                TextSegments::new([
                    ("Total:", TextKind::Details),
                    (&format!("{}", target_ac.total()), TextKind::Normal),
                ])
                .render(ui);

                target_ac
                    .modifiers()
                    .render_with_context(ui, ModifierRenderMode::List(true));
            });
    });
}

fn render_save_success_chance_tooltip(
    ui: &imgui::Ui,
    engine_state: &mut EngineState,
    action: &ActionData,
    target: Entity,
    saving_throw_fn: &Arc<SavingThrowFunction>,
) {
    let saving_throw_dc = saving_throw_fn(&engine_state.world, action.actor.id(), &action.context);

    let result = systems::d20::check_no_event(
        engine_state,
        target,
        &saving_throw_dc,
        Some(&action.action_id),
    );

    let save_chance = result
        .check
        .success_probability(saving_throw_dc.total() as u32);

    let success_chance = Range {
        min: (1.0 - save_chance.min),
        max: (1.0 - save_chance.max),
    }
    .scale(100.0);

    ui.tooltip(|| {
        ui.separator_with_text("Hit chance");

        render_forced_outcome_or_advantage(ui, &result.check, success_chance, true);

        ui.separator();

        ui.child_window("Difficulty Class")
            .child_flags(
                ChildFlags::ALWAYS_AUTO_RESIZE
                    | ChildFlags::AUTO_RESIZE_X
                    | ChildFlags::AUTO_RESIZE_Y
                    | ChildFlags::BORDERS,
            )
            .size([0.0, 0.0])
            .build(|| {
                ui.separator_with_text("Difficulty Class");

                TextSegments::new([
                    ("Total:", TextKind::Details),
                    (&format!("{}", saving_throw_dc.total()), TextKind::Normal),
                ])
                .render(ui);

                let D20CheckDC::SavingThrow { dc, .. } = &saving_throw_dc else {
                    panic!("Expected saving throw DC");
                };
                dc.render_with_context(ui, ModifierRenderMode::List(true));
            });

        ui.child_window("Saving Throw")
            .child_flags(
                ChildFlags::ALWAYS_AUTO_RESIZE
                    | ChildFlags::AUTO_RESIZE_X
                    | ChildFlags::AUTO_RESIZE_Y
                    | ChildFlags::BORDERS,
            )
            .size([0.0, 0.0])
            .build(|| {
                ui.separator_with_text("Saving Throw");
                render_d20_modifiers(ui, result.check);
            });
    });
}

fn render_d20_modifiers(ui: &imgui::Ui, d20_check: D20Check) {
    TextSegments::new([
        ("Total:", TextKind::Details),
        (&d20_check.modifiers().range().to_string(), TextKind::Normal),
    ])
    .render(ui);

    d20_check
        .modifiers()
        .render_with_context(ui, ModifierRenderMode::List(true));
}

fn render_forced_outcome_or_advantage(
    ui: &imgui::Ui,
    d20_check: &D20Check,
    hit_chance: Range<f32>,
    reverse_text_color: bool,
) {
    if let Some((source, outcome)) = d20_check.forced_outcome() {
        render_forced_outcome(ui, hit_chance, source, outcome, reverse_text_color);
    } else {
        render_advantage(ui, d20_check, hit_chance, reverse_text_color);
    }
}

fn render_advantage(
    ui: &imgui::Ui,
    d20_check: &D20Check,
    hit_chance: Range<f32>,
    reverse_text_color: bool,
) {
    TextSegment::new(
        hit_chance_string(hit_chance),
        d20_roll_mode_text_kind(d20_check, reverse_text_color),
    )
    .render(ui);

    let forgone = d20_check.advantage_tracker().forgone();

    let is_forgone = forgone.is_some();

    if is_forgone {
        TextSegment::new(
            format!("Advantage forgone by {}", forgone.as_ref().unwrap()),
            TextKind::Details,
        )
        .render(ui);
    }

    for (source, advantage_type) in d20_check.advantage_tracker().summary() {
        // Advantage that has been forgone is still listed, so you can see what was
        // given up
        let advantage_text_kind = match advantage_type {
            AdvantageType::Advantage if is_forgone => TextKind::Details,
            AdvantageType::Advantage => TextKind::Green,
            AdvantageType::Disadvantage => TextKind::Red,
        };

        let label = if is_forgone {
            format!("{} (forgone)", advantage_type)
        } else {
            advantage_type.to_string()
        };

        let mut advantage_text = Vec::new();

        if reverse_text_color && !is_forgone {
            advantage_text.push((label, reverse_text_kind(advantage_text_kind)));
        } else {
            advantage_text.push((label, advantage_text_kind));
        }

        advantage_text.push((source.to_string(), TextKind::Details));

        TextSegments::new(advantage_text).render(ui);
    }
}

fn d20_roll_mode_text_kind(d20_check: &D20Check, reverse_text_color: bool) -> TextKind {
    let text_kind = match d20_check.advantage_tracker().roll_mode() {
        RollMode::Normal => TextKind::Normal,
        RollMode::Advantage => TextKind::Green,
        RollMode::Disadvantage => TextKind::Red,
    };

    if reverse_text_color {
        reverse_text_kind(text_kind)
    } else {
        text_kind
    }
}

fn render_forced_outcome(
    ui: &imgui::Ui,
    hit_chance: Range<f32>,
    source: &ModifierSource,
    outcome: &D20CheckOutcome,
    reverse_text_color: bool,
) {
    let text_kind = d20_outcome_text_kind(outcome, reverse_text_color);

    TextSegment::new(hit_chance_string(hit_chance), text_kind.clone()).render(ui);

    TextSegments::new(vec![
        (outcome.to_string(), text_kind),
        (source.to_string(), TextKind::Details),
    ])
    .render(ui);
}

fn hit_chance_string(hit_chance: Range<f32>) -> String {
    if hit_chance.is_single() {
        format!("{:.0}%", hit_chance.min.floor())
    } else {
        format!(
            "{:.0}-{:.0}%",
            hit_chance.min.floor(),
            hit_chance.max.floor()
        )
    }
}

fn d20_outcome_text_kind(outcome: &D20CheckOutcome, reverse_text_color: bool) -> TextKind {
    let text_kind = match outcome {
        D20CheckOutcome::Success | D20CheckOutcome::CriticalSuccess => TextKind::Green,
        D20CheckOutcome::Failure | D20CheckOutcome::CriticalFailure => TextKind::Red,
    };

    if reverse_text_color {
        reverse_text_kind(text_kind)
    } else {
        text_kind
    }
}

fn reverse_text_kind(text_kind: TextKind) -> TextKind {
    match text_kind {
        TextKind::Green => TextKind::Red,
        TextKind::Red => TextKind::Green,
        other => other,
    }
}

fn get_displacement_component(
    engine_state: &EngineState,
    action_data: &ActionData,
) -> Option<DisplacementTemplate> {
    let action = systems::actions::get_action(&action_data.action_id)?;
    for phase in action.kind().phases(action_data.variant.as_ref()) {
        for component in phase.payload.components() {
            if let ActionPayloadComponent::Displacement(displacement_fn) = component {
                return Some(displacement_fn(
                    &engine_state.world,
                    action_data.actor.id(),
                    &action_data.context,
                ));
            }
        }
    }

    None
}

impl Renderable for Displacement {
    fn render(&self, _ui: &imgui::Ui, gui_state: &mut GuiState) {
        match self {
            Displacement::Teleport => { /* Nothing to render */ }
            Displacement::Push { trajectory } | Displacement::Pull { trajectory } => {
                gui_state
                    .line_renderer
                    .add_parabola(trajectory, Color::White);
            }
        }
    }
}
