use std::thread;

use imgui::{ChildFlags, MouseButton};
use nat20_core::{
    components::{
        activity::ActivityState,
        health::{hit_points::HitPoints, life_state::LifeState},
        id::Name,
        items::inventory::ItemContainer,
    },
    engine::{
        action_prompt::ActionPromptKind,
        command::{Command, DebugCommand},
        engine_state::EngineState,
        event::EventScope,
        geometry::{WorldGeometry, WorldGeometrySource},
    },
    entities::item::WorldItem,
    registry::registry::ItemsRegistry,
    systems::{
        self,
        entities::EntityKind,
        geometry::{RaycastFilter, RaycastHitKind, RaycastMode},
    },
};
use nat20_net::{
    client::{Client, ClientStatus},
    connection::Connection,
    server::Server,
};
use parry3d::na::{Matrix4, Point3};
use strum::IntoEnumIterator;
use tracing::error;

use crate::{
    render::{
        common::{
            colors::Color,
            utils::{Renderable, RenderableMutWithContext, RenderableWithContext},
        },
        ui::{
            engine::LogLevel,
            entities::render_if_present,
            text::item_rarity_color,
            utils::{
                ImguiRenderable, ImguiRenderableMutWithContext, ImguiRenderableWithContext,
                render_button_disabled_conditionally, render_uniform_buttons_with_padding,
            },
        },
        world::{
            camera::OrbitCamera,
            mesh::{Mesh, MeshRenderMode},
        },
    },
    state::{self, gui_state::GuiState, smooth_poses::SmoothPoses},
    windows::{
        action_bar::action_bar::ActionBarWindow,
        anchor::{self, AUTO_RESIZE, WindowManager},
        creature_debug::CreatureDebugWindow,
        creature_right_click::CreatureRightClickWindow,
        encounter::EncounterWindow,
        engine_state_debug::EngineStateDebugWindow,
        level_up::LevelUpWindow,
        line_of_sight_debug::LineOfSightDebugWindow,
        navigation_debug::NavigationDebugWindow,
        reactions::ReactionsWindow,
        save_load::SaveLoadWindow,
        spawn_predefined::SpawnPredefinedWindow,
        world_item_right_click::WorldItemRightClickWindow,
    },
};

pub enum MainMenuState {
    World {
        /// The game itself runs on a server, this only knows what it told us
        client: Client,
        auto_scroll_event_log: bool,
        log_level: LogLevel,
        log_source: usize,
        encounter: Option<EncounterWindow>,
        level_up: Option<LevelUpWindow>,
        spawn_predefined: Option<SpawnPredefinedWindow>,
        creature_debug: Option<CreatureDebugWindow>,
        creature_right_click: Option<CreatureRightClickWindow>,
        world_item_right_click: Option<WorldItemRightClickWindow>,
        action_bar: Option<ActionBarWindow>,
        reactions: ReactionsWindow,
        navigation_debug: NavigationDebugWindow,
        line_of_sight_debug: LineOfSightDebugWindow,
        engine_state_debug: EngineStateDebugWindow,
        save_load: Option<SaveLoadWindow>,
    },
}

pub struct MainMenuWindow {
    state: MainMenuState,
}

impl MainMenuWindow {
    pub fn new() -> Self {
        // TODO: I guess we should save/load this from/to a config file
        let mut initial_config = rerecast::ConfigBuilder::default();
        initial_config.agent_radius = 0.5;
        initial_config.cell_size_fraction = 8.0;
        initial_config.min_region_size = 4;
        initial_config.max_vertices_per_polygon = 4;

        Self {
            state: MainMenuState::World {
                auto_scroll_event_log: true,
                log_level: LogLevel::Info,
                log_source: 0,
                client: host_game(),
                encounter: None,
                level_up: None,
                spawn_predefined: None,
                creature_debug: None,
                creature_right_click: None,
                world_item_right_click: None,
                action_bar: None,
                reactions: ReactionsWindow::new(),
                navigation_debug: NavigationDebugWindow::new(&initial_config),
                line_of_sight_debug: LineOfSightDebugWindow::new(),
                engine_state_debug: EngineStateDebugWindow::new(),
                save_load: None,
            },
        }
    }

    pub fn render(&mut self, ui: &imgui::Ui, gui_state: &mut GuiState) {
        match &mut self.state {
            MainMenuState::World {
                client,
                auto_scroll_event_log,
                log_level,
                log_source,
                encounter,
                level_up,
                spawn_predefined,
                creature_debug,
                creature_right_click,
                world_item_right_click,
                action_bar,
                reactions,
                navigation_debug,
                line_of_sight_debug,
                engine_state_debug,
                save_load,
            } => {
                client.set_paused(
                    !*gui_state
                        .settings
                        .get::<bool>(state::parameters::UPDATE_ENGINE_STATE),
                );

                client.set_debugging(
                    *gui_state
                        .settings
                        .get::<bool>(state::parameters::RENDER_ENGINE_STATE_DEBUG),
                );

                let update = client.update();
                for rejected in update.rejected {
                    // TODO: Show this to the player
                    error!("{:?} was rejected: {}", rejected.id, rejected.reason);
                }
                if update.new_world {
                    // These refer to entities and events of the previous one
                    gui_state.selected_entity = None;
                    gui_state.smooth_poses.clear();
                    *log_source = 0;
                    *encounter = None;
                    *creature_debug = None;
                    *creature_right_click = None;
                    *world_item_right_click = None;
                    *action_bar = None;
                    *reactions = ReactionsWindow::new();
                    *save_load = None;
                    // It can be on a different level
                    gui_state.mesh_cache.remove("world");
                    gui_state.mesh_cache.remove("navmesh");
                }

                let (player, engine_state) = match (client.status(), client.replica()) {
                    (ClientStatus::Joined { player }, Some(replica)) => (*player, replica),

                    (ClientStatus::Disconnected { reason }, _) => {
                        let reason = reason.as_deref().unwrap_or("Lost the server");
                        Self::render_message(ui, gui_state, "Disconnected", reason);
                        return;
                    }

                    (ClientStatus::Joining | ClientStatus::Joined { .. }, _) => {
                        Self::render_message(ui, gui_state, "Loading", "Loading the world...");
                        return;
                    }
                };

                let mut commands = Vec::new();

                engine_state_debug.render_mut_with_context(
                    ui,
                    gui_state,
                    (engine_state, client.debug_info(), &mut commands),
                );

                gui_state
                    .smooth_poses
                    .update(&engine_state.world, ui.io().delta_time);

                // Creatures can be despawned or change hands at any time, so check before
                // the render functions try to access them
                let is_gone = |entity| !engine_state.world.contains(entity);
                gui_state.selected_entity = gui_state.selected_entity.filter(|entity| {
                    systems::control::controller(&engine_state.world, *entity) == Some(player)
                });
                creature_debug.take_if(|window| is_gone(window.creature));
                creature_right_click.take_if(|window| is_gone(window.entity));

                navigation_debug.render_mut_with_context(
                    ui,
                    gui_state,
                    (engine_state, &mut commands),
                );
                line_of_sight_debug.render_mut_with_context(ui, gui_state, engine_state);

                gui_state.camera.render_mut_with_context(
                    ui,
                    (
                        engine_state,
                        gui_state
                            .settings
                            .get_mut::<bool>(state::parameters::RENDER_CAMERA_DEBUG),
                        &mut gui_state.window_manager,
                    ),
                );

                // Make the raycast result available to the other parts of the UI
                // If anyone of them want to use a mouse click, e.g. spawning a
                // creature at the cursor, they should .take() it
                gui_state.cursor_ray_result = if ui.io().want_capture_mouse {
                    None
                } else if let Some(ray_from_cursor) = gui_state.camera.ray_from_cursor() {
                    systems::geometry::raycast(
                        &engine_state.world,
                        &engine_state.geometry,
                        &RaycastMode::Ray(ray_from_cursor),
                        &RaycastFilter::All,
                    )
                } else {
                    None
                };

                let window_manager_ptr =
                    unsafe { &mut *(&mut gui_state.window_manager as *mut WindowManager) };

                window_manager_ptr.render_window(
                    ui,
                    "World",
                    &anchor::TOP_LEFT,
                    AUTO_RESIZE,
                    &mut true,
                    || {
                        Self::render_world_menu(
                            ui,
                            gui_state,
                            engine_state,
                            level_up,
                            spawn_predefined,
                            encounter,
                            creature_debug,
                            save_load,
                            log_source,
                            &mut commands,
                        );
                    },
                );

                if let Some(entity) = gui_state.selected_entity {
                    if (action_bar.is_some() && action_bar.as_ref().unwrap().actor() != entity)
                        || action_bar.is_none()
                    {
                        action_bar.replace(ActionBarWindow::new(engine_state, entity));
                    }

                    if !reactions.is_active()
                        && let Some(prompt) = engine_state.next_prompt_entity(entity)
                        && let ActionPromptKind::Reactions { event, options } = &prompt.kind
                    {
                        reactions.activate(prompt.id, event, options);
                    }
                } else {
                    *action_bar = None;
                }

                Self::render_event_log(
                    ui,
                    &mut gui_state.window_manager,
                    engine_state,
                    auto_scroll_event_log,
                    log_level,
                    log_source,
                );

                let mut ended_encounter = None;
                for (id, encounter) in &engine_state.encounters {
                    gui_state.window_manager.render_window(
                        ui,
                        &format!("Encounter {:?}", id),
                        &anchor::CENTER_LEFT,
                        AUTO_RESIZE,
                        &mut true,
                        || {
                            encounter.render_with_context(ui, engine_state);

                            if ui.button("End Encounter") {
                                ended_encounter = Some(*id);
                            }
                        },
                    );
                }
                if let Some(id) = ended_encounter {
                    commands.push(Command::Debug(DebugCommand::EndEncounter { id }));
                }

                if let Some(action_bar) = action_bar {
                    action_bar.render_mut_with_context(
                        ui,
                        gui_state,
                        (engine_state, &mut commands),
                    );
                }
                reactions.render_mut_with_context(
                    ui,
                    gui_state,
                    (engine_state, &mut commands, player),
                );

                let mut take_ray_result = false;
                if let Some(raycast) = &gui_state.cursor_ray_result
                    && let Some(closest) = raycast.closest()
                {
                    match &closest.kind {
                        RaycastHitKind::Entity { entity, kind } => {
                            take_ray_result = true;
                            // Highlight the entity under the cursor
                            gui_state.creature_render_mode.insert(
                                *entity,
                                MeshRenderMode::MeshWithWireFrame {
                                    color: Color::White.into(),
                                    width: 2.0,
                                },
                            );

                            match kind {
                                EntityKind::Projectile => {}

                                EntityKind::WorldItem => {
                                    let world_item = systems::helpers::get_component::<WorldItem>(
                                        &engine_state.world,
                                        *entity,
                                    );

                                    ui.tooltip_text(world_item.item.to_string());

                                    if ui.is_mouse_clicked(MouseButton::Right) {
                                        ui.open_popup("WorldItemRightClick");
                                        world_item_right_click
                                            .replace(WorldItemRightClickWindow::new(*entity));
                                    }
                                }

                                EntityKind::Character | EntityKind::Monster => {
                                    if ui.is_mouse_clicked(MouseButton::Right) {
                                        ui.open_popup("CreatureRightClick");
                                        creature_right_click
                                            .replace(CreatureRightClickWindow::new(*entity));
                                    }

                                    if ui.is_mouse_clicked(MouseButton::Left)
                                        && systems::control::controller(
                                            &engine_state.world,
                                            *entity,
                                        ) == Some(player)
                                    {
                                        if gui_state
                                            .selected_entity
                                            .map(|selected| selected == *entity)
                                            .unwrap_or(false)
                                        {
                                            gui_state.selected_entity.take();
                                        } else {
                                            gui_state.selected_entity.replace(*entity);
                                        }
                                    }
                                }
                            }
                        }

                        RaycastHitKind::World => {
                            // Nothing for now
                        }
                    }
                }

                if take_ray_result {
                    gui_state.cursor_ray_result.take();
                }

                if let Some(creature_right_click) = creature_right_click {
                    ui.popup("CreatureRightClick", || {
                        creature_right_click
                            .render_mut_with_context(ui, (engine_state, &mut commands));
                    });
                }

                if let Some(world_item_right_click) = world_item_right_click {
                    let actor = gui_state.selected_entity;
                    ui.popup("WorldItemRightClick", || {
                        world_item_right_click
                            .render_mut_with_context(ui, (engine_state, &mut commands, actor));
                    });
                }

                Self::render_world(ui, gui_state, engine_state);

                for command in commands {
                    client.send(command);
                }
            }
        }
    }

    fn render_message(ui: &imgui::Ui, gui_state: &mut GuiState, title: &str, message: &str) {
        gui_state.window_manager.render_window(
            ui,
            title,
            &anchor::CENTER,
            AUTO_RESIZE,
            &mut true,
            || ui.text(message),
        );
    }

    fn render_world_menu(
        ui: &imgui::Ui,
        gui_state: &mut GuiState,
        engine_state: &EngineState,
        level_up_window: &mut Option<LevelUpWindow>,
        spawn_predefined_window: &mut Option<SpawnPredefinedWindow>,
        encounter: &mut Option<EncounterWindow>,
        debug_window: &mut Option<CreatureDebugWindow>,
        save_load: &mut Option<SaveLoadWindow>,
        log_source: &mut usize,
        commands: &mut Vec<Command>,
    ) {
        ui.child_window("Creatures")
            .child_flags(
                ChildFlags::ALWAYS_AUTO_RESIZE
                    | ChildFlags::AUTO_RESIZE_X
                    | ChildFlags::AUTO_RESIZE_Y,
            )
            .build(|| {
                ui.separator_with_text("Creatures");

                let entities = engine_state
                    .world
                    .query::<&Name>()
                    .into_iter()
                    .map(|(entity, name)| (entity, name.clone()))
                    .collect::<Vec<_>>();

                let entitiy_count = entities.len();

                entities.iter().for_each(|(entity, name)| {
                    if ui.collapsing_header(
                        format!("{}##{:?}", name.as_str(), entity),
                        imgui::TreeNodeFlags::FRAMED,
                    ) {
                        entity.render_with_context(ui, (engine_state, &mut *commands));
                        ui.separator();

                        if ui.button(format!("Debug##{:?}", entity)) {
                            *debug_window = Some(CreatureDebugWindow::new(*entity));
                            ui.open_popup("Debug");
                        }
                    }
                });

                if let Some(debug_gui) = debug_window {
                    ui.popup("Debug", || {
                        debug_gui.render_mut_with_context(ui, (engine_state, commands));
                    });
                }

                ui.separator();
                if ui.button("Spawn Creature") {
                    ui.open_popup("Spawn Creature");
                }
                Self::render_spawn_creature(
                    ui,
                    gui_state,
                    engine_state,
                    commands,
                    level_up_window,
                    spawn_predefined_window,
                );

                ui.separator();
                if render_button_disabled_conditionally(
                    ui,
                    "New Encounter",
                    [0.0, 0.0],
                    entitiy_count < 2,
                    "You must have at least two characters to create an encounter.",
                ) {
                    encounter.replace(EncounterWindow::new());
                    ui.open_popup("EncounterWindow");
                }

                if let Some(encounter) = encounter {
                    let mut encounter_id = None;
                    ui.popup("EncounterWindow", || {
                        encounter.render_mut_with_context(
                            ui,
                            (engine_state, commands, &mut encounter_id),
                        );
                    });
                    if encounter_id.is_some() {
                        *log_source = engine_state.encounters.len();
                    }
                }

                // TEMP
                ui.separator();

                if ui.button("Save & Load") {
                    ui.open_popup("Save & Load");
                    save_load.replace(SaveLoadWindow::new());
                }
                if let Some(save_load) = save_load {
                    ui.popup("Save & Load", || {
                        save_load.render_mut_with_context(ui, (engine_state, commands));
                    });
                }
            });
    }

    fn render_spawn_creature(
        ui: &imgui::Ui,
        gui_state: &mut GuiState,
        engine_state: &EngineState,
        commands: &mut Vec<Command>,
        level_up_window: &mut Option<LevelUpWindow>,
        spawn_predefined_window: &mut Option<SpawnPredefinedWindow>,
    ) {
        ui.popup("Spawn Creature", || {
            if let Some(index) = render_uniform_buttons_with_padding(
                ui,
                ["New Character", "Predefined Creature"],
                [20.0, 5.0],
            ) {
                match index {
                    0 => *level_up_window = Some(LevelUpWindow::new()),
                    // TODO: Don't create the window from scratch every time
                    1 => *spawn_predefined_window = Some(SpawnPredefinedWindow::new()),
                    _ => unreachable!(),
                }
                ui.close_current_popup();
            }
        });

        if let Some(level_up) = level_up_window {
            level_up.render_mut_with_context(ui, &mut *commands);
            if level_up.is_level_up_complete() {
                level_up_window.take();
            }
        }

        if let Some(spawn_predefined) = spawn_predefined_window {
            spawn_predefined.render_mut_with_context(ui, gui_state, (engine_state, commands));
            if spawn_predefined.is_spawning_completed() {
                spawn_predefined_window.take();
            }
        }
    }

    fn render_event_log(
        ui: &imgui::Ui,
        window_manager: &mut WindowManager,
        engine_state: &EngineState,
        auto_scroll_event_log: &mut bool,
        log_level: &mut LogLevel,
        log_source: &mut usize,
    ) {
        window_manager.render_window(
            ui,
            "Event Log",
            &anchor::BOTTOM_RIGHT,
            AUTO_RESIZE,
            &mut true,
            || {
                let mut log_sources = vec!["Global".to_string()];
                log_sources.extend(
                    engine_state
                        .encounters
                        .iter()
                        .map(|e| format!("Encounter {}", e.0)),
                );
                *log_source = log_sources.len().min(*log_source);

                let width_token = ui.push_item_width(150.0);
                ui.combo("Log source", log_source, &log_sources[..], |s| {
                    s.to_string().into()
                });
                width_token.end();

                let scope = if *log_source == 0 || engine_state.encounters.len() < *log_source {
                    EventScope::Global
                } else {
                    EventScope::Encounter(
                        engine_state
                            .encounters
                            .keys()
                            .nth(*log_source - 1)
                            .cloned()
                            .unwrap(),
                    )
                };

                ui.child_window("Event Log Content")
                    .child_flags(
                        ChildFlags::ALWAYS_AUTO_RESIZE
                            | ChildFlags::AUTO_RESIZE_X
                            | ChildFlags::BORDERS,
                    )
                    .size([0.0, 200.0])
                    .build(|| {
                        engine_state
                            .event_log
                            .render_with_context(ui, &(&*engine_state, &*log_level, &scope));

                        if *auto_scroll_event_log && ui.scroll_y() >= ui.scroll_max_y() - 5.0 {
                            ui.set_scroll_here_y_with_ratio(1.0);
                        }
                    });

                ui.checkbox("Auto-scroll", auto_scroll_event_log);

                let mut current_log_level = log_level.clone() as usize;
                let width_token = ui.push_item_width(60.0);
                if ui.combo(
                    "Log level",
                    &mut current_log_level,
                    &LogLevel::iter().collect::<Vec<_>>()[..],
                    |lvl| lvl.to_string().into(),
                ) {
                    *log_level = current_log_level.into();
                }
                width_token.end();
            },
        );
    }

    fn render_world(ui: &imgui::Ui, gui_state: &mut GuiState, engine_state: &EngineState) {
        if *gui_state
            .settings
            .get::<bool>(state::parameters::RENDER_GRID)
        {
            gui_state
                .grid_renderer
                .draw(gui_state.ig_renderer.gl_context());
        }

        // TODO: Do something less "hardcoded" with the mesh cache
        if let Some(mesh) = gui_state.mesh_cache.get("world") {
            mesh.draw(
                gui_state.ig_renderer.gl_context(),
                &gui_state.program,
                &Matrix4::identity(),
                [0.75, 0.75, 0.75, 1.0],
                &MeshRenderMode::MeshOnly,
            );
        } else {
            let mesh = Mesh::from_parry_trimesh(
                gui_state.ig_renderer.gl_context(),
                &engine_state.geometry.trimesh,
            );
            gui_state.mesh_cache.insert("world".to_string(), mesh);
        }

        if let Some(mesh) = gui_state.mesh_cache.get("navmesh") {
            if *gui_state
                .settings
                .get_mut::<bool>(state::parameters::RENDER_NAVIGATION_NAVMESH)
            {
                mesh.draw(
                    gui_state.ig_renderer.gl_context(),
                    &gui_state.program,
                    &Matrix4::identity(),
                    [0.2, 0.8, 0.2, 0.5],
                    &MeshRenderMode::MeshWithWireFrame {
                        color: [0.0, 0.5, 0.0, 0.5],
                        width: 2.0,
                    },
                );
            }
        } else {
            let mesh = Mesh::from_poly_navmesh(
                gui_state.ig_renderer.gl_context(),
                &engine_state.geometry.poly_navmesh,
            );
            gui_state.mesh_cache.insert("navmesh".to_string(), mesh);
        }

        // TODO: I feel like this should be somewhere else
        for (entity, kind) in engine_state.world.query::<&EntityKind>().iter() {
            let Some(shape) = gui_state
                .smooth_poses
                .get_shape(&engine_state.world, entity)
            else {
                continue;
            };

            let color = match kind {
                EntityKind::Projectile => Color::Cyan.into(),

                EntityKind::WorldItem => {
                    let world_item =
                        systems::helpers::get_component::<WorldItem>(&engine_state.world, entity);
                    ItemsRegistry::get(&world_item.item)
                        .map(|item| item_rarity_color(&item.item().rarity))
                        .unwrap_or(Color::Red.into())
                }

                EntityKind::Character | EntityKind::Monster => Color::LightGray.into(),
            };

            let render_mode = gui_state
                .creature_render_mode
                .get(&entity)
                .cloned()
                .unwrap_or(MeshRenderMode::MeshOnly);

            shape.render_with_context(ui, gui_state, (color, &render_mode));

            if kind.is_creature() {
                systems::helpers::get_component::<ActivityState>(&engine_state.world, entity)
                    .render(ui, gui_state);

                if let Some(current_entity) = gui_state.selected_entity
                    && current_entity == entity
                    && let Some(capsule) = shape.shape.as_capsule()
                {
                    let position = shape.position();
                    let feet = position.y - capsule.half_height() - capsule.radius;
                    // Render a ring around the feet of the currently selected entity
                    gui_state.line_renderer.add_circle(
                        [position.x, feet + 0.1, position.z],
                        capsule.radius + 0.1,
                        Color::White,
                    );
                }
            }
        }

        Self::render_creature_labels(ui, engine_state, &gui_state.smooth_poses, &gui_state.camera);

        // TODO: Not sure where to put this?
        gui_state.line_renderer.draw(
            gui_state.ig_renderer.gl_context(),
            &Matrix4::identity(),
            2.0,
        );
    }

    fn render_creature_labels(
        ui: &imgui::Ui,
        engine_state: &EngineState,
        smooth_poses: &SmoothPoses,
        camera: &OrbitCamera,
    ) {
        for (entity, name) in engine_state.world.query::<&Name>().iter() {
            if let Some(shape) = smooth_poses.get_shape(&engine_state.world, entity) {
                let center = shape.position();
                let pos = camera.world_to_screen(&Point3::new(
                    center.x,
                    center.y + systems::geometry::get_height(&engine_state.world, entity).unwrap(),
                    center.z,
                ));

                if let Some((x, y)) = pos {
                    let height = ui.calc_text_size(name.as_str())[1] * 2.0;
                    let width = ui.calc_text_size("HP:")[0] + 150.0; // rough estimate for width
                    let window_pos = [x - width / 2.0, y - height];
                    ui.window(&format!("Label##{:?}", entity))
                        .always_auto_resize(true)
                        .position(window_pos, imgui::Condition::Always)
                        .bg_alpha(0.5)
                        .title_bar(false)
                        .resizable(false)
                        .movable(false)
                        .scrollable(false)
                        .focus_on_appearing(false)
                        .collapsed(false, imgui::Condition::Always)
                        .mouse_inputs(false)
                        .build(|| {
                            name.render(ui);
                            render_if_present::<HitPoints>(ui, &engine_state.world, entity);
                            ui.same_line();
                            render_if_present::<LifeState>(ui, &engine_state.world, entity);
                        });
                }
            }
        }
    }
}

/// Starts a server for a new game and joins it. Nobody else can, so for now this is
/// always single player. The server stops once the client is gone.
fn host_game() -> Client {
    let (client_end, server_end) = Connection::in_memory_pair();
    thread::Builder::new()
        .name("server".to_string())
        .spawn(move || {
            let geometry = WorldGeometry::try_from(WorldGeometrySource::Cached {
                identifier: "test_terrain_2".to_string(),
            })
            .unwrap();
            Server::new(EngineState::new(geometry), server_end).run();
        })
        .expect("failed to start the server thread");
    Client::new(client_end, "Host", None)
}
