use hecs::Entity;
use imgui::MouseButton;
use nat20_core::{
    components::id::{MonsterId, Name},
    engine::{
        command::{Command, DebugCommand},
        engine_state::EngineState,
    },
    entities::{
        common::{EntityTemplate, SpawnTemplate},
        creature::{CharacterTemplate, MonsterTemplate},
    },
    registry::registry::MonstersRegistry,
    systems::{self, geometry::Pose, time::RestKind},
    test_utils::fixtures::{self},
};
use tracing::info;

use crate::{
    render::{
        common::{
            colors::Color,
            utils::{RenderableMutWithContext, RenderableWithContext},
        },
        ui::{entities::CreatureRenderMode, utils::ImguiRenderableWithContext},
        world::mesh::MeshRenderMode,
    },
    state::{gui_state::GuiState, scratch::scratch_engine_state},
    windows::anchor::{AUTO_RESIZE, TOP_LEFT},
};

struct Spawner {
    kind: SpawnerKind,
    /// The entity shown in this window, spawned into its own `EngineState`
    preview: Option<Entity>,
}

impl Spawner {
    fn character(template: CharacterTemplate, max_level: u8) -> Self {
        Self {
            kind: SpawnerKind::Character {
                template,
                max_level,
            },
            preview: None,
        }
    }

    fn monster(monster_id: MonsterId) -> Self {
        Self {
            kind: SpawnerKind::Monster {
                template: MonsterTemplate { monster_id },
            },
            preview: None,
        }
    }

    /// Builds the creature from its template, so everything referring to it (effect
    /// appliers, end condition listeners, its uid) belongs to `engine_state`
    fn spawn(&self, engine_state: &mut EngineState, id: Option<Entity>) -> Entity {
        let entity = match &self.kind {
            SpawnerKind::Character { template, .. } => template.spawn(engine_state, id).unwrap(),
            SpawnerKind::Monster { template } => template.spawn(engine_state, id).unwrap(),
        };

        // Ensure all resources are fully recharged
        systems::time::on_rest_end(engine_state, &[entity], &RestKind::Long, None);

        entity
    }

    fn spawn_preview(&mut self, engine_state: &mut EngineState, id: Option<Entity>) {
        self.preview = Some(self.spawn(engine_state, id));
    }

    fn spawn_template(&self, pose: Pose) -> SpawnTemplate {
        match &self.kind {
            SpawnerKind::Character { template, .. } => SpawnTemplate::Character {
                template: template.clone(),
                pose,
            },
            SpawnerKind::Monster { template } => SpawnTemplate::Monster {
                template: template.clone(),
                pose,
            },
        }
    }
}

enum SpawnerKind {
    Character {
        template: CharacterTemplate,
        max_level: u8,
    },
    Monster {
        template: MonsterTemplate,
    },
}

pub struct SpawnPredefinedWindow {
    /// Dummy World used to store the predefined entities. Once an entity has been
    /// selected from this window, it will be spawned into the actual game world.
    engine_state: EngineState,
    /// Index into `spawners`. While set, its preview follows the cursor as a ghost,
    /// and every left click spawns a copy there
    spawner_to_spawn: Option<usize>,
    spawning_completed: bool,
    spawners: Vec<Spawner>,
}

impl SpawnPredefinedWindow {
    pub fn new() -> Self {
        let mut engine_state = scratch_engine_state();

        let mut spawners = vec![
            Spawner::character(fixtures::creatures::heroes::barbarian(17), 17),
            Spawner::character(fixtures::creatures::heroes::fighter(18), 18),
            Spawner::character(fixtures::creatures::heroes::wizard(7), 7),
            Spawner::character(fixtures::creatures::heroes::warlock(5), 5),
        ];

        spawners.extend(
            MonstersRegistry::keys().map(|monster_id| Spawner::monster(monster_id.clone())),
        );

        for spawner in &mut spawners {
            spawner.spawn_preview(&mut engine_state, None);
            info!("Spawned predefined entity: {:?}", spawner.preview);
        }

        Self {
            engine_state,
            spawner_to_spawn: None,
            spawning_completed: false,
            spawners,
        }
    }

    pub fn is_spawning_completed(&self) -> bool {
        self.spawning_completed
    }

    fn render_placement(
        &mut self,
        ui: &imgui::Ui,
        gui_state: &mut GuiState,
        engine_state: &EngineState,
        commands: &mut Vec<Command>,
        index: usize,
    ) {
        let spawner = &self.spawners[index];
        let Some(preview) = spawner.preview else {
            return;
        };

        ui.tooltip(|| {
            ui.text("LEFT-CLICK: Spawn here");
            ui.text("RIGHT-CLICK: Cancel");
        });

        if ui.is_mouse_clicked(MouseButton::Right) {
            gui_state.cursor_ray_result.take();
            self.spawner_to_spawn = None;
            return;
        }

        let Some(raycast) = gui_state.cursor_ray_result.take() else {
            return;
        };
        let Some(position) = raycast.world_hit().and_then(|hit| {
            systems::geometry::navmesh_nearest_point(&engine_state.geometry, hit.poi)
        }) else {
            return;
        };

        systems::geometry::teleport_to_ground(
            &mut self.engine_state.world,
            &engine_state.geometry,
            preview,
            &position,
        );

        if let Some(shape) = systems::geometry::get_shape(&self.engine_state.world, preview) {
            shape.render_with_context(
                ui,
                gui_state,
                (
                    Color::White.into(),
                    &MeshRenderMode::WireFrameOnly {
                        color: Color::White.into(),
                        width: 2.0,
                    },
                ),
            );
        }

        if ui.is_mouse_clicked(MouseButton::Left) {
            let pose = *systems::helpers::get_component::<Pose>(&self.engine_state.world, preview);
            commands.push(Command::Debug(DebugCommand::Spawn {
                template: spawner.spawn_template(pose),
            }));
        }
    }
}

impl RenderableMutWithContext<(&EngineState, &mut Vec<Command>)> for SpawnPredefinedWindow {
    fn render_mut_with_context(
        &mut self,
        ui: &imgui::Ui,
        gui_state: &mut GuiState,
        (engine_state, commands): (&EngineState, &mut Vec<Command>),
    ) {
        let mut opened = !self.spawning_completed;

        if !opened {
            return;
        }

        gui_state.window_manager.render_window(
            ui,
            "Spawn",
            &TOP_LEFT,
            AUTO_RESIZE,
            &mut opened,
            || {
                for (index, spawner) in self.spawners.iter_mut().enumerate() {
                    if let Some(entity) = spawner.preview
                        && ui.collapsing_header(
                            format!(
                                "{}##{:?}",
                                systems::helpers::get_component::<Name>(
                                    &self.engine_state.world,
                                    entity
                                )
                                .as_str(),
                                entity
                            ),
                            imgui::TreeNodeFlags::FRAMED,
                        )
                    {
                        if ui.button(format!("Spawn##{:?}", entity)) {
                            self.spawner_to_spawn = Some(index);
                        }

                        ui.separator();

                        let mut updated_level = false;

                        // TODO: Level slider probably doesn't make sense for monsters?
                        if let SpawnerKind::Character {
                            template,
                            max_level,
                        } = &mut spawner.kind
                        {
                            ui.set_next_item_width(150.0);
                            if ui.slider(
                                format!("Level##{:?}", entity),
                                1,
                                *max_level,
                                &mut template.levels,
                            ) {
                                updated_level = true;
                            }

                            ui.separator();
                        }

                        entity.render_with_context(
                            ui,
                            (&self.engine_state, &CreatureRenderMode::Full),
                        );

                        if updated_level {
                            self.engine_state.despawn(entity).unwrap();
                            spawner.spawn_preview(&mut self.engine_state, Some(entity));
                        }
                    }
                }

                ui.separator();
                if ui.button_with_size("Done", [100.0, 30.0]) {
                    self.spawning_completed = true;
                }
            },
        );

        self.spawning_completed |= !opened;

        if !self.spawning_completed
            && let Some(index) = self.spawner_to_spawn
        {
            self.render_placement(ui, gui_state, engine_state, commands, index);
        }
    }
}
