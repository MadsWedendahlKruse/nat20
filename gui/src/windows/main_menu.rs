use std::{ops::ControlFlow, thread};

use imgui::Key;
use nat20_core::{
    engine::{
        engine_state::EngineState,
        geometry::{WorldGeometry, WorldGeometrySource},
    },
    persistence,
};
use nat20_net::{client::Client, connection::Connection, protocol::ServerMessage, server::Server};

use crate::{
    render::ui::utils::ImguiRenderableMut,
    state::gui_state::GuiState,
    windows::{save_load::CheckedSave, title_screen::TitleScreen, world_screen::WorldScreen},
};

enum MainMenuState {
    Title(TitleScreen),
    World(WorldScreen),
}

/// What a screen can't do by itself, usually because it replaces the screen
pub enum MenuAction {
    StartGame(GameSetup),
    OpenSettings,
    ToTitle {
        /// Why we're back, if it wasn't the player's choice
        message: Option<String>,
    },
    Quit,
}

pub enum GameSetup {
    New { level: String },
    Load(CheckedSave),
}

pub struct MainMenuWindow {
    state: MainMenuState,
    settings_open: bool,
}

impl MainMenuWindow {
    pub fn new() -> Self {
        Self {
            state: MainMenuState::Title(TitleScreen::new(None)),
            settings_open: false,
        }
    }

    /// Breaks when the player wants to quit
    pub fn render(&mut self, ui: &imgui::Ui, gui_state: &mut GuiState) -> ControlFlow<()> {
        if ui.is_key_pressed_no_repeat(Key::Escape) {
            self.handle_escape();
        }
        self.render_settings(ui, gui_state);

        let action = match &mut self.state {
            MainMenuState::Title(title) => title.render(ui, gui_state),
            MainMenuState::World(world) => world.render(ui, gui_state),
        };

        match action {
            Some(MenuAction::StartGame(setup)) => {
                let loaded = match &setup {
                    GameSetup::New { .. } => None,
                    GameSetup::Load(save) => Some(save.name.clone()),
                };
                self.state = MainMenuState::World(WorldScreen::new(host_game(setup), loaded));
            }
            Some(MenuAction::OpenSettings) => self.settings_open = true,
            // Dropping the client also stops the server, if it was ours
            Some(MenuAction::ToTitle { message }) => {
                self.state = MainMenuState::Title(TitleScreen::new(message));
            }
            Some(MenuAction::Quit) => return ControlFlow::Break(()),
            None => {}
        }
        ControlFlow::Continue(())
    }

    fn handle_escape(&mut self) {
        if self.settings_open {
            self.settings_open = false;
            return;
        }
        match &mut self.state {
            MainMenuState::Title(title) => title.back(),
            MainMenuState::World(world) => world.handle_escape(),
        }
    }

    fn render_settings(&mut self, ui: &imgui::Ui, gui_state: &mut GuiState) {
        if !self.settings_open {
            return;
        }
        ui.window("Settings")
            .position([0.0, 0.0], imgui::Condition::FirstUseEver)
            .size([0.0, 300.0], imgui::Condition::Always)
            .opened(&mut self.settings_open)
            .focus_on_appearing(true)
            .build(|| {
                if ui.is_window_appearing() {
                    ui.set_keyboard_focus_here();
                }
                gui_state.settings.render_mut(ui);
            });
    }
}

impl GameSetup {
    /// The error is for the player
    fn build(self) -> Result<EngineState, String> {
        match self {
            GameSetup::New { level } => {
                WorldGeometry::try_from(WorldGeometrySource::Cached { identifier: level })
                    .map(EngineState::new)
                    .map_err(|error| format!("Failed to load the level: {error:?}"))
            }
            GameSetup::Load(save) => {
                persistence::engine::load_engine_state(save.save_file, save.policy)
                    .map_err(|error| format!("Failed to load {}: {error:?}", save.name))
            }
        }
    }
}

/// Starts a server for a game and joins it. Nobody else can, so for now this is
/// always single player. The server stops once the client is gone.
fn host_game(setup: GameSetup) -> Client {
    let (client_end, server_end) = Connection::in_memory_pair();
    thread::Builder::new()
        .name("server".to_string())
        .spawn(move || match setup.build() {
            Ok(engine_state) => Server::new(engine_state, server_end).run(),
            Err(reason) => {
                // The player can have left already
                let _ = server_end.send(ServerMessage::Refused { reason });
            }
        })
        .expect("failed to start the server thread");
    Client::new(client_end, "Host", None)
}

#[cfg(test)]
mod tests {
    use std::time::{Duration, Instant};

    use nat20_core::{
        engine::geometry,
        persistence::{engine::SaveFileTarget, registry::LoadPolicy},
    };
    use nat20_net::client::ClientStatus;

    use super::*;

    fn update_until(client: &mut Client, condition: impl Fn(&Client) -> bool) {
        let start = Instant::now();
        while !condition(client) {
            assert!(start.elapsed() < Duration::from_secs(60), "timed out");
            client.update();
            thread::sleep(Duration::from_millis(1));
        }
    }

    #[test]
    fn every_level_can_be_played() {
        let levels = geometry::cached_levels().unwrap();
        assert!(!levels.is_empty());
        for level in levels {
            let mut client = host_game(GameSetup::New {
                level: level.clone(),
            });
            update_until(&mut client, |client| {
                client.replica().is_some()
                    || matches!(client.status(), ClientStatus::Disconnected { .. })
            });
            assert!(client.replica().is_some(), "{level}: {:?}", client.status());
        }
    }

    #[test]
    fn a_save_can_be_played() {
        let level = "test_terrain".to_string();
        let engine_state = GameSetup::New { level }.build().unwrap();
        let source =
            persistence::engine::save_engine_state(&engine_state, SaveFileTarget::String).unwrap();
        let policy = LoadPolicy::Strict;
        let mut client = host_game(GameSetup::Load(CheckedSave {
            name: "Test".to_string(),
            save_file: persistence::engine::read_save_file(source, policy).unwrap(),
            policy,
        }));
        update_until(&mut client, |client| {
            client.replica().is_some()
                || matches!(client.status(), ClientStatus::Disconnected { .. })
        });
        let replica = client.replica().expect("the save should have loaded");
        assert_eq!(replica.geometry.identifier, "test_terrain");
    }

    #[test]
    fn player_is_told_why_a_level_does_not_load() {
        let mut client = host_game(GameSetup::New {
            level: "no_such_level".to_string(),
        });
        update_until(&mut client, |client| {
            matches!(client.status(), ClientStatus::Disconnected { .. })
        });
        let ClientStatus::Disconnected { reason } = client.status() else {
            unreachable!()
        };
        assert!(reason.as_ref().unwrap().contains("no_such_level"));
    }
}
