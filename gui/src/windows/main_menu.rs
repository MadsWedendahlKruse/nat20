use std::{ops::ControlFlow, thread};

use imgui::Key;
use nat20_core::engine::{
    engine_state::EngineState,
    geometry::{WorldGeometry, WorldGeometrySource},
};
use nat20_net::{client::Client, connection::Connection, protocol::ServerMessage, server::Server};

use crate::{
    render::ui::utils::ImguiRenderableMut,
    state::gui_state::GuiState,
    windows::{title_screen::TitleScreen, world_screen::WorldScreen},
};

enum MainMenuState {
    Title(TitleScreen),
    World(WorldScreen),
}

/// What a screen can't do by itself, usually because it replaces the screen
pub enum MenuAction {
    NewGame {
        level: String,
    },
    OpenSettings,
    ToTitle {
        /// Why we're back, if it wasn't the player's choice
        message: Option<String>,
    },
    Quit,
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
            Some(MenuAction::NewGame { level }) => {
                self.state = MainMenuState::World(WorldScreen::new(host_game(level)));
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
            MainMenuState::World(world) => world.toggle_game_menu(),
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

/// Starts a server for a new game and joins it. Nobody else can, so for now this is
/// always single player. The server stops once the client is gone.
fn host_game(level: String) -> Client {
    let (client_end, server_end) = Connection::in_memory_pair();
    thread::Builder::new()
        .name("server".to_string())
        .spawn(move || {
            let source = WorldGeometrySource::Cached { identifier: level };
            match WorldGeometry::try_from(source) {
                Ok(geometry) => Server::new(EngineState::new(geometry), server_end).run(),
                Err(error) => {
                    let reason = format!("Failed to load the level: {error:?}");
                    // The player can have left already
                    let _ = server_end.send(ServerMessage::Refused { reason });
                }
            }
        })
        .expect("failed to start the server thread");
    Client::new(client_end, "Host", None)
}

#[cfg(test)]
mod tests {
    use std::time::{Duration, Instant};

    use nat20_core::engine::geometry;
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
            let mut client = host_game(level.clone());
            update_until(&mut client, |client| {
                client.replica().is_some()
                    || matches!(client.status(), ClientStatus::Disconnected { .. })
            });
            assert!(client.replica().is_some(), "{level}: {:?}", client.status());
        }
    }

    #[test]
    fn player_is_told_why_a_level_does_not_load() {
        let mut client = host_game("no_such_level".to_string());
        update_until(&mut client, |client| {
            matches!(client.status(), ClientStatus::Disconnected { .. })
        });
        let ClientStatus::Disconnected { reason } = client.status() else {
            unreachable!()
        };
        assert!(reason.as_ref().unwrap().contains("no_such_level"));
    }
}
