use std::time::SystemTime;

use nat20_core::{
    engine::{
        command::{Command, HostCommand},
        engine_state::EngineState,
    },
    persistence::{
        engine::can_save,
        saves::{self, SavesFolder},
    },
};
use nat20_net::client::{Client, ClientStatus};

use crate::{
    render::ui::utils::{render_button_disabled_conditionally, render_uniform_buttons},
    state::gui_state::GuiState,
    windows::{
        anchor::{self, AUTO_RESIZE},
        main_menu::MenuAction,
        save_load::{LoadGameAction, LoadGamePage, time_since},
    },
};

enum GameMenuPage {
    Main,
    Save { error: Option<String> },
    Load(LoadGamePage),
    ConfirmQuit,
}

/// What Escape opens while playing. The game goes on in the meantime.
pub struct GameMenu {
    open: bool,
    page: GameMenuPage,
    save_name: String,
    /// When the world was last the same as a save, so loading one counts too
    last_saved: Option<SystemTime>,
}

impl GameMenu {
    /// Takes the name of the save that the game was started from, if any
    pub fn new(loaded: Option<String>) -> Self {
        Self {
            open: false,
            page: GameMenuPage::Main,
            last_saved: loaded.is_some().then(SystemTime::now),
            save_name: loaded.unwrap_or_else(|| SavesFolder::default().unused_name()),
        }
    }

    pub fn handle_escape(&mut self) {
        if !self.open {
            self.open = true;
        } else if matches!(self.page, GameMenuPage::Main) {
            self.close();
        } else {
            self.page = GameMenuPage::Main;
        }
    }

    fn close(&mut self) {
        self.open = false;
        self.page = GameMenuPage::Main;
    }

    pub fn render(
        &mut self,
        ui: &imgui::Ui,
        gui_state: &mut GuiState,
        client: &mut Client,
    ) -> Option<MenuAction> {
        if !self.open {
            return None;
        }

        // The window's own close button
        let mut stay_open = true;
        let mut action = None;
        gui_state.window_manager.render_window(
            ui,
            "Menu",
            &anchor::CENTER,
            AUTO_RESIZE,
            &mut stay_open,
            || action = self.render_page(ui, client),
        );
        if !stay_open {
            self.close();
        }
        action
    }

    fn render_page(&mut self, ui: &imgui::Ui, client: &mut Client) -> Option<MenuAction> {
        match &mut self.page {
            GameMenuPage::Main => self.render_main(ui, client),

            GameMenuPage::Save { .. } => {
                self.render_save(ui, client.replica());
                None
            }

            GameMenuPage::Load(page) => {
                match page.render(ui)? {
                    LoadGameAction::Load(save) => {
                        client.send(Command::Host(HostCommand::Load {
                            source: save.save_file.into(),
                            policy: save.policy,
                        }));
                        self.save_name = save.name;
                        self.last_saved = Some(SystemTime::now());
                        self.close();
                    }
                    LoadGameAction::Back => self.page = GameMenuPage::Main,
                }
                None
            }

            GameMenuPage::ConfirmQuit => self.render_confirm_quit(ui),
        }
    }

    fn render_main(&mut self, ui: &imgui::Ui, client: &Client) -> Option<MenuAction> {
        // Guests can't load, and the game goes on without them if they quit
        let is_host = matches!(
            client.status(),
            ClientStatus::Joined { player } if player.is_host()
        );

        let mut labels = vec!["Resume", "Save"];
        if is_host {
            labels.push("Load");
        }
        labels.extend(["Settings", "Quit to title"]);

        match labels[render_uniform_buttons(ui, &labels)?] {
            "Resume" => self.close(),
            "Save" => self.page = GameMenuPage::Save { error: None },
            "Load" => self.page = GameMenuPage::Load(LoadGamePage::new()),
            "Settings" => {
                self.close();
                return Some(MenuAction::OpenSettings);
            }
            "Quit to title" if is_host => self.page = GameMenuPage::ConfirmQuit,
            "Quit to title" => return Some(MenuAction::ToTitle { message: None }),
            _ => unreachable!(),
        }
        None
    }

    fn render_save(&mut self, ui: &imgui::Ui, engine_state: Option<&EngineState>) {
        let saves = SavesFolder::default();

        ui.separator_with_text("Save game");
        let width_token = ui.push_item_width(200.0);
        ui.input_text("Name", &mut self.save_name).build();
        width_token.end();

        let problem = match engine_state {
            None => Some("The world is still loading".to_string()),
            Some(_) if !saves::is_valid_name(&self.save_name) => {
                Some("A name can only have letters, numbers, spaces and -_'()".to_string())
            }
            Some(engine_state) => can_save(engine_state)
                .err()
                .map(|blocker| format!("Can't save right now: {blocker:#?}")),
        };
        let label = if saves.contains(&self.save_name) {
            "Overwrite"
        } else {
            "Save"
        };
        let clicked = render_button_disabled_conditionally(
            ui,
            label,
            [0.0, 0.0],
            problem.is_some(),
            problem.as_deref().unwrap_or_default(),
        );
        ui.same_line();
        if ui.button("Back") {
            self.page = GameMenuPage::Main;
            return;
        }

        if let GameMenuPage::Save { error: Some(error) } = &self.page {
            ui.text(error);
        }

        if clicked && let Some(engine_state) = engine_state {
            match saves.save(engine_state, &self.save_name) {
                Ok(()) => {
                    self.last_saved = Some(SystemTime::now());
                    self.close();
                }
                Err(blocker) => {
                    self.page = GameMenuPage::Save {
                        error: Some(format!("Failed to save: {blocker:?}")),
                    }
                }
            }
        }
    }

    fn render_confirm_quit(&mut self, ui: &imgui::Ui) -> Option<MenuAction> {
        let text = match self.last_saved {
            Some(time) => format!(
                "Anything since the last save ({}) will be lost.",
                time_since(time)
            ),
            None => "This game hasn't been saved, so it will be lost.".to_string(),
        };

        ui.text(&text);

        // TODO: Render these centered?
        match render_uniform_buttons(ui, ["Save first", "Quit anyway", "Back"])? {
            0 => self.page = GameMenuPage::Save { error: None },
            1 => return Some(MenuAction::ToTitle { message: None }),
            2 => self.page = GameMenuPage::Main,
            _ => unreachable!(),
        }
        None
    }
}
