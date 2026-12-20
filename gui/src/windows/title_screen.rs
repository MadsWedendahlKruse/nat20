use nat20_core::persistence::saves::{SaveEntry, SavesFolder};
use tracing::warn;

use crate::{
    render::ui::utils::render_button_disabled_conditionally,
    state::{gui_state::GuiState, profile::Profile},
    windows::{
        anchor::{self, AUTO_RESIZE},
        main_menu::{GameSetup, MenuAction},
        multiplayer::{MultiplayerAction, MultiplayerPage},
        new_game::{NewGameAction, NewGamePage},
        save_load::{LoadGameAction, LoadGamePage, time_since},
    },
};

pub const BUTTON_SIZE: [f32; 2] = [120.0, 23.0];

enum TitlePage {
    Main { newest_save: Option<SaveEntry> },
    NewGame(NewGamePage),
    LoadGame(LoadGamePage),
    Multiplayer(MultiplayerPage),
}

impl TitlePage {
    fn main() -> Self {
        let saves = SavesFolder::default().list().unwrap_or_else(|error| {
            warn!("Failed to find the saves: {error}");
            Vec::new()
        });
        Self::Main {
            newest_save: saves.into_iter().next(),
        }
    }
}

pub struct TitleScreen {
    page: TitlePage,
    /// E.g. why the last game ended
    message: Option<String>,
}

impl TitleScreen {
    pub fn new(message: Option<String>) -> Self {
        Self {
            page: TitlePage::main(),
            message,
        }
    }

    pub fn back(&mut self) {
        self.open(TitlePage::main());
    }

    /// Stays on the current page, so the player can correct what they entered
    pub fn show_message(&mut self, message: String) {
        self.message = Some(message);
    }

    fn open(&mut self, page: TitlePage) {
        self.message = None;
        self.page = page;
    }

    pub fn render(
        &mut self,
        ui: &imgui::Ui,
        gui_state: &mut GuiState,
        profile: &mut Profile,
    ) -> Option<MenuAction> {
        let mut action = None;
        gui_state.window_manager.render_window(
            ui,
            "nat20",
            &anchor::CENTER,
            AUTO_RESIZE,
            &mut true,
            || {
                if let Some(message) = &self.message {
                    ui.text(message);
                    ui.separator();
                }
                action = self.render_page(ui, profile);
            },
        );
        action
    }

    fn render_page(&mut self, ui: &imgui::Ui, profile: &mut Profile) -> Option<MenuAction> {
        match &mut self.page {
            TitlePage::Main { newest_save } => {
                let newest_save = newest_save.clone();
                self.render_main(ui, newest_save)
            }

            TitlePage::NewGame(page) => match page.render(ui)? {
                NewGameAction::Start { level } => Some(MenuAction::StartGame {
                    setup: GameSetup::New { level },
                    address: None,
                }),
                NewGameAction::Back => {
                    self.back();
                    None
                }
            },

            TitlePage::LoadGame(page) => match page.render(ui)? {
                LoadGameAction::Load(save) => Some(MenuAction::StartGame {
                    setup: GameSetup::Load(save),
                    address: None,
                }),
                LoadGameAction::Back => {
                    self.back();
                    None
                }
            },

            TitlePage::Multiplayer(page) => match page.render(ui, profile)? {
                MultiplayerAction::Host { address, setup } => Some(MenuAction::StartGame {
                    setup,
                    address: Some(address),
                }),
                MultiplayerAction::Join { address } => Some(MenuAction::JoinGame { address }),
                MultiplayerAction::Back => {
                    self.back();
                    None
                }
            },
        }
    }

    fn render_main(
        &mut self,
        ui: &imgui::Ui,
        newest_save: Option<SaveEntry>,
    ) -> Option<MenuAction> {
        let no_saves = newest_save.is_none();
        let render_button = |label, disabled| {
            render_button_disabled_conditionally(
                ui,
                label,
                BUTTON_SIZE,
                disabled,
                "There are no saves yet",
            )
        };

        let continue_clicked = render_button("Continue", no_saves);
        if let Some(save) = newest_save {
            if ui.is_item_hovered() {
                ui.tooltip_text(format!("{} ({})", save.name, time_since(save.modified)));
            }
            if continue_clicked {
                // If it can't be loaded, that page shows why
                let mut page = LoadGamePage::new();
                let loaded = page.load(&save.name, &save.path);
                self.open(TitlePage::LoadGame(page));
                return loaded.map(|save| MenuAction::StartGame {
                    setup: GameSetup::Load(save),
                    address: None,
                });
            }
        }
        if render_button("New game", false) {
            self.open(TitlePage::NewGame(NewGamePage::new()));
        }
        if render_button("Load game", no_saves) {
            self.open(TitlePage::LoadGame(LoadGamePage::new()));
        }
        if render_button("Multiplayer", false) {
            self.open(TitlePage::Multiplayer(MultiplayerPage::Main));
        }
        if render_button("Settings", false) {
            return Some(MenuAction::OpenSettings);
        }
        render_button("Quit", false).then_some(MenuAction::Quit)
    }
}
