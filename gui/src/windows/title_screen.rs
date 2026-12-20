use nat20_core::engine::geometry;

use crate::{
    render::ui::utils::render_uniform_buttons,
    state::gui_state::GuiState,
    windows::{
        anchor::{self, AUTO_RESIZE},
        main_menu::MenuAction,
    },
};

enum TitlePage {
    Main,
    NewGame { levels: Vec<String> },
}

pub struct TitleScreen {
    page: TitlePage,
    /// E.g. why the last game ended
    message: Option<String>,
}

impl TitleScreen {
    pub fn new(message: Option<String>) -> Self {
        Self {
            page: TitlePage::Main,
            message,
        }
    }

    pub fn back(&mut self) {
        self.page = TitlePage::Main;
    }

    pub fn render(&mut self, ui: &imgui::Ui, gui_state: &mut GuiState) -> Option<MenuAction> {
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
                action = self.render_page(ui);
            },
        );
        action
    }

    fn render_page(&mut self, ui: &imgui::Ui) -> Option<MenuAction> {
        match &self.page {
            TitlePage::Main => {
                match render_uniform_buttons(ui, ["New game", "Settings", "Quit"])? {
                    0 => {
                        self.open_new_game();
                        None
                    }
                    1 => Some(MenuAction::OpenSettings),
                    2 => Some(MenuAction::Quit),
                    _ => unreachable!(),
                }
            }

            TitlePage::NewGame { levels } => {
                ui.separator_with_text("Level");
                if let Some(index) = render_uniform_buttons(ui, levels) {
                    return Some(MenuAction::NewGame {
                        level: levels[index].clone(),
                    });
                }
                ui.separator();
                if ui.button("Back") {
                    self.back();
                }
                None
            }
        }
    }

    fn open_new_game(&mut self) {
        match geometry::cached_levels() {
            Ok(levels) => {
                self.message = None;
                self.page = TitlePage::NewGame { levels };
            }
            Err(error) => self.message = Some(format!("Failed to find the levels: {error}")),
        }
    }
}
