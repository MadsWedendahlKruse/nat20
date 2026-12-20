use nat20_core::engine::geometry;

use crate::render::ui::utils::render_uniform_buttons;

pub enum NewGameAction {
    Start { level: String },
    Back,
}

/// The list of levels a new game can be played on
pub struct NewGamePage {
    levels: Result<Vec<String>, String>,
}

impl NewGamePage {
    pub fn new() -> Self {
        Self {
            levels: geometry::cached_levels().map_err(|error| error.to_string()),
        }
    }

    pub fn render(&self, ui: &imgui::Ui) -> Option<NewGameAction> {
        ui.separator_with_text("Level");
        let mut clicked = None;
        match &self.levels {
            Ok(levels) => {
                clicked = render_uniform_buttons(ui, levels).map(|index| levels[index].clone());
            }
            Err(error) => ui.text(format!("Failed to find the levels: {error}")),
        }
        ui.separator();
        if ui.button("Back") {
            return Some(NewGameAction::Back);
        }
        clicked.map(|level| NewGameAction::Start { level })
    }
}
