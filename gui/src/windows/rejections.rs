use std::time::{Duration, Instant};

use imgui::{Condition, WindowFlags};

use crate::render::ui::{
    text::{TextKind, TextSegment},
    utils::ImguiRenderable,
};

const SHOWN_FOR: Duration = Duration::from_secs(3);
const MAX_WIDTH: f32 = 500.0;

/// Tells the player why something they did had no effect. The reasons disappear by
/// themselves.
#[derive(Default)]
pub struct RejectionsWindow {
    reasons: Vec<(Instant, String)>,
}

impl RejectionsWindow {
    pub fn add(&mut self, reason: String) {
        // Clicking again shouldn't fill the screen
        self.reasons.retain(|(_, shown)| *shown != reason);
        self.reasons.push((Instant::now(), reason));
    }

    pub fn render(&mut self, ui: &imgui::Ui) {
        self.reasons
            .retain(|(added, _)| added.elapsed() < SHOWN_FOR);
        if self.reasons.is_empty() {
            return;
        }

        // Shouldn't get in the way of whatever the player is doing
        let flags = WindowFlags::NO_DECORATION
            | WindowFlags::NO_INPUTS
            | WindowFlags::NO_FOCUS_ON_APPEARING
            | WindowFlags::NO_SAVED_SETTINGS
            | WindowFlags::ALWAYS_AUTO_RESIZE;
        ui.window("Rejections")
            .position([ui.io().display_size[0] / 2.0, 20.0], Condition::Always)
            .position_pivot([0.5, 0.0])
            .flags(flags)
            .build(|| {
                let _wrap = ui.push_text_wrap_pos_with_pos(MAX_WIDTH);
                for (_, reason) in &self.reasons {
                    TextSegment::new(format!("That didn't work: {reason}"), TextKind::Red)
                        .render(ui);
                }
            });
    }
}
