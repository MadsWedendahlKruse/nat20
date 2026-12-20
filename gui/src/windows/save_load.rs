use std::{
    path::Path,
    time::{Duration, SystemTime},
};

use nat20_core::persistence::{
    self,
    engine::{EngineLoadBlocker, SaveFile, SaveFileSource},
    registry::{LoadPolicy, RegistryLoadBlocker},
    saves::{SaveEntry, SavesFolder},
};

use crate::render::ui::utils::render_uniform_buttons;

/// A save that nothing is missing from, or the player is fine with losing what is
pub struct CheckedSave {
    pub name: String,
    pub save_file: SaveFile,
    pub policy: LoadPolicy,
}

pub enum LoadGameAction {
    Load(CheckedSave),
    Back,
}

/// The list of saves, and what to do if the chosen one can't be loaded as it is
pub struct LoadGamePage {
    saves: Result<Vec<SaveEntry>, String>,
    failed: Option<FailedLoad>,
}

struct FailedLoad {
    name: String,
    blocker: EngineLoadBlocker,
}

impl LoadGamePage {
    pub fn new() -> Self {
        Self {
            saves: SavesFolder::default()
                .list()
                .map_err(|error| error.to_string()),
            failed: None,
        }
    }

    pub fn load(&mut self, name: &str, path: &Path) -> Option<CheckedSave> {
        self.check(name.to_string(), path.into(), LoadPolicy::Strict)
    }

    /// Done here rather than by the server, since it's the player who has to decide
    /// what to do if something is missing
    fn check(
        &mut self,
        name: String,
        source: SaveFileSource,
        policy: LoadPolicy,
    ) -> Option<CheckedSave> {
        match persistence::engine::read_save_file(source, policy) {
            Ok(save_file) => Some(CheckedSave {
                name,
                save_file,
                policy,
            }),
            Err(blocker) => {
                self.failed = Some(FailedLoad { name, blocker });
                None
            }
        }
    }

    pub fn render(&mut self, ui: &imgui::Ui) -> Option<LoadGameAction> {
        if self.failed.is_some() {
            return self.render_failed(ui);
        }

        ui.separator_with_text("Load game");
        let mut clicked = None;
        match &self.saves {
            Ok(saves) if saves.is_empty() => ui.text("There are no saves yet"),
            Ok(saves) => {
                let labels: Vec<_> = saves
                    .iter()
                    .map(|save| format!("{} ({})", save.name, time_since(save.modified)))
                    .collect();
                clicked = render_uniform_buttons(ui, &labels).map(|index| saves[index].clone());
            }
            Err(error) => ui.text(format!("Failed to find the saves: {error}")),
        }
        ui.separator();
        if ui.button("Back") {
            return Some(LoadGameAction::Back);
        }

        let save = clicked?;
        self.load(&save.name, &save.path).map(LoadGameAction::Load)
    }

    fn render_failed(&mut self, ui: &imgui::Ui) -> Option<LoadGameAction> {
        let FailedLoad { name, blocker } = self.failed.as_mut()?;
        ui.text(format!("Failed to load {name}: {blocker:#?}"));
        ui.separator();

        let mut to_drop = None;
        if let EngineLoadBlocker::Registry(RegistryLoadBlocker::MissingDroppableReferences {
            save_file,
            ..
        }) = blocker
        {
            if ui.button("Load without them") {
                to_drop = save_file.take().map(|save_file| (name.clone(), save_file));
            }
            ui.same_line();
        }

        if ui.button("Back") {
            self.failed = None;
        }

        let (name, save_file) = to_drop?;
        self.check(name, save_file.into(), LoadPolicy::DropDroppable)
            .map(LoadGameAction::Load)
    }
}

pub fn time_since(time: SystemTime) -> String {
    // The clock can have been set back since
    time_ago(time.elapsed().unwrap_or_default())
}

fn time_ago(duration: Duration) -> String {
    let minutes = duration.as_secs() / 60;
    let (count, unit) = match minutes {
        0 => return "just now".to_string(),
        1..60 => (minutes, "minute"),
        60..1440 => (minutes / 60, "hour"),
        _ => (minutes / 1440, "day"),
    };
    let plural = if count == 1 { "" } else { "s" };
    format!("{count} {unit}{plural} ago")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn time_ago_uses_the_largest_unit() {
        for (seconds, expected) in [
            (59, "just now"),
            (60, "1 minute ago"),
            (59 * 60, "59 minutes ago"),
            (60 * 60, "1 hour ago"),
            (47 * 60 * 60, "1 day ago"),
            (48 * 60 * 60, "2 days ago"),
        ] {
            assert_eq!(time_ago(Duration::from_secs(seconds)), expected);
        }
    }
}
