use std::{
    fs,
    io::{self, ErrorKind},
    path::PathBuf,
    time::SystemTime,
};

use crate::{
    engine::engine_state::EngineState,
    persistence::engine::{EngineSaveBlocker, save_engine_state},
};

const EXTENSION: &str = "json";

/// Where the player's saves are, by name
pub struct SavesFolder {
    path: PathBuf,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SaveEntry {
    pub name: String,
    pub path: PathBuf,
    pub modified: SystemTime,
}

impl Default for SavesFolder {
    // TODO: Like the assets, this only works on the machine it was built on
    fn default() -> Self {
        Self::new(concat!(env!("CARGO_MANIFEST_DIR"), "/../saves"))
    }
}

impl SavesFolder {
    pub fn new(path: impl Into<PathBuf>) -> Self {
        Self { path: path.into() }
    }

    /// Newest first
    pub fn list(&self) -> io::Result<Vec<SaveEntry>> {
        let files = match fs::read_dir(&self.path) {
            Ok(files) => files,
            // It's created by the first save
            Err(error) if error.kind() == ErrorKind::NotFound => return Ok(Vec::new()),
            Err(error) => return Err(error),
        };

        let mut saves = Vec::new();
        for file in files {
            let path = file?.path();
            if path
                .extension()
                .is_some_and(|extension| extension == EXTENSION)
                && let Some(name) = path.file_stem()
            {
                saves.push(SaveEntry {
                    name: name.to_string_lossy().into_owned(),
                    modified: path.metadata()?.modified()?,
                    path,
                });
            }
        }
        saves.sort_by(|a, b| b.modified.cmp(&a.modified));
        Ok(saves)
    }

    /// Overwrites an existing save with the same name
    pub fn save(&self, engine_state: &EngineState, name: &str) -> Result<(), EngineSaveBlocker> {
        if !is_valid_name(name) {
            return Err(io::Error::new(
                ErrorKind::InvalidInput,
                format!("{name:?} can't be used as a file name"),
            )
            .into());
        }
        fs::create_dir_all(&self.path)?;
        save_engine_state(engine_state, self.save_path(name))?;
        Ok(())
    }

    pub fn contains(&self, name: &str) -> bool {
        is_valid_name(name) && self.save_path(name).exists()
    }

    /// A name that doesn't overwrite anything
    pub fn unused_name(&self) -> String {
        (1..)
            .map(|number| format!("Save {number}"))
            .find(|name| !self.contains(name))
            .unwrap()
    }

    fn save_path(&self, name: &str) -> PathBuf {
        self.path.join(format!("{name}.{EXTENSION}"))
    }
}

/// Stricter than any file system, so a save can be moved to another machine
pub fn is_valid_name(name: &str) -> bool {
    !name.is_empty()
        && name.trim() == name
        && name
            .chars()
            .all(|c| c.is_alphanumeric() || " -_'()".contains(c))
}
