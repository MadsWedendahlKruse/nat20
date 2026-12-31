use std::{
    env, fs,
    path::{Path, PathBuf},
};

use uuid::Uuid;

/// Deleted again when dropped
pub struct TempDirectory(PathBuf);

impl TempDirectory {
    /// `files` are pairs of a relative path and the file's content
    pub fn new(files: &[(&str, &str)]) -> Self {
        let root = env::temp_dir().join(format!("nat20_{}", Uuid::new_v4()));
        for (path, content) in files {
            let path = root.join(path);
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, content).unwrap();
        }
        Self(root)
    }

    pub fn path(&self) -> &Path {
        &self.0
    }
}

impl Drop for TempDirectory {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
