use std::{
    env,
    fs::{self, File},
    path::PathBuf,
    time::{Duration, SystemTime},
};

use nat20_core::{
    persistence::{
        engine::load_engine_state,
        registry::LoadPolicy,
        saves::{SavesFolder, is_valid_name},
    },
    test_utils::scenario::Scenario,
};
use uuid::Uuid;

struct TempFolder(PathBuf);

impl TempFolder {
    fn new() -> Self {
        Self(env::temp_dir().join(format!("nat20_saves_{}", Uuid::new_v4())))
    }
}

impl Drop for TempFolder {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

#[test]
fn newest_save_is_first() {
    let folder = TempFolder::new();
    let saves = SavesFolder::new(&folder.0);
    assert!(saves.list().unwrap().is_empty());

    let scenario = Scenario::new();
    let now = SystemTime::now();
    for (name, age) in [("Old", 20), ("New", 0), ("Older", 30)] {
        saves.save(&scenario.engine_state, name).unwrap();
        File::options()
            .write(true)
            .open(folder.0.join(format!("{name}.json")))
            .unwrap()
            .set_modified(now - Duration::from_secs(age))
            .unwrap();
    }
    fs::write(folder.0.join("notes.txt"), "not a save").unwrap();

    let list = saves.list().unwrap();
    let names: Vec<_> = list.iter().map(|save| save.name.as_str()).collect();
    assert_eq!(names, ["New", "Old", "Older"]);
    for save in &list {
        load_engine_state(&save.path, LoadPolicy::Strict).unwrap();
    }
}

#[test]
fn unused_name_skips_existing_saves() {
    let folder = TempFolder::new();
    let saves = SavesFolder::new(&folder.0);
    let scenario = Scenario::new();
    for expected in ["Save 1", "Save 2"] {
        let name = saves.unused_name();
        assert_eq!(name, expected);
        saves.save(&scenario.engine_state, &name).unwrap();
        assert!(saves.contains(&name));
    }
}

#[test]
fn saves_stay_in_their_folder() {
    let folder = TempFolder::new();
    let saves = SavesFolder::new(&folder.0);
    let scenario = Scenario::new();
    for name in [
        "",
        " ",
        "../escaped",
        "C:\\escaped",
        "a/b",
        "dot.",
        "trailing ",
    ] {
        assert!(!is_valid_name(name), "{name:?}");
        assert!(saves.save(&scenario.engine_state, name).is_err());
    }
    assert!(!folder.0.exists());
    assert!(is_valid_name("The goblin's cave (2) - pre_castle"));
}
