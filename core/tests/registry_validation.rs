use std::{env, fs};

use nat20_core::registry::registry::{REGISTRY_ROOT, RegistrySet};
use rstest::rstest;
use uuid::Uuid;

/// Loads a registry with nothing but the rules and a Second Wind that heals this much,
/// and returns the errors. There are always some, since the rest of the content is missing.
fn load_errors(healing: &str) -> String {
    let root = env::temp_dir().join(format!("nat20_registry_{}", Uuid::new_v4()));
    fs::create_dir_all(root.join("actions")).unwrap();
    fs::copy(REGISTRY_ROOT.join("rules.json"), root.join("rules.json")).unwrap();

    let second_wind = REGISTRY_ROOT.join("actions/fighter/second_wind.json");
    let action = fs::read_to_string(second_wind).unwrap();
    let edited = action.replace("1d10 + class.fighter.level", healing);
    fs::write(root.join("actions/second_wind.json"), edited).unwrap();

    let result = RegistrySet::load_from_root_directory(&root);
    fs::remove_dir_all(&root).unwrap();
    result.err().unwrap().to_string()
}

#[rstest]
#[case::variable("1d10 + spel_level", "Failed to deserialize JSON")]
#[case::class("1d10 + class.figter.level", "Class 'nat20_core::class.figter'")]
fn unknown_variables_fail_at_load(#[case] healing: &str, #[case] expected: &str) {
    let errors = load_errors(healing);
    let error = errors.lines().find(|line| line.contains(expected));
    assert!(
        error.is_some_and(|error| error.contains("second_wind.json")),
        "{errors}"
    );
}
