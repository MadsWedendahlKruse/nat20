use std::{
    collections::HashMap,
    fmt::{self, Debug, Display},
    fs,
    hash::Hash,
    path::{Path, PathBuf},
    sync::LazyLock,
};

use serde::de::DeserializeOwned;

use tracing::{error, info};

use crate::{
    components::{
        actions::action::{Action, ActionVariant},
        background::Background,
        class::{Class, Subclass},
        effects::effect::Effect,
        faction::Faction,
        feat::Feat,
        id::{
            ActionId, ActionVariantId, BackgroundId, ClassId, EffectId, FactionId, FeatId,
            IdProvider, ItemId, MonsterId, RegistryId, ResourceId, ScriptId, SpeciesId, SpellId,
            SubclassId, SubspeciesId, ZoneId,
        },
        items::inventory::ItemInstance,
        resource::Resource,
        species::{Species, Subspecies},
        spells::spell::Spell,
    },
    entities::zone::Zone,
    registry::{
        content_hash::hash_directory,
        registry_reference::{self, ReferenceLabel, ReferenceMap, RegistryReference},
        rules::Rules,
        serialize::{
            action::{ActionDefinition, ActionVariantDefinition},
            class::ClassDefinition,
            creature::MonsterDefinition,
            effect::EffectDefinition,
            species::{SpeciesDefinition, SubspeciesDefinition},
            spell::SpellDefinition,
            zone::ZoneDefinition,
        },
    },
    scripts::script::{LUA_FILE_EXTENSION, Script, ScriptError},
};

pub const REGISTRIES_FOLDER: &str = "registries";

// TODO: Make this configurable?
pub static REGISTRY_ROOT: LazyLock<PathBuf> = LazyLock::new(|| {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join(format!("../assets/{}", REGISTRIES_FOLDER))
});

pub static REGISTRIES: LazyLock<RegistrySet> =
    LazyLock::new(
        || match RegistrySet::load_from_root_directory(&*REGISTRY_ROOT) {
            Ok(set) => set,
            Err(error) => {
                error!(path = ?&*REGISTRY_ROOT, %error, "Failed to load registries");
                panic!("Failed to load registries");
            }
        },
    );

#[derive(Debug, Clone)]
pub struct RegistryEntry<V, D> {
    pub value: V,
    pub definition: D,
    pub path: PathBuf,
}

#[derive(Debug, Clone)]
pub struct Registry<K, V, D> {
    pub entries: HashMap<K, RegistryEntry<V, D>>,
}

#[derive(Debug, Clone)]
pub enum RegistryError {
    ReadDirectory {
        directory: PathBuf,
        message: String,
    },
    ReadDirectoryEntry {
        directory: PathBuf,
        message: String,
    },
    ReadFile {
        path: PathBuf,
        message: String,
    },
    DeserializeJson {
        path: PathBuf,
        message: String,
    },
    DuplicateId {
        id_debug: String,
        first_path: PathBuf,
        second_path: PathBuf,
    },
    MisplacedEntry {
        id: String,
        path: PathBuf,
        expected_path: PathBuf,
    },
    MissingRegistryEntry {
        label: ReferenceLabel,
        reference: RegistryReference,
        suggestion: Option<String>,
    },
    ScriptError(ScriptError),
    Many(Vec<RegistryError>),
}

impl RegistryError {
    pub fn push_into(self, errors: &mut Vec<RegistryError>) {
        match self {
            RegistryError::Many(mut inner) => errors.append(&mut inner),
            other => errors.push(other),
        }
    }
}

impl fmt::Display for RegistryError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            RegistryError::ReadDirectory { directory, message } => {
                write!(f, "Failed to read directory {:?}: {}", directory, message)
            }
            RegistryError::ReadDirectoryEntry { directory, message } => {
                write!(
                    f,
                    "Failed to read directory entry in {:?}: {}",
                    directory, message
                )
            }
            RegistryError::ReadFile { path, message } => {
                write!(f, "Failed to read file {:?}: {}", path, message)
            }
            RegistryError::DeserializeJson { path, message } => {
                write!(f, "Failed to deserialize JSON {:?}: {}", path, message)
            }
            RegistryError::DuplicateId {
                id_debug,
                first_path,
                second_path,
            } => {
                write!(
                    f,
                    "Duplicate id {}:\n  first:  {:?}\n  second: {:?}",
                    id_debug, first_path, second_path
                )
            }
            RegistryError::MisplacedEntry {
                id,
                path,
                expected_path,
            } => {
                write!(
                    f,
                    "{} is in the wrong file:\n  found:    {:?}\n  expected: {:?}",
                    id, path, expected_path
                )
            }
            RegistryError::MissingRegistryEntry {
                label,
                reference,
                suggestion,
            } => {
                write!(
                    f,
                    "Missing registry entry for reference {} in definition at {:?}{:?}",
                    reference,
                    label,
                    match suggestion {
                        Some(s) => format!(". Did you mean '{}'?", s),
                        None => String::new(),
                    }
                )
            }
            RegistryError::ScriptError(script_error) => {
                write!(f, "Script error: {}", script_error)
            }
            RegistryError::Many(errors) => {
                writeln!(f, "{} registry error(s):", errors.len())?;
                for (index, error) in errors.iter().enumerate() {
                    writeln!(f, "  {}. {}", index + 1, error)?;
                }
                Ok(())
            }
        }
    }
}

impl std::error::Error for RegistryError {}

impl<K, V, D> Registry<K, V, D>
where
    K: RegistryId + Eq + Hash + Clone + Debug + Display,
    V: IdProvider<Id = K> + From<D>,
    D: DeserializeOwned + Clone,
{
    pub fn load_from_directory(directory: impl AsRef<Path>) -> Result<Self, RegistryError> {
        let directory = directory.as_ref();

        let mut entries: HashMap<K, RegistryEntry<V, D>> = HashMap::new();
        let mut id_to_path: HashMap<K, PathBuf> = HashMap::new();
        let mut errors: Vec<RegistryError> = Vec::new();

        Self::load_directory_recursive(directory, &mut entries, &mut id_to_path, &mut errors);

        for (id, entry) in &entries {
            let expected_path = directory.join(id.registry_path());
            if entry.path != expected_path {
                errors.push(RegistryError::MisplacedEntry {
                    id: id.to_string(),
                    path: entry.path.clone(),
                    expected_path,
                });
            }
        }

        if errors.is_empty() {
            Ok(Self { entries })
        } else {
            Err(RegistryError::Many(errors))
        }
    }

    fn load_directory_recursive(
        directory: &Path,
        entries: &mut HashMap<K, RegistryEntry<V, D>>,
        id_to_path: &mut HashMap<K, PathBuf>,
        errors: &mut Vec<RegistryError>,
    ) {
        let read_dir_iter = match fs::read_dir(directory) {
            Ok(iter) => iter,
            Err(error) => {
                errors.push(RegistryError::ReadDirectory {
                    directory: directory.to_path_buf(),
                    message: error.to_string(),
                });
                return;
            }
        };

        for entry_result in read_dir_iter {
            let entry = match entry_result {
                Ok(entry) => entry,
                Err(error) => {
                    errors.push(RegistryError::ReadDirectoryEntry {
                        directory: directory.to_path_buf(),
                        message: error.to_string(),
                    });
                    continue;
                }
            };

            let path = entry.path();

            if path.is_dir() {
                Self::load_directory_recursive(&path, entries, id_to_path, errors);
                continue;
            }

            if path.extension().is_none()
                || path.extension().and_then(|ext| ext.to_str()) != Some("json")
            {
                info!("Skipping non-json file in registry: {:?}", path);
                continue;
            }

            let definition: D = match load_file(&path) {
                Ok(definition) => definition,
                Err(error) => {
                    error!(%error, "Failed to load registry entry");
                    error.push_into(errors);
                    continue;
                }
            };

            let value = V::from(definition.clone());

            let id = value.id().clone();

            if let Some(first_path) = id_to_path.get(&id).cloned() {
                errors.push(RegistryError::DuplicateId {
                    id_debug: format!("{:?}", id),
                    first_path,
                    second_path: path.clone(),
                });
                continue;
            }

            id_to_path.insert(id.clone(), path.clone());

            let entry = RegistryEntry {
                value,
                definition,
                path: path.clone(),
            };

            entries.insert(id, entry);
        }
    }

    fn load_registry(
        directory: &Path,
        errors: &mut Vec<RegistryError>,
    ) -> Option<Registry<K, V, D>> {
        if !directory.exists() {
            return Some(Registry {
                entries: HashMap::new(),
            });
        }

        match Registry::<K, V, D>::load_from_directory(directory) {
            Ok(registry) => Some(registry),
            Err(error) => {
                error.push_into(errors);
                None
            }
        }
    }

    pub fn all_keys_strings(&self) -> Vec<String> {
        self.entries.keys().map(|key| format!("{}", key)).collect()
    }
}

pub fn load_file<D>(path: &Path) -> Result<D, RegistryError>
where
    D: DeserializeOwned + Clone,
{
    let file_contents = fs::read_to_string(path).map_err(|error| RegistryError::ReadFile {
        path: path.to_path_buf(),
        message: error.to_string(),
    })?;

    registry_reference::with_label(path.to_path_buf(), || {
        serde_json::from_str::<D>(&file_contents).map_err(|error| RegistryError::DeserializeJson {
            path: path.to_path_buf(),
            message: error.to_string(),
        })
    })
}

pub struct RegistrySet {
    pub actions: Registry<ActionId, Action, ActionDefinition>,
    pub action_variants: Registry<ActionVariantId, ActionVariant, ActionVariantDefinition>,
    pub backgrounds: Registry<BackgroundId, Background, Background>,
    pub classes: Registry<ClassId, Class, ClassDefinition>,
    pub effects: Registry<EffectId, Effect, EffectDefinition>,
    pub factions: Registry<FactionId, Faction, Faction>,
    pub feats: Registry<FeatId, Feat, Feat>,
    pub items: Registry<ItemId, ItemInstance, ItemInstance>,
    pub monsters: Registry<MonsterId, MonsterDefinition, MonsterDefinition>,
    pub resources: Registry<ResourceId, Resource, Resource>,
    pub scripts: Registry<ScriptId, Script, Script>,
    pub species: Registry<SpeciesId, Species, SpeciesDefinition>,
    pub spells: Registry<SpellId, Spell, SpellDefinition>,
    pub subclasses: Registry<SubclassId, Subclass, Subclass>,
    pub subspecies: Registry<SubspeciesId, Subspecies, SubspeciesDefinition>,
    pub zones: Registry<ZoneId, Zone, ZoneDefinition>,

    pub rules: Rules,

    /// Identifies the content (definitions and scripts) this was loaded from, so a
    /// client and a server can tell whether they have the same
    pub content_hash: u64,
}

impl RegistrySet {
    pub fn load_from_root_directory(
        root_directory: impl AsRef<Path>,
    ) -> Result<Self, RegistryError> {
        let root_directory = root_directory.as_ref();

        let actions_directory = root_directory.join("actions");
        let action_variants_directory = root_directory.join("action_variants");
        let backgrounds_directory = root_directory.join("backgrounds");
        let classes_directory = root_directory.join("classes");
        let effects_directory = root_directory.join("effects");
        let factions_directory = root_directory.join("factions");
        let feats_directory = root_directory.join("feats");
        let items_directory = root_directory.join("items");
        let monsters_directory = root_directory.join("monsters");
        let resources_directory = root_directory.join("resources");
        let species_directory = root_directory.join("species");
        let spells_directory = root_directory.join("spells");
        let subclasses_directory = root_directory.join("subclasses");
        let subspecies_directory = root_directory.join("subspecies");
        let zones_directory = root_directory.join("zones");

        let all_directories: Vec<&Path> = vec![
            actions_directory.as_path(),
            action_variants_directory.as_path(),
            backgrounds_directory.as_path(),
            classes_directory.as_path(),
            effects_directory.as_path(),
            factions_directory.as_path(),
            feats_directory.as_path(),
            items_directory.as_path(),
            monsters_directory.as_path(),
            resources_directory.as_path(),
            species_directory.as_path(),
            spells_directory.as_path(),
            subclasses_directory.as_path(),
            subspecies_directory.as_path(),
            zones_directory.as_path(),
        ];

        let rules_path = root_directory.join("rules.json");

        let mut errors: Vec<RegistryError> = Vec::new();

        let (
            (
                scripts_map,
                actions,
                action_variants,
                backgrounds,
                classes,
                effects,
                factions,
                feats,
                items,
                monsters,
                resources,
                species,
                spells,
                subclasses,
                subspecies,
                zones,
                rules,
            ),
            references,
        ) = registry_reference::record_references_scoped(|| {
            (
                // Load scripts first (but do not fail early).
                Self::load_scripts_from_directories(&all_directories, &mut errors),
                Registry::load_registry(&actions_directory, &mut errors),
                Registry::load_registry(&action_variants_directory, &mut errors),
                Registry::load_registry(&backgrounds_directory, &mut errors),
                Registry::load_registry(&classes_directory, &mut errors),
                Registry::load_registry(&effects_directory, &mut errors),
                Registry::load_registry(&factions_directory, &mut errors),
                Registry::load_registry(&feats_directory, &mut errors),
                Registry::load_registry(&items_directory, &mut errors),
                Registry::load_registry(&monsters_directory, &mut errors),
                Registry::load_registry(&resources_directory, &mut errors),
                Registry::load_registry(&species_directory, &mut errors),
                Registry::load_registry(&spells_directory, &mut errors),
                Registry::load_registry(&subclasses_directory, &mut errors),
                Registry::load_registry(&subspecies_directory, &mut errors),
                Registry::load_registry(&zones_directory, &mut errors),
                Rules::load(&rules_path, &mut errors),
            )
        });

        // Hashed while loading, so it can't describe files that were edited later
        let content_hash = hash_directory(root_directory)
            .map_err(|error| {
                errors.push(RegistryError::ReadDirectory {
                    directory: root_directory.to_path_buf(),
                    message: error.to_string(),
                })
            })
            .ok();

        // If anything failed, report all collected diagnostics once.
        if !errors.is_empty() {
            return Err(RegistryError::Many(errors));
        }

        let set = Self {
            actions: actions.expect("validated"),
            action_variants: action_variants.expect("validated"),
            backgrounds: backgrounds.expect("validated"),
            classes: classes.expect("validated"),
            effects: effects.expect("validated"),
            factions: factions.expect("validated"),
            feats: feats.expect("validated"),
            items: items.expect("validated"),
            monsters: monsters.expect("validated"),
            resources: resources.expect("validated"),
            scripts: Registry {
                entries: scripts_map,
            },
            species: species.expect("validated"),
            spells: spells.expect("validated"),
            subclasses: subclasses.expect("validated"),
            subspecies: subspecies.expect("validated"),
            zones: zones.expect("validated"),
            rules: rules.expect("validated"),
            content_hash: content_hash.expect("validated"),
        };

        set.validate_registry_references(&mut errors, &references);

        if !errors.is_empty() {
            return Err(RegistryError::Many(errors));
        }

        for entry in set.actions.entries.values() {
            let definition = &entry.definition;
            definition.kind.validate_phase_requirements(
                &definition.id,
                &definition.targeting,
                &set.action_variants,
            );
        }
        for entry in set.spells.entries.values() {
            let definition = &entry.definition;
            definition.kind.validate_phase_requirements(
                &definition.id,
                &definition.targeting,
                &set.action_variants,
            );
        }
        let max_level = set.rules.max_level();
        for entry in set.classes.entries.values() {
            if let Some(spellcasting) = &entry.value.base.spellcasting {
                spellcasting.validate(&entry.value.id, max_level);
            }
        }
        for entry in set.subclasses.entries.values() {
            if let Some(spellcasting) = &entry.value.base.spellcasting {
                spellcasting.validate(&entry.value.id, max_level);
            }
        }
        for entry in set.monsters.entries.values() {
            let definition = &entry.definition;
            if !set
                .rules
                .experience_by_challenge_rating
                .contains_key(&definition.challenge_rating)
            {
                panic!(
                    "Monster {} has challenge rating {}, which has no entry in the rules' experience_by_challenge_rating",
                    definition.id, definition.challenge_rating
                );
            }
        }

        Ok(set)
    }

    fn load_scripts_from_directories(
        directories: &[&Path],
        errors: &mut Vec<RegistryError>,
    ) -> HashMap<ScriptId, RegistryEntry<Script, Script>> {
        let mut scripts = HashMap::new();
        let mut script_id_to_path = HashMap::new();

        for directory in directories {
            if !directory.exists() {
                continue;
            }

            Self::load_scripts_from_directory_recursive(
                directory,
                &mut scripts,
                &mut script_id_to_path,
                errors,
            );
        }

        scripts
    }

    fn load_scripts_from_directory_recursive(
        directory: &Path,
        scripts: &mut HashMap<ScriptId, RegistryEntry<Script, Script>>,
        script_id_to_path: &mut HashMap<ScriptId, PathBuf>,
        errors: &mut Vec<RegistryError>,
    ) {
        let read_dir_iter = match fs::read_dir(directory) {
            Ok(iter) => iter,
            Err(error) => {
                errors.push(RegistryError::ReadDirectory {
                    directory: directory.to_path_buf(),
                    message: error.to_string(),
                });
                return;
            }
        };

        for entry_result in read_dir_iter {
            let entry = match entry_result {
                Ok(entry) => entry,
                Err(error) => {
                    errors.push(RegistryError::ReadDirectoryEntry {
                        directory: directory.to_path_buf(),
                        message: error.to_string(),
                    });
                    continue;
                }
            };

            let path = entry.path();

            if path.is_dir() {
                Self::load_scripts_from_directory_recursive(
                    &path,
                    scripts,
                    script_id_to_path,
                    errors,
                );
                continue;
            }

            // Skip non-lua files (assuming scripts are lua files).
            let ext = path.extension().and_then(|e| e.to_str());
            if ext.is_none() || ext != Some(LUA_FILE_EXTENSION) {
                continue;
            }

            match Script::try_from(entry) {
                Ok(script) => {
                    let id = script.id.clone();

                    if let Some(first_path) = script_id_to_path.get(&id).cloned() {
                        errors.push(RegistryError::DuplicateId {
                            id_debug: format!("{:?}", id),
                            first_path,
                            second_path: path.clone(),
                        });
                        continue;
                    }

                    script_id_to_path.insert(id.clone(), path.clone());
                    scripts.insert(
                        id,
                        RegistryEntry {
                            value: script.clone(),
                            definition: script,
                            path: path.clone(),
                        },
                    );
                }
                Err(script_error) => {
                    errors.push(RegistryError::ReadFile {
                        path: path.clone(),
                        message: format!("Failed to load script: {:?}", script_error),
                    });
                }
            }
        }
    }

    pub fn validate_registry_references(
        &self,
        errors: &mut Vec<RegistryError>,
        references: &ReferenceMap,
    ) {
        for (reference, labels) in references {
            if !self.find_registry_reference(errors, reference) {
                for label in labels {
                    errors.push(RegistryError::MissingRegistryEntry {
                        label: label.clone(),
                        reference: reference.clone(),
                        suggestion: Some(self.find_nearest_match(&reference)),
                    });
                }
            }
        }
    }

    pub fn find_registry_reference(
        &self,
        errors: &mut Vec<RegistryError>,
        reference: &RegistryReference,
    ) -> bool {
        match reference {
            RegistryReference::Action(id) => {
                // TODO: Find a way to unify or decouple action and spell IDs
                self.actions.entries.contains_key(id)
                    || self.spells.entries.contains_key(&SpellId::from(id))
            }
            RegistryReference::ActionVariant(id) => self.action_variants.entries.contains_key(id),
            RegistryReference::Background(id) => self.backgrounds.entries.contains_key(id),
            RegistryReference::Class(id) => self.classes.entries.contains_key(id),
            RegistryReference::Effect(id) => self.effects.entries.contains_key(id),
            RegistryReference::Faction(id) => self.factions.entries.contains_key(id),
            RegistryReference::Feat(id) => self.feats.entries.contains_key(id),
            RegistryReference::Item(id) => self.items.entries.contains_key(id),
            RegistryReference::Monster(id) => self.monsters.entries.contains_key(id),
            RegistryReference::Resource(id) => self.resources.entries.contains_key(id),
            RegistryReference::Species(id) => self.species.entries.contains_key(id),
            RegistryReference::Spell(id) => {
                self.spells.entries.contains_key(id)
                    || self.actions.entries.contains_key(&ActionId::from(id))
            }
            RegistryReference::Subclass(id) => self.subclasses.entries.contains_key(id),
            RegistryReference::Subspecies(id) => self.subspecies.entries.contains_key(id),
            RegistryReference::Script(id, functions) => {
                let found = self.scripts.entries.contains_key(id);

                if found {
                    let script_entry = &self.scripts.entries[id].value;
                    if !functions.iter().any(|f| f.defined_in_script(script_entry)) {
                        errors.push(RegistryError::ScriptError(ScriptError::MissingFunction {
                            function_name: functions
                                .iter()
                                .map(|f| f.fn_name())
                                .collect::<Vec<_>>()
                                .join(" or "),
                            script_id: id.clone(),
                        }));
                    }
                }

                found
            }
            RegistryReference::Zone(id) => self.zones.entries.contains_key(id),
        }
    }

    pub fn find_nearest_match(&self, reference: &RegistryReference) -> String {
        let (id_str, candidates) = match reference {
            RegistryReference::Action(id) => (id.to_string(), self.actions.all_keys_strings()),
            RegistryReference::ActionVariant(id) => {
                (id.to_string(), self.action_variants.all_keys_strings())
            }
            RegistryReference::Background(id) => {
                (id.to_string(), self.backgrounds.all_keys_strings())
            }
            RegistryReference::Class(id) => (id.to_string(), self.classes.all_keys_strings()),
            RegistryReference::Effect(id) => (id.to_string(), self.effects.all_keys_strings()),
            RegistryReference::Faction(id) => (id.to_string(), self.factions.all_keys_strings()),
            RegistryReference::Feat(id) => (id.to_string(), self.feats.all_keys_strings()),
            RegistryReference::Item(id) => (id.to_string(), self.items.all_keys_strings()),
            RegistryReference::Monster(id) => (id.to_string(), self.monsters.all_keys_strings()),
            RegistryReference::Resource(id) => (id.to_string(), self.resources.all_keys_strings()),
            RegistryReference::Species(id) => (id.to_string(), self.species.all_keys_strings()),
            RegistryReference::Spell(id) => (id.to_string(), self.spells.all_keys_strings()),
            RegistryReference::Subclass(id) => (id.to_string(), self.subclasses.all_keys_strings()),
            RegistryReference::Subspecies(id) => {
                (id.to_string(), self.subspecies.all_keys_strings())
            }
            RegistryReference::Script(id, _) => (
                id.to_string(),
                self.scripts
                    .entries
                    .keys()
                    .map(|k| format!("{}", k))
                    .collect(),
            ),
            RegistryReference::Zone(id) => (id.to_string(), self.zones.all_keys_strings()),
        };

        let mut best_match = String::new();
        let mut best_distance = usize::MAX;

        for candidate in candidates {
            let distance = strsim::levenshtein(&id_str, &candidate);
            if distance < best_distance {
                best_distance = distance;
                best_match = candidate;
            }
        }

        best_match
    }
}

macro_rules! define_registry {
    ($registry_name:ident, $key_type:ty, $value_type:ty, $field:ident) => {
        pub struct $registry_name;

        impl $registry_name {
            pub fn get(key: &$key_type) -> Option<&'static $value_type> {
                REGISTRIES.$field.entries.get(key).map(|entry| &entry.value)
            }

            pub fn keys() -> impl Iterator<Item = &'static $key_type> + 'static {
                REGISTRIES.$field.entries.keys()
            }

            pub fn values() -> impl Iterator<Item = &'static $value_type> + 'static {
                REGISTRIES.$field.entries.values().map(|entry| &entry.value)
            }
        }
    };
}

define_registry!(ActionsRegistry, ActionId, Action, actions);
define_registry!(
    ActionVariantsRegistry,
    ActionVariantId,
    ActionVariant,
    action_variants
);
define_registry!(BackgroundsRegistry, BackgroundId, Background, backgrounds);
define_registry!(ClassesRegistry, ClassId, Class, classes);
define_registry!(EffectsRegistry, EffectId, Effect, effects);
define_registry!(FactionsRegistry, FactionId, Faction, factions);
define_registry!(FeatsRegistry, FeatId, Feat, feats);
define_registry!(ItemsRegistry, ItemId, ItemInstance, items);
define_registry!(MonstersRegistry, MonsterId, MonsterDefinition, monsters);
define_registry!(ResourcesRegistry, ResourceId, Resource, resources);
define_registry!(ScriptsRegistry, ScriptId, Script, scripts);
define_registry!(SpeciesRegistry, SpeciesId, Species, species);
define_registry!(SpellsRegistry, SpellId, Spell, spells);
define_registry!(SubclassesRegistry, SubclassId, Subclass, subclasses);
define_registry!(SubspeciesRegistry, SubspeciesId, Subspecies, subspecies);
define_registry!(ZonesRegistry, ZoneId, Zone, zones);

pub fn rules() -> &'static Rules {
    &REGISTRIES.rules
}

#[cfg(test)]
mod tests {
    use rstest::rstest;

    use super::*;
    use crate::test_utils::temp_directory::TempDirectory;

    #[rstest]
    #[case::top_level("effect.dash", "dash.json", true)]
    #[case::folders("effect.spell.hex.charisma", "spell/hex/charisma.json", true)]
    #[case::flattened("effect.spell.hex.charisma", "spell/hex_charisma.json", false)]
    #[case::dot_in_file_name("effect.spell.hex.charisma", "spell/hex.charisma.json", false)]
    #[case::missing_folder("effect.spell.hex.charisma", "hex/charisma.json", false)]
    #[case::other_name("effect.dash", "disengage.json", false)]
    fn id_has_to_match_the_path(#[case] id: &str, #[case] path: &str, #[case] valid: bool) {
        let content = format!(r#"{{"id": "nat20_core::{id}", "kind": "buff", "description": ""}}"#);
        let directory = TempDirectory::new(&[(path, &content)]);

        let error =
            Registry::<EffectId, Effect, EffectDefinition>::load_from_directory(directory.path())
                .err();

        match error {
            None => assert!(valid, "{path} was accepted for {id}"),
            Some(RegistryError::Many(errors))
                if matches!(errors.as_slice(), [RegistryError::MisplacedEntry { .. }]) =>
            {
                assert!(!valid, "{path} was rejected for {id}")
            }
            Some(error) => panic!("{error}"),
        }
    }
}
