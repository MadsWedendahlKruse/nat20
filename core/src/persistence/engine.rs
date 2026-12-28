use std::{
    collections::HashMap,
    fs::File,
    mem,
    path::{Path, PathBuf},
    sync::Arc,
};

use hecs::World;
use serde::{Deserialize, Serialize};

use crate::{
    components::effects::effect_manager::EffectManager,
    engine::{
        encounter::{Encounter, EncounterId},
        engine_state::EngineState,
        entity_census::EntityCensus,
        event::{EventDispatcher, EventId, EventKind, EventLog},
        geometry::{GeometrySourceError, WorldGeometry, WorldGeometrySource},
        prompt::PromptManager,
        session::Session,
    },
    persistence::{
        self,
        registry::{LoadPolicy, RegistryLoadBlocker},
        world::WorldSaveBlocker,
    },
    registry::registry_reference::{self, ReferenceMap},
    systems,
};

/// Saves the current engine state to the specified [`SaveFileTarget`].
/// Returns a [`SaveFileSource`] representing where the engine state was saved,
/// which can then be loaded using [`load_engine_state`].
pub fn save_engine_state<'engine>(
    engine_state: &'engine EngineState,
    target: impl Into<SaveFileTarget>,
) -> Result<SaveFileSource, EngineSaveBlocker> {
    can_save(engine_state)?;

    let save_file = SaveFileRef::from(engine_state);

    match target.into() {
        SaveFileTarget::Path(path_buf) => {
            let file = File::create(&path_buf)?;
            serde_json::to_writer_pretty(file, &save_file)?;
            return Ok(SaveFileSource::Path(path_buf));
        }

        SaveFileTarget::Struct => {
            // Several fields on the EngineState don't implement Clone, so we serialize
            // and then deserialize it to create an owned copy of the save file.
            // We can skip the registry validation since we know it was already valid
            // when we serialized it.
            let serde_json_string = serde_json::to_string_pretty(&save_file)?;
            let save_file = serde_json::from_str(&serde_json_string)?;
            return Ok(SaveFileSource::Struct(save_file));
        }

        SaveFileTarget::String => {
            let serde_json_string = serde_json::to_string_pretty(&save_file)?;
            return Ok(SaveFileSource::String(serde_json_string));
        }
    }
}

/// The contents of a save file, but possibly from the middle of an action, which can't
/// be resumed after loading it. Only good enough for a replica.
pub(crate) fn serialize_unchecked(engine_state: &EngineState) -> serde_json::Result<String> {
    serde_json::to_string(&SaveFileRef::from(engine_state))
}

/// Everything about loading a save that the player may have to decide on, without
/// actually loading it. Nothing is dropped yet, so load the result with the same policy.
pub fn read_save_file(
    save_file_source: impl Into<SaveFileSource>,
    policy: LoadPolicy,
) -> Result<SaveFile, EngineLoadBlocker> {
    let save_file = SaveFile::try_from(save_file_source.into())?;
    Ok(persistence::registry::validate_registry_references(
        save_file, policy,
    )?)
}

/// Loads the engine state from the specified [`SaveFileSource`].
/// The `policy` parameter determines how registry references are validated.
/// Returns the reconstructed [`EngineState`] if successful.
pub fn load_engine_state(
    save_file_source: impl Into<SaveFileSource>,
    policy: LoadPolicy,
) -> Result<EngineState, EngineLoadBlocker> {
    let mut save_file = read_save_file(save_file_source, policy)?;
    let references = mem::take(&mut save_file.references);

    let mut engine_state = build_engine_state(save_file)?;
    if policy == LoadPolicy::DropDroppable {
        persistence::registry::drop_missing_references(&mut engine_state, &references);
    }
    register_end_conditions(&mut engine_state);
    Ok(engine_state)
}

/// The counterpart of [`serialize_unchecked`]. Whoever made the original has already
/// decided what to do about missing content, and a replica has to show the same world.
/// It's never updated, so it doesn't need any listeners either.
pub(crate) fn load_unchecked(json: &str) -> Result<EngineState, EngineLoadBlocker> {
    build_engine_state(serde_json::from_str(json)?)
}

fn build_engine_state(save_file: SaveFile) -> Result<EngineState, EngineLoadBlocker> {
    Ok(EngineState {
        world: save_file.world,
        geometry: Arc::new(WorldGeometry::try_from(WorldGeometrySource::Cached {
            identifier: save_file.geometry.clone(),
        })?),
        encounters: save_file.encounters,
        prompts: save_file.prompts,
        event_log: save_file.event_log,
        event_dispatcher: EventDispatcher::default(),
        entity_census: save_file.entity_directory,
        session: Session::default(),
    })
}

/// The listeners are closures, so the dispatcher can't be saved
fn register_end_conditions(engine_state: &mut EngineState) {
    let entities: Vec<_> = engine_state
        .world
        .query::<&EffectManager>()
        .iter()
        .map(|(entity, _)| entity)
        .collect();
    for entity in entities {
        systems::effects::register_all_end_conditions(engine_state, entity);
    }
}

/// A reference to the current engine state for serialization purposes.
/// We don't want to clone the entire engine state, so we use references with a
/// lifetime tied to the engine state.
#[derive(Serialize)]
struct SaveFileRef<'engine> {
    #[serde(with = "persistence::world")]
    world: &'engine World,
    prompts: &'engine PromptManager,
    encounters: &'engine HashMap<EncounterId, Encounter>,
    event_log: &'engine EventLog,
    entity_directory: &'engine EntityCensus,
    geometry: String,
}

impl<'engine> From<&'engine EngineState> for SaveFileRef<'engine> {
    fn from(engine_state: &'engine EngineState) -> Self {
        Self {
            world: &engine_state.world,
            event_log: &engine_state.event_log,
            entity_directory: &engine_state.entity_census,
            encounters: &engine_state.encounters,
            prompts: &engine_state.prompts,
            geometry: engine_state.geometry.identifier.clone(),
        }
    }
}

pub enum SaveFileTarget {
    Path(PathBuf),
    Struct,
    String,
}

impl<T> From<T> for SaveFileTarget
where
    T: AsRef<Path>,
{
    fn from(path: T) -> Self {
        SaveFileTarget::Path(path.as_ref().to_path_buf())
    }
}

#[derive(Debug)]
pub enum EngineSaveBlocker {
    World(WorldSaveBlocker),
    /// What a roll is for is often a callback, which can't be saved
    PendingRolls(Vec<EventId>),
    Io(std::io::Error),
    SerdeJson(serde_json::Error),
}

impl From<WorldSaveBlocker> for EngineSaveBlocker {
    fn from(blocker: WorldSaveBlocker) -> Self {
        EngineSaveBlocker::World(blocker)
    }
}

impl From<std::io::Error> for EngineSaveBlocker {
    fn from(blocker: std::io::Error) -> Self {
        EngineSaveBlocker::Io(blocker)
    }
}

impl From<serde_json::Error> for EngineSaveBlocker {
    fn from(blocker: serde_json::Error) -> Self {
        EngineSaveBlocker::SerdeJson(blocker)
    }
}

pub fn can_save(engine_state: &EngineState) -> Result<(), EngineSaveBlocker> {
    persistence::world::can_save(&engine_state.world)?;

    let pending_rolls: Vec<_> = engine_state
        .prompts
        .scopes()
        .values()
        .flat_map(|scope| scope.pending_events())
        .filter(|pending| {
            matches!(
                pending.event.kind,
                EventKind::D20CheckPerformed { .. } | EventKind::DamageRollPerformed { .. }
            )
        })
        .map(|pending| pending.event.id)
        .collect();
    if !pending_rolls.is_empty() {
        return Err(EngineSaveBlocker::PendingRolls(pending_rolls));
    }

    Ok(())
}

/// The actual save file structure that is deserialized when loading the engine state.
/// The structure mirrors [`SaveFileRef`], except it actually owns the data.
#[derive(Serialize, Deserialize)]
pub struct SaveFile {
    #[serde(with = "persistence::world")]
    pub world: World,
    pub prompts: PromptManager,
    pub encounters: HashMap<EncounterId, Encounter>,
    pub event_log: EventLog,
    pub entity_directory: EntityCensus,
    pub geometry: String,

    #[serde(skip)]
    pub path: PathBuf,
    #[serde(skip)]
    pub references: ReferenceMap,
}

#[derive(Serialize, Deserialize)]
pub enum SaveFileSource {
    Path(PathBuf),
    // TODO: It is only the registry references stored in the `references` field
    // on the SaveFile that are actually validated, so if the World is modified
    // such that it refers to some different registry entries, those aren't
    // actually validated during the load process.
    //
    // Not serializable for the same reason: `references` would be lost on the
    // way, so missing content would pass validation.
    #[serde(skip)]
    Struct(SaveFile),
    String(String),
}

impl TryFrom<SaveFileSource> for SaveFile {
    type Error = EngineLoadBlocker;

    fn try_from(source: SaveFileSource) -> Result<SaveFile, EngineLoadBlocker> {
        match source {
            SaveFileSource::Path(path) => {
                let file = File::open(&path)?;
                let (result, references) = registry_reference::record_references_scoped(|| {
                    registry_reference::with_label(path.to_path_buf(), || {
                        serde_json::from_reader::<_, SaveFile>(file)
                    })
                });
                let mut save_file = result?;
                save_file.path = path;
                save_file.references = references;
                Ok(save_file)
            }

            SaveFileSource::Struct(save_file) => Ok(save_file),

            SaveFileSource::String(string) => {
                let (result, references) = registry_reference::record_references_scoped(|| {
                    serde_json::from_str::<SaveFile>(&string)
                });
                let mut save_file = result?;
                save_file.references = references;
                Ok(save_file)
            }
        }
    }
}

impl<T> From<T> for SaveFileSource
where
    T: AsRef<Path>,
{
    fn from(path: T) -> Self {
        SaveFileSource::Path(path.as_ref().to_path_buf())
    }
}

impl From<SaveFile> for SaveFileSource {
    fn from(save_file: SaveFile) -> Self {
        SaveFileSource::Struct(save_file)
    }
}

impl std::fmt::Debug for SaveFileSource {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            SaveFileSource::Path(path) => f.debug_struct("Path").field("path", path).finish(),
            SaveFileSource::Struct(_) => write!(f, "Struct(...)"),
            SaveFileSource::String(string) => {
                f.debug_struct("String").field("string", string).finish()
            }
        }
    }
}

#[derive(Debug)]
pub enum EngineLoadBlocker {
    Registry(RegistryLoadBlocker),
    Io(std::io::Error),
    SerdeJson(serde_json::Error),
    Geometry(GeometrySourceError),
}

impl From<RegistryLoadBlocker> for EngineLoadBlocker {
    fn from(blocker: RegistryLoadBlocker) -> Self {
        EngineLoadBlocker::Registry(blocker)
    }
}

impl From<std::io::Error> for EngineLoadBlocker {
    fn from(blocker: std::io::Error) -> Self {
        EngineLoadBlocker::Io(blocker)
    }
}

impl From<serde_json::Error> for EngineLoadBlocker {
    fn from(blocker: serde_json::Error) -> Self {
        EngineLoadBlocker::SerdeJson(blocker)
    }
}

impl From<GeometrySourceError> for EngineLoadBlocker {
    fn from(blocker: GeometrySourceError) -> Self {
        EngineLoadBlocker::Geometry(blocker)
    }
}
