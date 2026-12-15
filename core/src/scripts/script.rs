use std::{
    fmt::Display,
    fs::{self, DirEntry},
};

use strum::EnumIter;

use crate::{
    components::id::{IdProvider, ScriptId},
    registry::registry::REGISTRIES_FOLDER,
};

pub const LUA_FILE_EXTENSION: &str = "lua";

#[derive(Debug, Clone)]
pub enum ScriptError {
    MissingFileExtension,
    InvalidFileExtension(String),
    MissingFunction {
        function_name: String,
        script_id: ScriptId,
    },
    LoadError(String),
    RuntimeError(String),
}

impl Display for ScriptError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ScriptError::MissingFileExtension => {
                write!(f, "Script file is missing a file extension")
            }
            ScriptError::InvalidFileExtension(ext) => {
                write!(
                    f,
                    "Invalid script file extension: {}, expected '{}'",
                    ext, LUA_FILE_EXTENSION
                )
            }
            ScriptError::MissingFunction {
                function_name,
                script_id,
            } => {
                write!(
                    f,
                    "Missing function '{}' in script '{}'",
                    function_name, script_id
                )
            }
            ScriptError::LoadError(message) => write!(f, "Script load error: {}", message),
            ScriptError::RuntimeError(message) => write!(f, "Script runtime error: {}", message),
        }
    }
}

#[derive(Debug, Clone)]
pub struct Script {
    pub id: ScriptId,
    pub file_path: String,
    pub content: String,
}

impl TryFrom<DirEntry> for Script {
    type Error = ScriptError;

    fn try_from(value: DirEntry) -> Result<Self, Self::Error> {
        let full_file_path = value.path();
        let file_name = full_file_path
            .file_stem()
            .and_then(|s| s.to_str())
            .ok_or_else(|| ScriptError::LoadError("Invalid file name".to_string()))?;
        let content = fs::read_to_string(&full_file_path).map_err(|e| {
            ScriptError::LoadError(format!(
                "Failed to read script file {:?}: {}",
                full_file_path, e
            ))
        })?;

        let file_extension = full_file_path
            .extension()
            .and_then(|s| s.to_str())
            .ok_or(ScriptError::MissingFileExtension)?;

        if file_extension != LUA_FILE_EXTENSION {
            return Err(ScriptError::InvalidFileExtension(
                file_extension.to_string(),
            ));
        }

        // Keep visiting parent folders until we reach the registry root
        let mut script_id = file_name.to_string();
        let mut file_path = full_file_path.clone();
        while let Some(parent) = file_path.parent() {
            if let Some(folder_name) = parent.file_name().and_then(|s| s.to_str()) {
                if folder_name == REGISTRIES_FOLDER {
                    break;
                }
                // Convert plural folder names to singular for script IDs
                let folder_name = folder_name.trim_end_matches('s');
                script_id = format!("{}.{}", folder_name, script_id);
            }
            file_path = parent.to_path_buf();
        }
        let id = ScriptId::new("nat20_core", format!("script.{}", script_id));

        Ok(Script {
            id,
            file_path: full_file_path.to_string_lossy().to_string(),
            content,
        })
    }
}

impl IdProvider for Script {
    type Id = ScriptId;

    fn id(&self) -> &Self::Id {
        &self.id
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, PartialOrd, Ord, EnumIter)]
pub enum ScriptFunction {
    ActionHook,
    ActionPayload,
    ActionResultHook,
    ActionUsability,
    ActionUsabilityHook,
    ArmorClassHook,
    AttackedHook,
    D20AbilityHook,
    D20CheckHook,
    D20CheckResultHook,
    DamageRollHook,
    DamageRollResultHook,
    DeathHook,
    EffectLifetimeHook,
    EventFilter,
    PostDamageMitigationHook,
    PreDamageMitigationHook,
    PreDeathHook,
    ReactionBody,
    ReactionTrigger,
    ResourceCostHook,
    RestHook,
    SpeedHook,
    TargetUsability,
    TurnStartHook,
}

impl ScriptFunction {
    pub fn fn_name(&self) -> &str {
        match self {
            ScriptFunction::ActionHook => "action_hook",
            ScriptFunction::ActionPayload => "action_payload",
            ScriptFunction::ActionResultHook => "action_result_hook",
            ScriptFunction::ActionUsability => "action_usability",
            ScriptFunction::ActionUsabilityHook => "action_usability_hook",
            ScriptFunction::ArmorClassHook => "armor_class_hook",
            ScriptFunction::AttackedHook => "attacked_hook",
            ScriptFunction::D20AbilityHook => "d20_ability_hook",
            ScriptFunction::D20CheckHook => "d20_check_hook",
            ScriptFunction::D20CheckResultHook => "d20_result_hook",
            ScriptFunction::DamageRollHook => "damage_roll_hook",
            ScriptFunction::DamageRollResultHook => "damage_roll_result_hook",
            ScriptFunction::DeathHook => "death_hook",
            ScriptFunction::EffectLifetimeHook => "effect_lifetime_hook",
            ScriptFunction::EventFilter => "event_filter",
            ScriptFunction::PostDamageMitigationHook => "post_damage_mitigation_hook",
            ScriptFunction::PreDamageMitigationHook => "pre_damage_mitigation_hook",
            ScriptFunction::PreDeathHook => "pre_death_hook",
            ScriptFunction::ReactionBody => "reaction_body",
            ScriptFunction::ReactionTrigger => "reaction_trigger",
            ScriptFunction::ResourceCostHook => "resource_cost_hook",
            ScriptFunction::RestHook => "rest_hook",
            ScriptFunction::SpeedHook => "speed_hook",
            ScriptFunction::TargetUsability => "target_usability",
            ScriptFunction::TurnStartHook => "turn_start_hook",
        }
    }

    pub fn defined_in_script(&self, script: &Script) -> bool {
        script
            .content
            .contains(&format!("function {}(", self.fn_name()))
    }
}
