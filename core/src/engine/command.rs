use std::{collections::HashSet, fmt::Debug, sync::Arc};

use crate::{
    components::{
        actions::action::ActionConditionResolution,
        activity::{Activity, ActivityError},
        d20::D20CheckDC,
        damage::DamageRollResult,
        id::{EntityIdentifier, ItemId, Name},
        items::{equipment::slots::EquipmentSlot, inventory::InventoryItemIdentifier},
        level::CharacterLevels,
        level_up::LevelUpDecision,
        resource::RechargeRule,
        time::TimeStep,
    },
    engine::{
        action_prompt::ActionData,
        encounter::EncounterId,
        engine_state::EngineState,
        event::{Event, EventKind},
    },
    entities::{
        common::{EntityTemplate, SpawnError, SpawnTemplate},
        creature::CharacterTemplate,
    },
    persistence::{
        self,
        engine::{EngineLoadBlocker, SaveFileSource},
        registry::LoadPolicy,
    },
    systems::{
        self,
        combat::EndTurnError,
        geometry::Pose,
        inventory::{InventoryEquipError, InventoryUnequipError, ItemLocation, TakeItemError},
        level_up::session::ApplyLevelUpError,
        time::RestKind,
    },
};
use hecs::Entity;
use rerecast::Config;
use serde::{Deserialize, Serialize};
use uuid::Uuid;

/// Someone playing the game, as opposed to the creatures they control. Stays the same
/// from one session to the next, so a save knows whose creatures are whose.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, Serialize, Deserialize)]
pub struct PlayerId(pub Uuid);

/// Represents the possible commands that can be applied to the engine state.
///
/// Rather than handing out direct mutable references to the engine state, commands
/// encapsulate changes to the engine state in a controlled manner, which makes
/// it significantly easier to keep things synchronized, and to prevent someone
/// from doing something they're not supposed to.
///
/// Commands are categorized into different types, such as `Action` and `Inventory`,
/// each with their own specific set of operations and associated errors. For a
/// description of each command type refer to the respective enum documentation.
#[derive(Debug, Serialize, Deserialize)]
pub enum Command {
    Action(ActionCommand),
    Inventory(InventoryCommand),
    Character(CharacterCommand),
    Host(HostCommand),
    Debug(DebugCommand),
}

impl Command {
    /// Everything that's required of the player issuing the command. It's up to the
    /// caller of `apply` to check it, since the engine doesn't know who that is.
    pub fn permissions(&self) -> Vec<Permission> {
        match self {
            Command::Action(action_command) => action_command.permissions(),
            Command::Inventory(inventory_command) => inventory_command.permissions(),
            Command::Character(character_command) => character_command.permissions(),
            Command::Host(_) | Command::Debug(_) => vec![Permission::Host],
        }
    }

    // TODO: currently takes ownership of the command, not sure if it's ever relevant
    // to be able to reuse it after applying?
    pub fn apply(self, engine_state: &mut EngineState) -> Result<CommandOutcome, CommandError> {
        // The entity can be gone by the time the command gets here
        for permission in self.permissions() {
            if let Permission::Control(entity) = permission
                && !engine_state.world.contains(entity)
            {
                return Err(CommandError::EntityNotFound(entity));
            }
        }

        match self {
            Command::Action(action_command) => action_command
                .apply(engine_state)
                .map_err(CommandError::Action)?,
            Command::Inventory(inventory_command) => inventory_command
                .apply(engine_state)
                .map_err(CommandError::Inventory)?,
            Command::Character(character_command) => {
                return character_command
                    .apply(engine_state)
                    .map_err(CommandError::Character);
            }
            Command::Host(host_command) => {
                return host_command.apply(engine_state).map_err(CommandError::Host);
            }
            Command::Debug(debug_command) => {
                return debug_command
                    .apply(engine_state)
                    .map_err(CommandError::Debug);
            }
        }

        Ok(CommandOutcome::Applied)
    }
}

/// What the caller may need to follow up on after a command was applied
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CommandOutcome {
    /// Nothing to follow up on, the effects are in the engine state
    Applied,
    /// The new character doesn't belong to anyone yet
    CharacterCreated(Entity),
    /// This is a different world now, so nothing that was known about the old one
    /// still holds
    LoadedWorld,
}

#[derive(Debug)]
pub enum CommandError {
    EntityNotFound(Entity),
    Action(ActionCommandError),
    Inventory(InventoryCommandError),
    Character(CharacterCommandError),
    Host(HostCommandError),
    Debug(DebugCommandError),
}

/// Commands require specific permissions to be executed, e.g. a player can't just
/// take control of another player's entities, and only the host is allowed to load
/// a new save file.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Permission {
    Host,
    Control(Entity),
}

/// Commands used in the context of an entity performing actions.
#[derive(Debug, Serialize, Deserialize)]
pub enum ActionCommand {
    Activity(Activity),
    EndTurn { entity: Entity },
}

impl ActionCommand {
    fn permissions(&self) -> Vec<Permission> {
        let entity = match self {
            ActionCommand::Activity(Activity::Move { entity, .. }) => *entity,
            ActionCommand::Activity(
                Activity::Act { action } | Activity::MoveAndAct { action, .. },
            ) => action.actor(),
            ActionCommand::EndTurn { entity } => *entity,
        };
        vec![Permission::Control(entity)]
    }

    fn apply(self, engine_state: &mut EngineState) -> Result<(), ActionCommandError> {
        match self {
            ActionCommand::Activity(activity) => engine_state
                .submit_activity(activity)
                .map_err(ActionCommandError::ActivityError),

            ActionCommand::EndTurn { entity } => systems::combat::end_turn(engine_state, entity)
                .map_err(ActionCommandError::EndTurnError),
        }
    }
}

#[derive(Debug)]
pub enum ActionCommandError {
    ActivityError(ActivityError),
    EndTurnError(EndTurnError),
}

/// Commands used to modify an entity's inventory, such as equipping and
/// unequipping items.
#[derive(Debug, Serialize, Deserialize)]
pub enum InventoryCommand {
    Equip {
        entity: Entity,
        item: InventoryItemIdentifier,
        expected: ItemId,
    },
    Unequip {
        entity: Entity,
        slot: EquipmentSlot,
        expected: ItemId,
    },
    Drop {
        entity: Entity,
        item: ItemLocation,
        expected: ItemId,
    },
}

impl InventoryCommand {
    fn permissions(&self) -> Vec<Permission> {
        match self {
            InventoryCommand::Equip { entity, .. }
            | InventoryCommand::Unequip { entity, .. }
            | InventoryCommand::Drop { entity, .. } => vec![Permission::Control(*entity)],
        }
    }

    fn apply(self, engine_state: &mut EngineState) -> Result<(), InventoryCommandError> {
        match self {
            InventoryCommand::Equip {
                entity,
                item,
                expected,
            } => {
                check_item_existence(engine_state, entity, &item.clone().into(), &expected)?;
                systems::inventory::equip(engine_state, entity, &item)
                    .map_err(InventoryCommandError::EquipError)
            }

            InventoryCommand::Unequip {
                entity,
                slot,
                expected,
            } => {
                check_item_existence(engine_state, entity, &slot.clone().into(), &expected)?;
                systems::inventory::unequip(engine_state, entity, &slot)
                    .map_err(InventoryCommandError::UnequipError)
            }

            InventoryCommand::Drop {
                entity,
                item,
                expected,
            } => {
                check_item_existence(engine_state, entity, &item, &expected)?;
                match systems::inventory::drop_item(engine_state, entity, &item) {
                    Ok(dropped) => Ok(()),
                    Err(error) => Err(InventoryCommandError::DropError(error)),
                }
            }
        }
    }
}

fn check_item_existence(
    engine_state: &mut EngineState,
    entity: Entity,
    item: &ItemLocation,
    expected: &ItemId,
) -> Result<(), InventoryCommandError> {
    let Some(found) = systems::inventory::get_item(&mut engine_state.world, entity, item) else {
        return Err(InventoryCommandError::ExpectedItemMismatch {
            expected: expected.clone(),
            found: None,
        });
    };

    if &found != expected {
        return Err(InventoryCommandError::ExpectedItemMismatch {
            expected: expected.clone(),
            found: Some(found.clone()),
        });
    }

    Ok(())
}

#[derive(Debug)]
pub enum InventoryCommandError {
    ExpectedItemMismatch {
        expected: ItemId,
        found: Option<ItemId>,
    },
    EquipError(InventoryEquipError),
    UnequipError(InventoryUnequipError),
    DropError(TakeItemError),
}

/// Commands for creating characters, building them up and handing them over
#[derive(Debug, Serialize, Deserialize)]
pub enum CharacterCommand {
    /// The decisions are drafted on the client and replayed here, level by level
    Create { template: CharacterTemplate },
    /// Take the next level, which the character needs the experience for
    LevelUp {
        entity: Entity,
        decisions: Vec<LevelUpDecision>,
    },
    /// Give the entity to another player for good. Unlike `HostCommand::AssignOwner`
    /// this is up to whoever controls it, so they can't take it back themselves.
    TransferControl { entity: Entity, player: PlayerId },
}

impl CharacterCommand {
    fn permissions(&self) -> Vec<Permission> {
        match self {
            CharacterCommand::Create { .. } => vec![],
            CharacterCommand::LevelUp { entity, .. } => vec![Permission::Control(*entity)],
            CharacterCommand::TransferControl { entity, .. } => {
                vec![Permission::Control(*entity)]
            }
        }
    }

    fn apply(
        self,
        engine_state: &mut EngineState,
    ) -> Result<CommandOutcome, CharacterCommandError> {
        match self {
            CharacterCommand::Create { template } => template
                .spawn(engine_state, None)
                .map(CommandOutcome::CharacterCreated)
                .map_err(CharacterCommandError::CreateFailed),

            CharacterCommand::LevelUp { entity, decisions } => {
                let can_level_up = engine_state
                    .world
                    .get::<&CharacterLevels>(entity)
                    .is_ok_and(|levels| levels.can_level_up());
                if !can_level_up {
                    return Err(CharacterCommandError::CannotLevelUp(entity));
                }
                if systems::combat::is_in_combat(engine_state, entity) {
                    return Err(CharacterCommandError::LevelUpInCombat(entity));
                }

                // A rejected decision would leave the character with half a level, so
                // make sure that all of them work before touching the real one
                let mut sandbox = engine_state.sandbox_with(entity);
                for engine_state in [&mut sandbox, engine_state] {
                    systems::level_up::session::apply_level_up_decision(
                        engine_state,
                        entity,
                        1,
                        &decisions,
                    )
                    .map_err(CharacterCommandError::LevelUpFailed)?;
                }

                let level =
                    systems::helpers::get_component::<CharacterLevels>(&engine_state.world, entity)
                        .total_level();
                engine_state.process_event(Event::new(EventKind::LeveledUp {
                    entity: EntityIdentifier::from_world(&engine_state.world, entity),
                    level,
                }));

                Ok(CommandOutcome::Applied)
            }

            CharacterCommand::TransferControl { entity, player } => {
                systems::control::set_owner(&mut engine_state.world, entity, Some(player))
                    .map(|_| CommandOutcome::Applied)
                    .map_err(|_| CharacterCommandError::EntityNotFound(entity))
            }
        }
    }
}

#[derive(Debug)]
pub enum CharacterCommandError {
    CreateFailed(ApplyLevelUpError),
    LevelUpFailed(ApplyLevelUpError),
    /// Not enough experience, already at the max level, or not a character
    CannotLevelUp(Entity),
    LevelUpInCombat(Entity),
    EntityNotFound(Entity),
}

/// Commands restricted to the host of the game
#[derive(Debug, Serialize, Deserialize)]
pub enum HostCommand {
    // Saving does not require a mutable reference to the engine state, so we don't
    // need a command for it. This also means that any of the clients can trigger a
    // save on their machine. Not sure if there's some scenario where this could be
    // problematic?
    Load {
        source: SaveFileSource,
        policy: LoadPolicy,
    },
    /// Decide which player a creature belongs to, if any
    AssignOwner {
        entity: Entity,
        player: Option<PlayerId>,
    },
}

impl HostCommand {
    fn apply(self, engine_state: &mut EngineState) -> Result<CommandOutcome, HostCommandError> {
        match self {
            HostCommand::Load { source, policy } => {
                let loaded = persistence::engine::load_engine_state(source, policy)
                    .map_err(HostCommandError::LoadError)?;
                *engine_state = loaded;
                Ok(CommandOutcome::LoadedWorld)
            }

            HostCommand::AssignOwner { entity, player } => {
                systems::control::set_owner(&mut engine_state.world, entity, player)
                    .map(|_| CommandOutcome::Applied)
                    .map_err(|_| HostCommandError::EntityNotFound(entity))
            }
        }
    }
}

#[derive(Debug)]
pub enum HostCommandError {
    LoadError(EngineLoadBlocker),
    EntityNotFound(Entity),
}

/// Commands used for debugging purposes within the engine. These should not be
/// used in normal gameplay scenarios.
#[derive(Debug, Serialize, Deserialize)]
pub enum DebugCommand {
    Despawn {
        entity: Entity,
    },
    Spawn {
        template: SpawnTemplate,
    },
    Damage {
        entity: Entity,
        damage: DamageRollResult,
        action: Option<ActionData>,
        resolution: Option<ActionConditionResolution>,
    },
    Heal {
        entity: Entity,
        amount: u32,
    },
    RechargeResources {
        entity: Entity,
        rule: RechargeRule,
    },
    D20Check {
        entity: Entity,
        dc: D20CheckDC,
    },
    GiveItem {
        entity: Entity,
        item: ItemId,
    },
    TimeStep {
        entity: Entity,
        time_step: TimeStep,
    },
    /// TODO: This should be a legitimate command in the future
    Rest {
        entities: Vec<Entity>,
        rest_kind: RestKind,
    },
    SetPosition {
        entity: Entity,
        pose: Pose,
    },
    AddExperience {
        entity: Entity,
        amount: u32,
    },

    // TODO: Encounters should start and end automatically when entering/leaving combat
    StartEncounter {
        entities: HashSet<Entity>,
        id: EncounterId,
    },
    EndEncounter {
        id: EncounterId,
    },

    // Low-level engine debugging
    Update {
        delta_time: f32,
    },
    RebuildNavmesh {
        config: Config,
    },
    UpdateSearchParameters {
        search_delta: f32,
        search_steps: u32,
    },
}

impl DebugCommand {
    fn apply(self, engine_state: &mut EngineState) -> Result<CommandOutcome, DebugCommandError> {
        match self {
            DebugCommand::Despawn { entity } => {
                engine_state
                    .despawn(entity)
                    .map_err(|_| DebugCommandError::EntityNotFound(entity))?;
                Ok(CommandOutcome::Applied)
            }

            DebugCommand::Spawn { template } => {
                let entity = template
                    .spawn(engine_state, None)
                    .map_err(DebugCommandError::SpawnFailed)?;

                // Several copies of one creature are much easier to tell apart in
                // the log when their names differ
                if let Ok(mut name) = engine_state.world.get::<&mut Name>(entity) {
                    *name = Name::new(format!("{} ({:?})", name.as_str(), entity));
                }

                Ok(match template {
                    SpawnTemplate::Character { .. } => CommandOutcome::CharacterCreated(entity),
                    SpawnTemplate::Monster { .. } | SpawnTemplate::WorldItem(_) => {
                        CommandOutcome::Applied
                    }
                })
            }

            DebugCommand::Damage {
                entity,
                mut damage,
                action,
                resolution,
            } => {
                systems::health::damage(
                    engine_state,
                    entity,
                    &mut damage,
                    action.as_ref(),
                    resolution.as_ref(),
                );
                Ok(CommandOutcome::Applied)
            }

            DebugCommand::Heal { entity, amount } => {
                systems::health::heal(&mut engine_state.world, entity, amount);
                Ok(CommandOutcome::Applied)
            }

            DebugCommand::RechargeResources { entity, rule } => {
                systems::resources::recharge(&mut engine_state.world, entity, &rule);
                Ok(CommandOutcome::Applied)
            }

            DebugCommand::D20Check { entity, dc } => {
                let event = systems::d20::check(engine_state, entity, &dc);
                engine_state.process_event(event);
                Ok(CommandOutcome::Applied)
            }

            DebugCommand::GiveItem { entity, item } => {
                systems::inventory::add_item(&mut engine_state.world, entity, item);
                Ok(CommandOutcome::Applied)
            }

            DebugCommand::TimeStep { entity, time_step } => {
                systems::time::advance_time(engine_state, entity, time_step);
                Ok(CommandOutcome::Applied)
            }

            DebugCommand::Rest {
                entities,
                rest_kind,
            } => {
                systems::time::start_rest(engine_state, entities.clone(), &rest_kind).unwrap();
                // For debugging, immediately finish the rest
                systems::time::finish_rest(engine_state, entities).unwrap();
                Ok(CommandOutcome::Applied)
            }

            DebugCommand::SetPosition { entity, pose } => {
                engine_state.world.insert_one(entity, pose).ok();
                Ok(CommandOutcome::Applied)
            }

            DebugCommand::AddExperience { entity, amount } => {
                if let Ok(character_levels) = engine_state
                    .world
                    .query_one_mut::<&mut CharacterLevels>(entity)
                {
                    character_levels.add_experience(amount);
                }

                Ok(CommandOutcome::Applied)
            }

            DebugCommand::StartEncounter { entities, id } => {
                systems::combat::start_encounter_with_id(engine_state, entities, id);
                Ok(CommandOutcome::Applied)
            }

            DebugCommand::EndEncounter { id } => {
                systems::combat::end_encounter(engine_state, &id);
                Ok(CommandOutcome::Applied)
            }

            DebugCommand::Update { delta_time } => {
                engine_state.update(delta_time);
                Ok(CommandOutcome::Applied)
            }

            DebugCommand::RebuildNavmesh { config } => {
                Arc::make_mut(&mut engine_state.geometry).rebuild_navmesh(&config);
                Ok(CommandOutcome::Applied)
            }

            DebugCommand::UpdateSearchParameters {
                search_delta,
                search_steps,
            } => {
                let polyanya_mesh = &mut Arc::make_mut(&mut engine_state.geometry).polyanya_mesh;
                polyanya_mesh.search_delta = search_delta;
                polyanya_mesh.search_steps = search_steps;
                Ok(CommandOutcome::Applied)
            }
        }
    }
}

#[derive(Debug)]
pub enum DebugCommandError {
    SpawnFailed(SpawnError),
    EntityNotFound(Entity),
}
