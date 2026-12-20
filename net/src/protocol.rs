use nat20_core::{
    engine::command::{Command, PlayerId},
    registry::registry::REGISTRIES,
    replication::{Changes, Snapshot},
};
use serde::{Deserialize, Serialize};
use uuid::Uuid;

use crate::{connection::Connection, debug_info::DebugSection};

/// Increase this whenever the messages change shape. `Hello` and `Refused` should
/// keep theirs, or an outdated client can't be told that it's outdated.
pub const PROTOCOL_VERSION: u32 = 6;

pub type ClientConnection = Connection<ClientMessage, ServerMessage>;
pub type ServerConnection = Connection<ServerMessage, ClientMessage>;

/// Chosen by the client, so it can tell which of its commands got rejected
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct CommandId(pub u64);

/// Proves that someone is the player they say they are, so the server should never
/// send it to anyone else. Players keep theirs, so they're the same player every time.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct PlayerKey(pub Uuid);

impl PlayerKey {
    /// Changing this makes everyone a different player
    const NAMESPACE: Uuid = Uuid::from_u128(0x6f1c_1c0e_5b0b_4c38_9d55_0a3c_5a1c_7e20);

    pub fn generate() -> Self {
        Self(Uuid::new_v4())
    }

    /// Everyone gets to see the id, so it can't be turned back into the key
    pub fn player_id(&self) -> PlayerId {
        PlayerId(Uuid::new_v5(&Self::NAMESPACE, self.0.as_bytes()))
    }
}

#[derive(Debug, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ClientMessage {
    /// Has to be the first message, and is only sent once
    Hello {
        protocol_version: u32,
        /// Clients run scripts for their previews, so they need the same content
        /// as the server
        content_hash: u64,
        name: String,
        player_key: PlayerKey,
    },
    /// Doesn't say which player it's from, the server knows that from the connection
    Command { id: CommandId, command: Command },
    /// Only for the host. Commands are still handled while the game is paused.
    // Not a `Command`, since it's the server that keeps time and not the engine
    SetPaused(bool),
    /// Only for the host. Whether to send `DebugInfo`.
    SetDebugging(bool),
}

impl ClientMessage {
    pub fn hello(name: impl Into<String>, player_key: PlayerKey) -> Self {
        Self::Hello {
            protocol_version: PROTOCOL_VERSION,
            content_hash: REGISTRIES.content_hash,
            name: name.into(),
            player_key,
        }
    }
}

#[derive(Debug, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ServerMessage {
    Welcome {
        player: PlayerId,
    },
    /// The answer to a `Hello` that can't be accepted, e.g. a version mismatch
    Refused {
        reason: String,
    },
    /// The whole world, to start a replica from. Always sent before the first `Tick`,
    /// and again whenever the server switches to a different world.
    World(Snapshot),
    /// What changed since the previous `World` or `Tick`. Skipped if nothing did.
    Tick {
        tick: u64,
        changes: Changes,
    },
    /// Replaces the previous one
    DebugInfo(Vec<DebugSection>),
    /// There's no counterpart for accepted commands, their effects just show up in
    /// a `Tick`
    CommandRejected {
        id: CommandId,
        reason: String,
    },
    /// Also sent to a new player for everyone who was already there
    PlayerJoined {
        player: PlayerId,
        name: String,
    },
    PlayerLeft {
        player: PlayerId,
    },
}

/// For the players of the same name in `nat20_core::test_utils::players`
#[cfg(test)]
pub(crate) mod test_keys {
    use super::*;

    pub const HOST_KEY: PlayerKey = PlayerKey(Uuid::from_u128(1));
    pub const GUEST_KEY: PlayerKey = PlayerKey(Uuid::from_u128(2));
}

#[cfg(test)]
mod tests {
    use std::{
        collections::{HashMap, HashSet},
        fmt::Debug,
    };

    use nat20_core::{
        components::{
            activity::Activity,
            id::{ItemId, MonsterId, Name, SpeciesId},
            items::{equipment::slots::EquipmentSlot, inventory::InventoryItemIdentifier},
            level_up::ChoiceItem,
            resource::RechargeRule,
            skill::Skill,
            time::{TimeStep, TurnBoundary},
        },
        engine::{
            action_prompt::{ActionDecision, ActionDecisionKind, ActionPrompt, ActionPromptKind},
            command::{
                ActionCommand, CharacterCommand, DebugCommand, HostCommand, InventoryCommand,
            },
            entity_census::EntityCensus,
            event::{EncounterEvent, Event, EventKind, EventLog, EventScope},
            prompt::PromptManager,
        },
        entities::{
            common::SpawnTemplate,
            creature::{CharacterTemplate, MonsterTemplate},
        },
        persistence::{
            engine::{SaveFile, SaveFileSource},
            registry::LoadPolicy,
        },
        replication::Replicator,
        systems::{
            geometry::Pose, inventory::ItemLocation, level_up::LevelUpDecision, time::RestKind,
        },
        test_utils::{players::GUEST, scenario::Scenario},
    };
    use serde::de::DeserializeOwned;

    use crate::debug_info::DebugEntry;

    use super::*;

    /// `Command` has no `PartialEq`, but its `Debug` output shows every field
    fn assert_round_trips<T: Serialize + DeserializeOwned + Debug>(message: T) {
        let json = serde_json::to_string(&message).unwrap();
        let received: T =
            serde_json::from_str(&json).unwrap_or_else(|error| panic!("{error} in {json}"));
        assert_eq!(format!("{received:?}"), format!("{message:?}"));
    }

    fn command(command: Command) -> ClientMessage {
        ClientMessage::Command {
            id: CommandId(1),
            command,
        }
    }

    #[test]
    fn hello_round_trips() {
        assert_round_trips(ClientMessage::Hello {
            protocol_version: PROTOCOL_VERSION,
            content_hash: u64::MAX,
            name: "Player".to_string(),
            player_key: PlayerKey::generate(),
        });
    }

    #[test]
    fn host_settings_round_trip() {
        assert_round_trips(ClientMessage::SetPaused(true));
        assert_round_trips(ClientMessage::SetDebugging(true));
    }

    #[test]
    fn commands_round_trip() {
        let entity = hecs::Entity::DANGLING;
        let item = ItemId::new("nat20_core", "item.dagger");
        let commands = [
            Command::Action(ActionCommand::Activity(Activity::MoveAndAct {
                goal: [0.1, 0.2, -0.3].into(),
                action: ActionDecision {
                    response_to: Uuid::new_v4(),
                    kind: ActionDecisionKind::Reaction {
                        event: Uuid::new_v4(),
                        reactor: entity,
                        choice: None,
                    },
                },
            })),
            Command::Action(ActionCommand::EndTurn { entity }),
            Command::Inventory(InventoryCommand::Drop {
                entity,
                item: ItemLocation::Inventory(InventoryItemIdentifier::Index(3)),
                expected: item.clone(),
            }),
            Command::Inventory(InventoryCommand::Unequip {
                entity,
                slot: EquipmentSlot::MeleeMainHand,
                expected: item,
            }),
            Command::Character(CharacterCommand::Create {
                template: CharacterTemplate {
                    name: Name::new("Hero"),
                    levels: 1,
                    level_up_decisions: vec![
                        LevelUpDecision::Choice {
                            id: "choice.species".to_string(),
                            selected: vec![ChoiceItem::Species(SpeciesId::new(
                                "nat20_core",
                                "species.human",
                            ))],
                        },
                        LevelUpDecision::SkillProficiency(HashSet::from([Skill::Stealth])),
                    ],
                },
            }),
            Command::Character(CharacterCommand::TransferControl {
                entity,
                player: GUEST,
            }),
            Command::Host(HostCommand::Load {
                source: SaveFileSource::Path("save_file.json".into()),
                policy: LoadPolicy::Strict,
            }),
            Command::Debug(DebugCommand::Spawn {
                template: SpawnTemplate::Monster {
                    template: MonsterTemplate {
                        monster_id: MonsterId::new("nat20_core", "monster.goblin_warrior"),
                    },
                    pose: Pose::translation(1.5, 0.0, -2.5),
                },
            }),
            Command::Debug(DebugCommand::TimeStep {
                entity,
                time_step: TimeStep::TurnBoundary {
                    entity,
                    boundary: TurnBoundary::End,
                },
            }),
            Command::Debug(DebugCommand::RechargeResources {
                entity,
                rule: RechargeRule::Rest(RestKind::Short),
            }),
        ];
        for c in commands {
            assert_round_trips(command(c));
        }
    }

    #[test]
    fn server_messages_round_trip() {
        let player = GUEST;
        let event = Event::new(EventKind::Encounter(EncounterEvent::NewRound(
            Uuid::new_v4(),
            2,
        )));
        let mut prompts = PromptManager::default();
        prompts.scope_mut(EventScope::Global).queue_prompt(
            ActionPrompt::new(ActionPromptKind::Reactions {
                event: event.clone(),
                options: HashMap::from([(hecs::Entity::DANGLING, vec![])]),
            }),
            false,
        );
        let (_, snapshot) =
            Replicator::default().changes_and_snapshot(&Scenario::new().engine_state);
        let messages = [
            ServerMessage::Welcome { player },
            ServerMessage::Refused {
                reason: "Game is full".to_string(),
            },
            ServerMessage::World(snapshot),
            ServerMessage::Tick {
                tick: 42,
                changes: Changes {
                    prompts: Some(prompts),
                    events: vec![event],
                    ..Changes::default()
                },
            },
            ServerMessage::DebugInfo(vec![DebugSection {
                title: "Action Executions".to_string(),
                entries: vec![DebugEntry {
                    label: "Hero".to_string(),
                    text: "Nothing\nspecial".to_string(),
                }],
            }]),
            ServerMessage::CommandRejected {
                id: CommandId(7),
                reason: "Not your turn".to_string(),
            },
            ServerMessage::PlayerJoined {
                player,
                name: "Player".to_string(),
            },
            ServerMessage::PlayerLeft { player },
        ];
        for message in messages {
            assert_round_trips(message);
        }
    }

    /// Its registry references aren't serialized, so the receiver would load it
    /// without validating them
    #[test]
    fn save_file_struct_cannot_be_sent() {
        let message = command(Command::Host(HostCommand::Load {
            source: SaveFileSource::Struct(SaveFile {
                world: hecs::World::new(),
                prompts: PromptManager::default(),
                encounters: HashMap::new(),
                event_log: EventLog::new(),
                entity_directory: EntityCensus::default(),
                geometry: String::new(),
                path: Default::default(),
                references: Default::default(),
            }),
            policy: LoadPolicy::Strict,
        }));
        assert!(serde_json::to_string(&message).is_err());
    }
}
