use std::{
    ops::ControlFlow,
    sync::mpsc::TryRecvError,
    thread,
    time::{Duration, Instant},
};

use nat20_core::{
    engine::{
        command::{Command, CommandError, CommandOutcome, HostCommand, Permission, PlayerId},
        engine_state::EngineState,
    },
    systems,
};
use tracing::info;

use crate::protocol::{ClientMessage, CommandId, ServerConnection, ServerMessage};

const TICK_RATE: u32 = 60; // ticks per second
const TICK_DURATION: Duration = Duration::from_nanos(1_000_000_000 / TICK_RATE as u64);

/// The first player to join, i.e. the one whose machine the server is running on
const HOST: PlayerId = PlayerId(0);

pub struct Server {
    engine_state: EngineState,
    players: Vec<Player>,
    next_player_id: PlayerId,
}

impl Server {
    pub fn new(engine_state: EngineState, host: ServerConnection) -> Self {
        let mut server = Self {
            engine_state,
            players: Vec::new(),
            next_player_id: HOST,
        };

        server.join(host);

        server
    }

    /// Runs until the host leaves
    pub fn run(&mut self) {
        loop {
            let start_time = Instant::now();
            if self.tick().is_break() {
                return;
            }
            thread::sleep(TICK_DURATION.saturating_sub(start_time.elapsed()));
        }
    }

    fn tick(&mut self) -> ControlFlow<()> {
        let (messages, left) = self.receive();

        for (player, message) in messages {
            match message {
                ClientMessage::Hello {
                    protocol_version,
                    content_hash,
                    name,
                    rejoin_token,
                } => todo!(),

                ClientMessage::Command { id, command } => self.handle_command(player, id, command),
            }
        }

        if left.contains(&HOST) {
            info!("The host left, stopping the server");
            return ControlFlow::Break(());
        }
        for player in left {
            self.leave(player);
        }

        self.engine_state.update(TICK_DURATION.as_secs_f32());

        ControlFlow::Continue(())
    }

    /// Everything that arrived since the last tick, and the players who left
    fn receive(&self) -> (Vec<(PlayerId, ClientMessage)>, Vec<PlayerId>) {
        let mut messages = Vec::new();
        let mut left = Vec::new();

        for player in &self.players {
            loop {
                match player.client.try_recv() {
                    Ok(message) => messages.push((player.id, message)),

                    Err(TryRecvError::Empty) => break,

                    Err(TryRecvError::Disconnected) => {
                        left.push(player.id);
                        break;
                    }
                }
            }
        }

        (messages, left)
    }

    pub fn join(&mut self, client: ServerConnection) {
        let player = Player {
            client,
            id: self.next_player_id,
        };

        self.next_player_id = self.next_player_id.next();
        self.players.push(player);
    }

    /// Their creatures still belong to them, in case they come back
    // TODO: Until then no one can end their turn, so an encounter gets stuck on it
    fn leave(&mut self, id: PlayerId) {
        info!("{id:?} left");
        self.players.retain(|player| player.id != id);
        for player in &self.players {
            // Only fails if they left as well, which the next `receive` picks up
            let _ = player.client.send(ServerMessage::PlayerLeft { player: id });
        }
    }

    fn handle_command(&mut self, player: PlayerId, id: CommandId, command: Command) {
        let result = if self.is_permitted(player, &command) {
            self.apply_for(player, command)
                .map_err(|error| format!("{error:?}"))
        } else {
            Err("Not permitted".to_string())
        };

        if let Err(reason) = result {
            self.send(player, ServerMessage::CommandRejected { id, reason });
        }
    }

    /// Has to be checked for every command, since who controls a creature can change
    /// at any time
    fn is_permitted(&self, player: PlayerId, command: &Command) -> bool {
        command
            .permissions()
            .iter()
            .all(|permission| match permission {
                Permission::Host => player == HOST,

                Permission::Control(entity) => {
                    systems::control::controller(&self.engine_state.world, *entity) == Some(player)
                }
            })
    }

    fn apply_for(&mut self, player: PlayerId, command: Command) -> Result<(), CommandError> {
        match command.apply(&mut self.engine_state)? {
            CommandOutcome::Applied => {}

            // The follow-up commands are the server's own, so they need no permission
            CommandOutcome::CharacterCreated(entity) => {
                Command::Host(HostCommand::AssignControl {
                    entity,
                    player: Some(player),
                })
                .apply(&mut self.engine_state)?;
            }
        }
        Ok(())
    }

    fn send(&self, id: PlayerId, message: ServerMessage) {
        if let Some(player) = self.players.iter().find(|player| player.id == id) {
            // Only fails if the player left, which the next `receive` picks up
            let _ = player.client.send(message);
        }
    }
}

struct Player {
    client: ServerConnection,
    id: PlayerId,
}

#[cfg(test)]
mod tests {
    use std::iter;

    use nat20_core::{
        components::{ai::ControlledBy, id::Name},
        engine::command::{ActionCommand, CharacterCommand, DebugCommand},
        entities::creature::CharacterTemplate,
        test_utils::{fixtures::creatures::heroes, scenario::Scenario},
    };

    use crate::{connection::Connection, protocol::ClientConnection};

    use super::*;

    const GUEST: PlayerId = PlayerId(1);

    /// A server that the host and one guest have joined, in that order
    fn server_with_guest(
        engine_state: EngineState,
    ) -> (Server, ClientConnection, ClientConnection) {
        let (host, host_end) = Connection::in_memory_pair();
        let (guest, guest_end) = Connection::in_memory_pair();
        let mut server = Server::new(engine_state, host_end);
        server.join(guest_end);
        (server, host, guest)
    }

    fn rejected_commands(client: &ClientConnection) -> Vec<CommandId> {
        iter::from_fn(|| client.try_recv().ok())
            .filter_map(|message| match message {
                ServerMessage::CommandRejected { id, .. } => Some(id),
                _ => None,
            })
            .collect()
    }

    #[test]
    fn only_the_current_controller_is_permitted() {
        let mut scenario = Scenario::new();
        scenario.spawn_hero("hero", "hero.fighter").spawn();
        let entity = scenario.entity("hero");
        let (mut server, _host, _guest) = server_with_guest(scenario.engine_state);
        let end_turn = Command::Action(ActionCommand::EndTurn { entity });

        // Being the host doesn't count as controlling anything
        for controller in [None, Some(GUEST), Some(HOST), None] {
            Command::Host(HostCommand::AssignControl {
                entity,
                player: controller,
            })
            .apply(&mut server.engine_state)
            .unwrap();
            for player in [HOST, GUEST] {
                assert_eq!(
                    server.is_permitted(player, &end_turn),
                    controller == Some(player),
                    "{player:?} while controlled by {controller:?}"
                );
            }
        }
    }

    #[test]
    fn host_commands_are_only_for_the_host() {
        let (server, _host, _guest) = server_with_guest(Scenario::new().engine_state);
        let update = Command::Debug(DebugCommand::Update { delta_time: 0.0 });
        assert!(server.is_permitted(HOST, &update));
        assert!(!server.is_permitted(GUEST, &update));
    }

    #[test]
    fn anyone_can_create_a_character() {
        let (server, _host, _guest) = server_with_guest(Scenario::new().engine_state);
        let create = Command::Character(CharacterCommand::Create {
            template: CharacterTemplate {
                name: Name::new("Hero"),
                levels: 1,
                level_up_decisions: vec![],
            },
        });
        assert!(server.is_permitted(GUEST, &create));
    }

    #[test]
    fn created_character_belongs_to_its_creator() {
        let mut scenario = Scenario::new();
        scenario.spawn_hero("other", "hero.wizard").spawn();
        let (mut server, host, guest) = server_with_guest(scenario.engine_state);

        guest
            .send(ClientMessage::Command {
                id: CommandId(1),
                command: Command::Character(CharacterCommand::Create {
                    template: heroes::fighter(1),
                }),
            })
            .unwrap();
        assert!(server.tick().is_continue());

        assert_eq!(rejected_commands(&host), vec![]);
        assert_eq!(rejected_commands(&guest), vec![]);
        let controlled: Vec<_> = server
            .engine_state
            .world
            .query::<(&Name, &ControlledBy)>()
            .iter()
            .map(|(_, (name, controlled_by))| (name.clone(), controlled_by.0))
            .collect();
        assert_eq!(controlled, vec![(heroes::fighter(1).name, GUEST)]);
    }

    /// Both send the same command, so only the connection it arrives on can tell the
    /// server who is allowed to
    #[test]
    fn rejected_command_is_not_applied() {
        let mut scenario = Scenario::new();
        scenario.spawn_hero("hero", "hero.fighter").spawn();
        let entity = scenario.entity("hero");
        let (mut server, host, guest) = server_with_guest(scenario.engine_state);
        let assign_to_guest = |id| ClientMessage::Command {
            id: CommandId(id),
            command: Command::Host(HostCommand::AssignControl {
                entity,
                player: Some(GUEST),
            }),
        };

        guest.send(assign_to_guest(7)).unwrap();
        assert!(server.tick().is_continue());
        assert_eq!(
            systems::control::controller(&server.engine_state.world, entity),
            None
        );
        assert_eq!(rejected_commands(&guest), vec![CommandId(7)]);
        assert_eq!(rejected_commands(&host), vec![]);

        host.send(assign_to_guest(8)).unwrap();
        assert!(server.tick().is_continue());
        assert_eq!(
            systems::control::controller(&server.engine_state.world, entity),
            Some(GUEST)
        );
        assert_eq!(rejected_commands(&guest), vec![]);
        assert_eq!(rejected_commands(&host), vec![]);
    }

    #[test]
    fn guest_leaving_does_not_stop_the_server() {
        let (mut server, host, guest) = server_with_guest(Scenario::new().engine_state);

        // Sent right before leaving, so it should still be handled
        guest
            .send(ClientMessage::Command {
                id: CommandId(1),
                command: Command::Character(CharacterCommand::Create {
                    template: heroes::fighter(1),
                }),
            })
            .unwrap();
        drop(guest);
        assert!(server.tick().is_continue());

        let remaining: Vec<_> = server.players.iter().map(|player| player.id).collect();
        assert_eq!(remaining, vec![HOST]);
        assert!(matches!(
            host.try_recv(),
            Ok(ServerMessage::PlayerLeft { player: GUEST })
        ));
        let owners: Vec<_> = server
            .engine_state
            .world
            .query::<&ControlledBy>()
            .iter()
            .map(|(_, controlled_by)| controlled_by.0)
            .collect();
        assert_eq!(owners, vec![GUEST]);

        // It's only announced once
        assert!(server.tick().is_continue());
        assert!(matches!(host.try_recv(), Err(TryRecvError::Empty)));
    }

    #[test]
    fn ids_of_players_who_left_are_not_reused() {
        let (mut server, _host, guest) = server_with_guest(Scenario::new().engine_state);
        drop(guest);
        assert!(server.tick().is_continue());

        let (_newcomer, newcomer_end) = Connection::in_memory_pair();
        server.join(newcomer_end);
        assert_eq!(server.players.last().unwrap().id, PlayerId(2));
    }

    #[test]
    fn host_leaving_stops_the_server_and_disconnects_guests() {
        let (mut server, host, guest) = server_with_guest(Scenario::new().engine_state);
        drop(host);
        server.run();
        drop(server);
        assert!(matches!(guest.try_recv(), Err(TryRecvError::Disconnected)));
    }
}
