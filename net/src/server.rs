use std::{
    io::{self, ErrorKind},
    mem,
    net::{TcpListener, TcpStream},
    ops::ControlFlow,
    sync::mpsc::TryRecvError,
    thread,
    time::{Duration, Instant},
};

use nat20_core::{
    engine::{
        command::{Command, CommandError, CommandOutcome, HostCommand, Permission, PlayerId},
        engine_state::EngineState,
        session::Session,
    },
    registry::registry::REGISTRIES,
    replication::Replicator,
    systems,
};
use tracing::{info, warn};

use crate::{
    connection::Connection,
    debug_info::{DebugSection, debug_info},
    protocol::{
        ClientMessage, CommandId, PROTOCOL_VERSION, PlayerKey, ServerConnection, ServerMessage,
    },
};

const TICK_RATE: u32 = 60; // ticks per second
const TICK_DURATION: Duration = Duration::from_nanos(1_000_000_000 / TICK_RATE as u64);

/// In ticks. Looking for changes takes pretty long, so we don't do it every tick.
pub(crate) const REPLICATION_INTERVAL: u64 = 3;

/// How often clients hear about changes
pub(crate) const UPDATE_PERIOD: Duration =
    Duration::from_nanos(TICK_DURATION.as_nanos() as u64 * REPLICATION_INTERVAL);

pub struct Server {
    engine_state: EngineState,
    replicator: Replicator,
    tick: u64,
    paused: bool,
    /// Whether the host wants to see `DebugInfo`
    debugging: bool,
    sent_debug_info: Option<Vec<DebugSection>>,
    /// None in singleplayer
    listener: Option<TcpListener>,
    /// Connected, but we don't know who they are until they say `Hello`
    newcomers: Vec<Newcomer>,
    players: Vec<Player>,
    /// `None` until they've said `Hello`
    host: Option<PlayerId>,
}

impl Server {
    pub fn new(engine_state: EngineState, host: ServerConnection) -> Self {
        Self {
            engine_state,
            replicator: Replicator::default(),
            tick: 0,
            paused: false,
            debugging: false,
            sent_debug_info: None,
            listener: None,
            newcomers: vec![Newcomer {
                client: host,
                is_host: true,
            }],
            players: Vec::new(),
            host: None,
        }
    }

    /// Lets others join over the network for as long as the server runs
    pub fn listen(&mut self, listener: TcpListener) -> io::Result<()> {
        // `accept` would otherwise block the game until someone joins
        listener.set_nonblocking(true)?;
        self.listener = Some(listener);
        Ok(())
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

    pub(crate) fn tick(&mut self) -> ControlFlow<()> {
        self.accept_connections();
        self.greet_newcomers();

        if !self.has_host() {
            info!("The host never joined, stopping the server");
            return ControlFlow::Break(());
        }

        let (messages, left) = self.receive();

        for (player, message) in messages {
            match message {
                ClientMessage::Hello { .. } => warn!("{player:?} said hello again, ignoring it"),

                ClientMessage::Command { id, command } => self.handle_command(player, id, command),

                ClientMessage::SetPaused(paused) if self.is_host(player) => self.paused = paused,

                ClientMessage::SetDebugging(debugging) if self.is_host(player) => {
                    self.debugging = debugging;
                    self.sent_debug_info = None;
                }

                ClientMessage::SetPaused(_) | ClientMessage::SetDebugging(_) => {
                    warn!("Ignoring {message:?} from {player:?}, it's only for the host")
                }
            }
        }

        if left.iter().any(|player| self.is_host(*player)) {
            info!("The host left, stopping the server");
            return ControlFlow::Break(());
        }
        for player in left {
            self.leave(player);
        }

        if !self.paused {
            self.engine_state.update(TICK_DURATION.as_secs_f32());
        }
        self.tick += 1;
        self.replicate();
        self.send_debug_info();

        ControlFlow::Continue(())
    }

    /// Keeps everyone's replica up to date
    fn replicate(&mut self) {
        let changes = if self.players.iter().any(|player| !player.has_world) {
            // The others need their changes now too, even if it's a bit early
            let (changes, snapshot) = self.replicator.changes_and_snapshot(&self.engine_state);
            for player in &mut self.players {
                if !player.has_world {
                    player.send(ServerMessage::World(snapshot.clone()));
                }
            }
            changes
        } else if self.tick.is_multiple_of(REPLICATION_INTERVAL) {
            self.replicator.changes(&self.engine_state)
        } else {
            return;
        };

        for player in &mut self.players {
            if player.has_world && !changes.is_empty() {
                player.send(ServerMessage::Tick {
                    tick: self.tick,
                    changes: changes.clone(),
                });
            }
            player.has_world = true;
        }
    }

    /// At the same time as the changes, so the two belong together
    fn send_debug_info(&mut self) {
        if !self.debugging || !self.tick.is_multiple_of(REPLICATION_INTERVAL) {
            return;
        }
        let Some(host) = self.host else {
            return;
        };
        let debug_info = debug_info(&self.engine_state);
        if self.sent_debug_info.as_ref() != Some(&debug_info) {
            self.send(host, ServerMessage::DebugInfo(debug_info.clone()));
            self.sent_debug_info = Some(debug_info);
        }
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

    fn accept_connections(&mut self) {
        while let Some(listener) = &self.listener {
            match listener.accept() {
                Ok((stream, address)) => match connect(stream) {
                    Ok(client) => {
                        info!("New connection from {address}");
                        self.join(client);
                    }
                    Err(error) => warn!("Failed to connect to {address}: {error}"),
                },
                Err(error) => match error.kind() {
                    ErrorKind::WouldBlock => return,
                    // This one gave up before we got to it, but there may be others
                    ErrorKind::ConnectionReset
                    | ErrorKind::ConnectionAborted
                    | ErrorKind::Interrupted => {}
                    _ => {
                        warn!("Failed to accept a connection: {error}");
                        return;
                    }
                },
            }
        }
    }

    /// They only become a player once they've said `Hello`
    pub fn join(&mut self, client: ServerConnection) {
        self.newcomers.push(Newcomer {
            client,
            is_host: false,
        });
    }

    fn has_host(&self) -> bool {
        self.host.is_some() || self.newcomers.iter().any(|newcomer| newcomer.is_host)
    }

    fn is_host(&self, player: PlayerId) -> bool {
        self.host == Some(player)
    }

    /// Only reads the `Hello`: anything sent after it is for `receive`, once they're
    /// a player
    fn greet_newcomers(&mut self) {
        for newcomer in mem::take(&mut self.newcomers) {
            match newcomer.client.try_recv() {
                Ok(ClientMessage::Hello {
                    protocol_version,
                    content_hash,
                    name,
                    player_key,
                }) => match check_compatibility(protocol_version, content_hash) {
                    Ok(()) => self.welcome(newcomer, name, player_key),
                    Err(reason) => newcomer.refuse(reason),
                },

                Ok(
                    ClientMessage::Command { .. }
                    | ClientMessage::SetPaused(_)
                    | ClientMessage::SetDebugging(_),
                ) => newcomer.refuse("Expected a Hello first".to_string()),

                Err(TryRecvError::Empty) => self.newcomers.push(newcomer),

                Err(TryRecvError::Disconnected) => {}
            }
        }
    }

    fn welcome(&mut self, newcomer: Newcomer, name: String, player_key: PlayerKey) {
        let id = player_key.player_id();
        if newcomer.is_host {
            self.host = Some(id);
        } else if self.is_host(id) {
            // Replacing their connection, as below, would stop the server
            newcomer.refuse(
                "You're already playing as the host. Use a different profile to join your own game"
                    .to_string(),
            );
            return;
        }

        // We may not have noticed yet that their old connection is gone
        if self.players.iter().any(|player| player.id == id) {
            self.leave(id);
        }

        info!("{id:?} ({name}) joined");
        let player = Player {
            client: newcomer.client,
            id,
            name,
            has_world: false,
        };
        player.send(ServerMessage::Welcome { player: id });
        for other in &self.players {
            other.send(player.joined_message());
            player.send(other.joined_message());
        }
        self.players.push(player);
        self.update_session();
    }

    /// The engine needs to know too, since it's about who controls what
    fn update_session(&mut self) {
        self.engine_state.session = Session {
            host: self.host,
            players: self.players.iter().map(|player| player.id).collect(),
        };
    }

    /// Their creatures still belong to them, in case they come back. Until then the
    /// host controls them.
    fn leave(&mut self, id: PlayerId) {
        info!("{id:?} left");
        self.players.retain(|player| player.id != id);
        self.update_session();
        for player in &self.players {
            player.send(ServerMessage::PlayerLeft { player: id });
        }
    }

    fn handle_command(&mut self, player: PlayerId, id: CommandId, command: Command) {
        let result = if self.is_permitted(player, &command) {
            self.apply_for(player, command)
                .map_err(|error| format!("{error:?}"))
        } else {
            Err(denial_reason(&command).to_string())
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
                Permission::Host => self.is_host(player),

                Permission::Control(entity) => {
                    systems::control::controller(&self.engine_state, *entity) == Some(player)
                }
            })
    }

    fn apply_for(&mut self, player: PlayerId, command: Command) -> Result<(), CommandError> {
        match command.apply(&mut self.engine_state)? {
            CommandOutcome::Applied => {}

            // The follow-up commands are the server's own, so they need no permission
            CommandOutcome::CharacterCreated(entity) => {
                Command::Host(HostCommand::AssignOwner {
                    entity,
                    player: Some(player),
                })
                .apply(&mut self.engine_state)?;
            }

            CommandOutcome::LoadedWorld => {
                self.replicator = Replicator::default();
                self.update_session();
                for player in &mut self.players {
                    player.has_world = false;
                }
            }
        }
        Ok(())
    }

    fn send(&self, id: PlayerId, message: ServerMessage) {
        if let Some(player) = self.players.iter().find(|player| player.id == id) {
            player.send(message);
        }
    }
}

#[cfg(test)]
impl Server {
    pub(crate) fn engine_state(&self) -> &EngineState {
        &self.engine_state
    }
}

/// For the player, who may not know that a button isn't meant for them
// TODO: Message based on the specific permission that was violated
fn denial_reason(command: &Command) -> &'static str {
    if command.permissions().contains(&Permission::Host) {
        "Only the host can do that"
    } else {
        "You don't control that creature"
    }
}

fn connect(stream: TcpStream) -> io::Result<ServerConnection> {
    // Inherited from the listener on some platforms, e.g. Windows
    stream.set_nonblocking(false)?;
    Connection::tcp(stream)
}

/// The content has to match since clients run scripts for their previews
fn check_compatibility(protocol_version: u32, content_hash: u64) -> Result<(), String> {
    if protocol_version != PROTOCOL_VERSION {
        return Err(format!(
            "The server uses protocol version {PROTOCOL_VERSION}, but yours is {protocol_version}"
        ));
    }
    if content_hash != REGISTRIES.content_hash {
        return Err("Your game content is different from the server's".to_string());
    }
    Ok(())
}

struct Newcomer {
    client: ServerConnection,
    is_host: bool,
}

impl Newcomer {
    /// Dropping the connection afterwards still delivers the reason
    fn refuse(self, reason: String) {
        info!("Refused a connection: {reason}");
        let _ = self.client.send(ServerMessage::Refused { reason });
    }
}

struct Player {
    client: ServerConnection,
    id: PlayerId,
    name: String,
    /// Whether they have a replica that can be updated, or still need a `World`
    has_world: bool,
}

impl Player {
    fn send(&self, message: ServerMessage) {
        // Only fails if the player left, which the next `receive` picks up
        let _ = self.client.send(message);
    }

    fn joined_message(&self) -> ServerMessage {
        ServerMessage::PlayerJoined {
            player: self.id,
            name: self.name.clone(),
        }
    }
}

#[cfg(test)]
mod tests {
    use std::iter;

    use nat20_core::{
        components::{
            id::{MonsterId, Name},
            ownership::OwnedBy,
        },
        engine::command::{ActionCommand, CharacterCommand, DebugCommand},
        entities::{
            common::SpawnTemplate,
            creature::{CharacterTemplate, MonsterTemplate},
        },
        persistence::{
            engine::{SaveFileTarget, load_engine_state, save_engine_state},
            registry::LoadPolicy,
        },
        systems::{entities::EntityKind, geometry::Pose},
        test_utils::{
            fixtures::creatures::heroes,
            players::{GUEST, HOST},
            scenario::Scenario,
        },
    };

    use crate::protocol::{
        ClientConnection,
        test_keys::{GUEST_KEY, HOST_KEY},
    };

    use super::*;

    /// A server that the host and one guest have joined
    fn server_with_guest(
        engine_state: EngineState,
    ) -> (Server, ClientConnection, ClientConnection) {
        let (host, host_end) = Connection::in_memory_pair();
        let mut server = Server::new(engine_state, host_end);
        host.send(ClientMessage::hello("Host", HOST_KEY)).unwrap();
        let guest = connect(&mut server, ClientMessage::hello("Guest", GUEST_KEY));
        assert_eq!(welcome(&host), HOST);
        assert_eq!(welcome(&guest), GUEST);
        received(&host);
        received(&guest);
        (server, host, guest)
    }

    fn connect(server: &mut Server, first_message: ClientMessage) -> ClientConnection {
        let (client, client_end) = Connection::in_memory_pair();
        client.send(first_message).unwrap();
        server.join(client_end);
        assert!(server.tick().is_continue());
        client
    }

    fn received(client: &ClientConnection) -> Vec<ServerMessage> {
        iter::from_fn(|| client.try_recv().ok()).collect()
    }

    /// The `Welcome` has to be the first message
    fn welcome(client: &ClientConnection) -> PlayerId {
        match client.try_recv() {
            Ok(ServerMessage::Welcome { player }) => player,
            other => panic!("Expected a Welcome, got {other:?}"),
        }
    }

    fn joined(client: &ClientConnection) -> Vec<(PlayerId, String)> {
        received(client)
            .into_iter()
            .filter_map(|message| match message {
                ServerMessage::PlayerJoined { player, name } => Some((player, name)),
                _ => None,
            })
            .collect()
    }

    fn rejected_commands(client: &ClientConnection) -> Vec<CommandId> {
        received(client)
            .into_iter()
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
        for owner in [None, Some(GUEST), Some(HOST), None] {
            Command::Host(HostCommand::AssignOwner {
                entity,
                player: owner,
            })
            .apply(&mut server.engine_state)
            .unwrap();
            for player in [HOST, GUEST] {
                assert_eq!(
                    server.is_permitted(player, &end_turn),
                    owner == Some(player),
                    "{player:?} while it belongs to {owner:?}"
                );
            }
        }
    }

    #[test]
    fn control_can_only_be_transferred_by_whoever_has_it() {
        let mut scenario = Scenario::new();
        scenario.spawn_hero("hero", "hero.fighter").spawn();
        let entity = scenario.entity("hero");
        let (mut server, host, guest) = server_with_guest(scenario.engine_state);
        let mut transfer = |client: &ClientConnection, player| {
            client
                .send(ClientMessage::Command {
                    id: CommandId(1),
                    command: Command::Character(CharacterCommand::TransferControl {
                        entity,
                        player,
                    }),
                })
                .unwrap();
            assert!(server.tick().is_continue());
            (
                rejected_commands(client).is_empty(),
                systems::control::controller(&server.engine_state, entity),
            )
        };

        assert_eq!(transfer(&guest, GUEST), (false, Some(HOST)));
        assert_eq!(transfer(&host, GUEST), (true, Some(GUEST)));
        // Not even the host can take it back like this
        assert_eq!(transfer(&host, HOST), (false, Some(GUEST)));
        assert_eq!(transfer(&guest, HOST), (true, Some(HOST)));
    }

    #[test]
    fn host_stands_in_for_a_player_who_left() {
        let mut scenario = Scenario::new();
        scenario
            .spawn_hero("hero", "hero.fighter")
            .owner(Some(GUEST))
            .spawn();
        scenario
            .spawn_monster("goblin", "monster.goblin_warrior")
            .spawn();
        let hero = scenario.entity("hero");
        let goblin = scenario.entity("goblin");
        let (host, host_end) = Connection::in_memory_pair();
        let mut server = Server::new(scenario.engine_state, host_end);
        host.send(ClientMessage::hello("Host", HOST_KEY)).unwrap();
        let guest = connect(&mut server, ClientMessage::hello("Guest", GUEST_KEY));
        assert_eq!(welcome(&guest), GUEST);

        let end_turn = Command::Action(ActionCommand::EndTurn { entity: hero });
        let permitted =
            |server: &Server| [HOST, GUEST].map(|player| server.is_permitted(player, &end_turn));
        assert_eq!(permitted(&server), [false, true]);

        drop(guest);
        assert!(server.tick().is_continue());
        assert_eq!(permitted(&server), [true, false]);
        assert_eq!(
            systems::control::owner(&server.engine_state.world, hero),
            Some(GUEST)
        );
        // Still the AI's
        assert_eq!(
            systems::control::controller(&server.engine_state, goblin),
            None
        );

        let _guest = connect(&mut server, ClientMessage::hello("Guest", GUEST_KEY));
        assert_eq!(permitted(&server), [false, true]);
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
        let mut owners: Vec<_> = server
            .engine_state
            .world
            .query::<(&Name, &OwnedBy)>()
            .iter()
            .map(|(_, (name, owned_by))| (name.to_string(), owned_by.0))
            .collect();
        owners.sort_by_key(|(_, owner)| *owner != HOST);
        assert_eq!(
            owners,
            vec![
                (heroes::wizard(1).name.to_string(), HOST),
                (heroes::fighter(1).name.to_string(), GUEST)
            ]
        );
    }

    #[test]
    fn spawned_creatures_only_belong_to_someone_if_they_are_characters() {
        let (mut server, host, _guest) = server_with_guest(Scenario::new().engine_state);
        let templates = [
            SpawnTemplate::Character {
                template: heroes::fighter(1),
                pose: Pose::identity(),
            },
            SpawnTemplate::Monster {
                template: MonsterTemplate {
                    monster_id: MonsterId::new("nat20_core", "monster.goblin_warrior"),
                },
                pose: Pose::identity(),
            },
        ];
        for (id, template) in templates.into_iter().enumerate() {
            host.send(ClientMessage::Command {
                id: CommandId(id as u64),
                command: Command::Debug(DebugCommand::Spawn { template }),
            })
            .unwrap();
        }
        assert!(server.tick().is_continue());
        assert_eq!(rejected_commands(&host), vec![]);

        let world = &server.engine_state.world;
        for (entity, kind) in world.query::<&EntityKind>().iter() {
            let expected = match kind {
                EntityKind::Character => Some(HOST),
                _ => None,
            };
            assert_eq!(
                systems::control::controller(&server.engine_state, entity),
                expected
            );
        }
        assert_eq!(world.query::<&EntityKind>().iter().count(), 2);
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
            command: Command::Host(HostCommand::AssignOwner {
                entity,
                player: Some(GUEST),
            }),
        };

        guest.send(assign_to_guest(7)).unwrap();
        assert!(server.tick().is_continue());
        assert_eq!(
            systems::control::controller(&server.engine_state, entity),
            Some(HOST)
        );
        assert_eq!(rejected_commands(&guest), vec![CommandId(7)]);
        assert_eq!(rejected_commands(&host), vec![]);

        host.send(assign_to_guest(8)).unwrap();
        assert!(server.tick().is_continue());
        assert_eq!(
            systems::control::controller(&server.engine_state, entity),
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
            .query::<&OwnedBy>()
            .iter()
            .map(|(_, owned_by)| owned_by.0)
            .collect();
        assert_eq!(owners, vec![GUEST]);

        // It's only announced once
        assert!(server.tick().is_continue());
        assert!(
            !received(&host)
                .iter()
                .any(|message| matches!(message, ServerMessage::PlayerLeft { .. }))
        );
    }

    /// No matter who hosts it, or who joins first
    #[test]
    fn characters_in_a_save_only_go_to_their_owner() {
        let mut scenario = Scenario::new();
        scenario
            .spawn_hero("hero", "hero.fighter")
            .owner(Some(GUEST))
            .spawn();
        let hero = scenario.entity("hero");
        let save = save_engine_state(&scenario.engine_state, SaveFileTarget::String).unwrap();
        let loaded = load_engine_state(save, LoadPolicy::Strict).unwrap();

        let host_key = PlayerKey::generate();
        let (host, host_end) = Connection::in_memory_pair();
        let mut server = Server::new(loaded, host_end);
        host.send(ClientMessage::hello("New host", host_key))
            .unwrap();
        let controller = |server: &Server| systems::control::controller(&server.engine_state, hero);

        let _stranger = connect(
            &mut server,
            ClientMessage::hello("Stranger", PlayerKey::generate()),
        );
        assert_eq!(controller(&server), Some(host_key.player_id()));

        let _guest = connect(&mut server, ClientMessage::hello("Guest", GUEST_KEY));
        assert_eq!(controller(&server), Some(GUEST));
    }

    #[test]
    fn guest_with_the_key_of_the_host_is_refused() {
        let (mut server, host, _guest) = server_with_guest(Scenario::new().engine_state);
        let same_player = connect(&mut server, ClientMessage::hello("Host", HOST_KEY));
        assert!(matches!(
            same_player.try_recv(),
            Ok(ServerMessage::Refused { .. })
        ));
        assert!(server.tick().is_continue());
        assert!(
            !received(&host)
                .iter()
                .any(|message| matches!(message, ServerMessage::PlayerLeft { .. }))
        );
    }

    #[test]
    fn host_leaving_stops_the_server_and_disconnects_guests() {
        let (mut server, host, guest) = server_with_guest(Scenario::new().engine_state);
        drop(host);
        server.run();
        drop(server);
        assert!(matches!(guest.try_recv(), Err(TryRecvError::Disconnected)));
    }

    #[test]
    fn everyone_learns_who_is_playing() {
        let (mut server, host, guest) = server_with_guest(Scenario::new().engine_state);
        let newcomer = connect(
            &mut server,
            ClientMessage::hello("Newcomer", PlayerKey::generate()),
        );

        let id = welcome(&newcomer);
        for client in [&host, &guest] {
            assert_eq!(joined(client), vec![(id, "Newcomer".to_string())]);
        }
        assert_eq!(
            joined(&newcomer),
            vec![(HOST, "Host".to_string()), (GUEST, "Guest".to_string())]
        );
    }

    /// A guest can be faster than the host, but that doesn't make them the host
    #[test]
    fn host_is_the_host_even_if_a_guest_says_hello_first() {
        let (host, host_end) = Connection::in_memory_pair();
        let mut server = Server::new(Scenario::new().engine_state, host_end);
        let guest = connect(&mut server, ClientMessage::hello("Guest", GUEST_KEY));
        assert_eq!(welcome(&guest), GUEST);

        host.send(ClientMessage::hello("Host", HOST_KEY)).unwrap();
        assert!(server.tick().is_continue());
        assert_eq!(welcome(&host), HOST);
    }

    #[test]
    fn incompatible_clients_are_refused() {
        let (mut server, host, _guest) = server_with_guest(Scenario::new().engine_state);
        let hello = |protocol_version, content_hash| ClientMessage::Hello {
            protocol_version,
            content_hash,
            name: "Newcomer".to_string(),
            player_key: PlayerKey::generate(),
        };
        let first_messages = [
            hello(PROTOCOL_VERSION + 1, REGISTRIES.content_hash),
            hello(PROTOCOL_VERSION, REGISTRIES.content_hash.wrapping_add(1)),
            ClientMessage::Command {
                id: CommandId(1),
                command: Command::Debug(DebugCommand::Update { delta_time: 0.0 }),
            },
        ];
        for first_message in first_messages {
            let client = connect(&mut server, first_message);
            assert!(matches!(
                client.try_recv(),
                Ok(ServerMessage::Refused { .. })
            ));
            assert!(matches!(client.try_recv(), Err(TryRecvError::Disconnected)));
        }
        assert_eq!(server.players.len(), 2);
        assert!(received(&host).is_empty());
    }

    #[test]
    fn commands_right_after_hello_are_handled() {
        let (mut server, _host, _guest) = server_with_guest(Scenario::new().engine_state);
        let (client, client_end) = Connection::in_memory_pair();
        client
            .send(ClientMessage::hello("Eager", PlayerKey::generate()))
            .unwrap();
        // Not allowed for guests, so there's an answer to look for
        client
            .send(ClientMessage::Command {
                id: CommandId(1),
                command: Command::Debug(DebugCommand::Update { delta_time: 0.0 }),
            })
            .unwrap();
        server.join(client_end);
        assert!(server.tick().is_continue());

        welcome(&client);
        assert_eq!(rejected_commands(&client), vec![CommandId(1)]);
    }

    #[test]
    fn rejoining_gives_back_the_same_player() {
        let key = PlayerKey::generate();
        let (mut server, _host, _guest) = server_with_guest(Scenario::new().engine_state);
        let client = connect(&mut server, ClientMessage::hello("Player", key));
        let id = welcome(&client);
        drop(client);
        assert!(server.tick().is_continue());

        let client = connect(&mut server, ClientMessage::hello("Player", key));
        assert_eq!(welcome(&client), id);
    }

    #[test]
    fn rejoining_replaces_a_connection_that_is_still_open() {
        let key = PlayerKey::generate();
        let (mut server, host, _guest) = server_with_guest(Scenario::new().engine_state);
        let old = connect(&mut server, ClientMessage::hello("Player", key));
        let id = welcome(&old);
        received(&old);

        let new = connect(&mut server, ClientMessage::hello("Player", key));
        assert_eq!(welcome(&new), id);
        assert!(matches!(old.try_recv(), Err(TryRecvError::Disconnected)));

        // Still works after the server has had a chance to notice the old one
        received(&host);
        assert!(server.tick().is_continue());
        assert!(received(&host).is_empty());
        assert_eq!(server.players.len(), 3);
    }

    #[test]
    fn saying_hello_again_changes_nothing() {
        let (mut server, host, guest) = server_with_guest(Scenario::new().engine_state);
        guest
            .send(ClientMessage::hello("Other", PlayerKey::generate()))
            .unwrap();
        assert!(server.tick().is_continue());
        assert!(received(&guest).is_empty());
        assert!(received(&host).is_empty());
    }

    #[test]
    fn host_leaving_before_hello_stops_the_server() {
        let (host, host_end) = Connection::in_memory_pair();
        let mut server = Server::new(Scenario::new().engine_state, host_end);
        assert!(server.tick().is_continue());
        drop(host);
        assert!(server.tick().is_break());
    }
}
