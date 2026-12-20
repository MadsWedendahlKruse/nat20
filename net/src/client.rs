use std::{collections::BTreeMap, sync::mpsc::TryRecvError};

use nat20_core::engine::command::{Command, PlayerId};
use tracing::{info, warn};

use crate::protocol::{ClientConnection, ClientMessage, CommandId, RejoinToken, ServerMessage};

/// One player's side of the game. Knows nothing about how it's drawn, so it can be
/// tested without a window.
// TODO: Needs a replica of the server's `EngineState` once replication exists
pub struct Client {
    connection: ClientConnection,
    name: String,
    status: ClientStatus,
    rejoin_token: Option<RejoinToken>,
    players: BTreeMap<PlayerId, String>,
    next_command_id: CommandId,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ClientStatus {
    /// Waiting for the server to answer our `Hello`
    Joining,
    Joined {
        player: PlayerId,
    },
    /// This is final, coming back takes a new `Client`
    Disconnected {
        /// Only if the server told us why
        reason: Option<String>,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RejectedCommand {
    pub id: CommandId,
    pub reason: String,
}

impl Client {
    /// Use the `rejoin_token` of an earlier client to get the same player back
    pub fn new(
        connection: ClientConnection,
        name: impl Into<String>,
        rejoin_token: Option<RejoinToken>,
    ) -> Self {
        let client = Self {
            connection,
            name: name.into(),
            status: ClientStatus::Joining,
            rejoin_token,
            players: BTreeMap::new(),
            next_command_id: CommandId(0),
        };
        client.send_message(ClientMessage::hello(client.name.clone(), rejoin_token));
        client
    }

    /// Handles everything that arrived since the last call and returns the commands
    /// the server turned down. Never blocks, so it's fine to call every frame.
    pub fn update(&mut self) -> Vec<RejectedCommand> {
        let mut rejected = Vec::new();
        while !matches!(self.status, ClientStatus::Disconnected { .. }) {
            match self.connection.try_recv() {
                Ok(message) => rejected.extend(self.handle_message(message)),
                Err(TryRecvError::Empty) => break,
                Err(TryRecvError::Disconnected) => self.disconnected(None),
            }
        }
        rejected
    }

    fn handle_message(&mut self, message: ServerMessage) -> Option<RejectedCommand> {
        match message {
            ServerMessage::Welcome {
                player,
                rejoin_token,
            } => {
                info!("Joined as {player:?}");
                self.status = ClientStatus::Joined { player };
                self.rejoin_token = Some(rejoin_token);
                self.players.insert(player, self.name.clone());
            }

            ServerMessage::Refused { reason } => self.disconnected(Some(reason)),

            // TODO: Apply to the replica
            ServerMessage::Tick { .. } => {}

            ServerMessage::CommandRejected { id, reason } => {
                return Some(RejectedCommand { id, reason });
            }

            ServerMessage::PlayerJoined { player, name } => {
                self.players.insert(player, name);
            }

            ServerMessage::PlayerLeft { player } => {
                self.players.remove(&player);
            }
        }
        None
    }

    fn disconnected(&mut self, reason: Option<String>) {
        warn!("Disconnected from the server: {reason:?}");
        self.status = ClientStatus::Disconnected { reason };
    }

    /// The id is how `update` refers to the command if it gets rejected. Commands
    /// sent while still joining are handled once we have.
    pub fn send(&mut self, command: Command) -> CommandId {
        let id = self.next_command_id;
        self.next_command_id = CommandId(id.0 + 1);
        self.send_message(ClientMessage::Command { id, command });
        id
    }

    fn send_message(&self, message: ClientMessage) {
        // Only fails if the server is gone, which the next `update` picks up
        let _ = self.connection.send(message);
    }

    pub fn status(&self) -> &ClientStatus {
        &self.status
    }

    /// Still available after a disconnect, since that's when it's needed
    pub fn rejoin_token(&self) -> Option<RejoinToken> {
        self.rejoin_token
    }

    /// Everyone who's playing, including ourselves
    pub fn players(&self) -> &BTreeMap<PlayerId, String> {
        &self.players
    }
}

#[cfg(test)]
mod tests {
    use std::{
        net::{TcpListener, TcpStream},
        thread,
        time::{Duration, Instant},
    };

    use nat20_core::{
        engine::command::{CharacterCommand, DebugCommand},
        test_utils::{fixtures::creatures::heroes, scenario::Scenario},
    };
    use uuid::Uuid;

    use crate::{connection::Connection, server::Server};

    use super::*;

    const HOST: PlayerId = PlayerId::HOST;
    const GUEST: PlayerId = PlayerId(1);

    fn joined(player: PlayerId) -> ClientStatus {
        ClientStatus::Joined { player }
    }

    fn names(client: &Client) -> Vec<(PlayerId, &str)> {
        client
            .players()
            .iter()
            .map(|(player, name)| (*player, name.as_str()))
            .collect()
    }

    /// Rejected for anyone but the host, and does nothing for them
    fn host_only() -> Command {
        Command::Debug(DebugCommand::Update { delta_time: 0.0 })
    }

    fn server_with_host() -> (Server, Client) {
        let (client_end, server_end) = Connection::in_memory_pair();
        let server = Server::new(Scenario::new().engine_state, server_end);
        (server, Client::new(client_end, "Host", None))
    }

    fn join(server: &mut Server, name: &str, rejoin_token: Option<RejoinToken>) -> Client {
        let (client_end, server_end) = Connection::in_memory_pair();
        server.join(server_end);
        Client::new(client_end, name, rejoin_token)
    }

    /// Returns what got rejected, per client
    fn tick(server: &mut Server, clients: &mut [&mut Client]) -> Vec<Vec<CommandId>> {
        assert!(server.tick().is_continue());
        clients
            .iter_mut()
            .map(|client| client.update().into_iter().map(|r| r.id).collect())
            .collect()
    }

    #[test]
    fn clients_join_and_see_each_other() {
        let (mut server, mut host) = server_with_host();
        let mut guest = join(&mut server, "Guest", None);
        assert_eq!(*guest.status(), ClientStatus::Joining);

        tick(&mut server, &mut [&mut host, &mut guest]);
        assert_eq!(*host.status(), joined(HOST));
        assert_eq!(*guest.status(), joined(GUEST));
        for client in [&host, &guest] {
            assert_eq!(names(client), vec![(HOST, "Host"), (GUEST, "Guest")]);
        }

        drop(guest);
        tick(&mut server, &mut [&mut host]);
        assert_eq!(names(&host), vec![(HOST, "Host")]);
    }

    #[test]
    fn rejected_commands_are_reported_by_id() {
        let (mut server, mut host) = server_with_host();
        let mut guest = join(&mut server, "Guest", None);

        // Sent before joining, which shouldn't matter
        guest.send(Command::Character(CharacterCommand::Create {
            template: heroes::fighter(1),
        }));
        let rejected = guest.send(host_only());
        host.send(host_only());

        assert_eq!(
            tick(&mut server, &mut [&mut host, &mut guest]),
            vec![vec![], vec![rejected]]
        );
    }

    #[test]
    fn rejoining_with_the_token_gives_back_the_same_player() {
        let (mut server, mut host) = server_with_host();
        let mut guest = join(&mut server, "Guest", None);
        tick(&mut server, &mut [&mut host, &mut guest]);

        let mut guest = join(&mut server, "Guest", guest.rejoin_token());
        tick(&mut server, &mut [&mut host, &mut guest]);
        assert_eq!(*guest.status(), joined(GUEST));
        assert_eq!(names(&host), vec![(HOST, "Host"), (GUEST, "Guest")]);
    }

    #[test]
    fn refusal_keeps_its_reason() {
        let (client_end, server_end): (ClientConnection, _) = Connection::in_memory_pair();
        let mut client = Client::new(client_end, "Guest", None);
        server_end
            .send(ServerMessage::Refused {
                reason: "Too late".to_string(),
            })
            .unwrap();
        drop(server_end);

        let refused = ClientStatus::Disconnected {
            reason: Some("Too late".to_string()),
        };
        // The closed connection that follows shouldn't overwrite it
        for _ in 0..2 {
            client.update();
            assert_eq!(*client.status(), refused);
        }
    }

    #[test]
    fn losing_the_server_keeps_the_rejoin_token() {
        let (client_end, server_end): (ClientConnection, _) = Connection::in_memory_pair();
        let mut client = Client::new(client_end, "Guest", None);
        let token = RejoinToken(Uuid::new_v4());
        server_end
            .send(ServerMessage::Welcome {
                player: GUEST,
                rejoin_token: token,
            })
            .unwrap();
        drop(server_end);

        client.update();
        assert_eq!(
            *client.status(),
            ClientStatus::Disconnected { reason: None }
        );
        assert_eq!(client.rejoin_token(), Some(token));
        client.send(host_only());
    }

    /// The whole thing as it's meant to be used: the server on its own thread, the
    /// host in memory and a guest over TCP
    #[test]
    fn guest_plays_over_tcp() {
        fn update_until(client: &mut Client, done: impl Fn(&Client, &[RejectedCommand]) -> bool) {
            let deadline = Instant::now() + Duration::from_secs(30);
            let mut rejected = Vec::new();
            while !done(client, &rejected) {
                assert!(Instant::now() < deadline, "stuck at {:?}", client.status());
                rejected.extend(client.update());
                thread::sleep(Duration::from_millis(1));
            }
        }

        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let address = listener.local_addr().unwrap();
        let (host_end, server_end) = Connection::in_memory_pair();

        let server_thread = thread::spawn(move || {
            let mut server = Server::new(Scenario::new().engine_state, server_end);
            server.listen(listener).unwrap();
            server.run();
        });
        let mut host = Client::new(host_end, "Host", None);
        // So the guest joins a server that's already running
        update_until(&mut host, |host, _| *host.status() == joined(HOST));

        let guest_stream = TcpStream::connect(address).unwrap();
        let mut guest = Client::new(Connection::tcp(guest_stream).unwrap(), "Guest", None);

        update_until(&mut host, |host, _| host.players().len() == 2);
        update_until(&mut guest, |guest, _| guest.players().len() == 2);
        assert_eq!(*guest.status(), joined(GUEST));

        let id = guest.send(host_only());
        update_until(&mut guest, |_, rejected| {
            rejected.iter().any(|command| command.id == id)
        });

        drop(host);
        server_thread.join().unwrap();
        update_until(&mut guest, |guest, _| {
            *guest.status() == ClientStatus::Disconnected { reason: None }
        });
    }
}
