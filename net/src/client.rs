use std::{collections::BTreeMap, sync::mpsc::TryRecvError};

use nat20_core::engine::{
    command::{Command, PlayerId},
    engine_state::EngineState,
};
use tracing::{info, warn};

use crate::{
    debug_info::DebugSection,
    protocol::{ClientConnection, ClientMessage, CommandId, PlayerKey, ServerMessage},
    smooth_poses::SmoothPoses,
};

/// One player's side of the game. Knows nothing about how it's drawn, so it can be
/// tested without a window.
pub struct Client {
    connection: ClientConnection,
    name: String,
    status: ClientStatus,
    replica: Option<EngineState>,
    smooth_poses: SmoothPoses,
    players: BTreeMap<PlayerId, String>,
    next_command_id: CommandId,
    paused: bool,
    debugging: bool,
    debug_info: Vec<DebugSection>,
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

/// What happened in a [`Client::update`]
#[derive(Debug, Default)]
pub struct ClientUpdate {
    /// The commands the server turned down
    pub rejected: Vec<RejectedCommand>,
    /// The replica was replaced, so entities and events from before don't exist anymore
    pub new_world: bool,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RejectedCommand {
    pub id: CommandId,
    pub reason: String,
}

impl Client {
    /// The `player_key` decides which player we are, so using the same one again gets
    /// our creatures back
    pub fn new(
        connection: ClientConnection,
        name: impl Into<String>,
        player_key: PlayerKey,
    ) -> Self {
        let client = Self {
            connection,
            name: name.into(),
            status: ClientStatus::Joining,
            replica: None,
            smooth_poses: SmoothPoses::default(),
            players: BTreeMap::new(),
            next_command_id: CommandId(0),
            paused: false,
            debugging: false,
            debug_info: Vec::new(),
        };
        client.send_message(ClientMessage::hello(client.name.clone(), player_key));
        client
    }

    /// Handles everything that arrived since the last call, and keeps things moving
    /// smoothly in between. Never blocks, so it's fine to call every frame.
    pub fn update(&mut self, delta_time: f32) -> ClientUpdate {
        // The changes are relative to the real poses
        if let Some(replica) = &mut self.replica {
            self.smooth_poses.restore(&mut replica.world);
        }

        let mut update = ClientUpdate::default();
        while !matches!(self.status, ClientStatus::Disconnected { .. }) {
            match self.connection.try_recv() {
                Ok(message) => self.handle_message(message, &mut update),
                Err(TryRecvError::Empty) => break,
                Err(TryRecvError::Disconnected) => self.disconnected(None),
            }
        }

        if let Some(replica) = &mut self.replica {
            self.smooth_poses.advance(&mut replica.world, delta_time);
        }
        update
    }

    fn handle_message(&mut self, message: ServerMessage, update: &mut ClientUpdate) {
        match message {
            ServerMessage::Welcome { player } => {
                info!("Joined as {player:?}");
                self.status = ClientStatus::Joined { player };
                self.players.insert(player, self.name.clone());
            }

            ServerMessage::Refused { reason } => self.disconnected(Some(reason)),

            ServerMessage::World(snapshot) => match snapshot.into_replica() {
                Ok(replica) => {
                    self.replica = Some(replica);
                    self.smooth_poses.clear();
                    update.new_world = true;
                }
                Err(error) => {
                    self.disconnected(Some(format!("Failed to load the world: {error:?}")))
                }
            },

            ServerMessage::Tick { changes, .. } => {
                let replica = self
                    .replica
                    .as_mut()
                    .expect("the server always sends the world first");
                changes.apply(replica);
            }

            ServerMessage::DebugInfo(debug_info) => self.debug_info = debug_info,

            ServerMessage::CommandRejected { id, reason } => {
                update.rejected.push(RejectedCommand { id, reason });
            }

            ServerMessage::PlayerJoined { player, name } => {
                self.players.insert(player, name);
            }

            ServerMessage::PlayerLeft { player } => {
                self.players.remove(&player);
            }
        }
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

    /// Only does something for the host. Can be called every frame, since it's only
    /// sent when it changes.
    pub fn set_paused(&mut self, paused: bool) {
        if self.paused != paused {
            self.paused = paused;
            self.send_message(ClientMessage::SetPaused(paused));
        }
    }

    /// Whether to keep `debug_info` up to date. Like `set_paused`, it only does
    /// something for the host and can be called every frame.
    pub fn set_debugging(&mut self, debugging: bool) {
        if self.debugging != debugging {
            self.debugging = debugging;
            self.send_message(ClientMessage::SetDebugging(debugging));
        }
    }

    /// What the server knows that isn't in the replica, as text
    pub fn debug_info(&self) -> &[DebugSection] {
        &self.debug_info
    }

    fn send_message(&self, message: ClientMessage) {
        // Only fails if the server is gone, which the next `update` picks up
        let _ = self.connection.send(message);
    }

    pub fn status(&self) -> &ClientStatus {
        &self.status
    }

    /// The world as the server last told us about it, or `None` if it hasn't yet. Only
    /// the server can change it, so use `send` for that. The poses are smoothed, so
    /// whatever just moved isn't exactly where the server has it.
    pub fn replica(&self) -> Option<&EngineState> {
        self.replica.as_ref()
    }

    /// For when it has to be exactly what the server told us, e.g. to save it
    pub fn with_real_poses<T>(&mut self, function: impl FnOnce(&EngineState) -> T) -> Option<T> {
        let replica = self.replica.as_mut()?;
        self.smooth_poses.restore(&mut replica.world);
        let result = function(replica);
        self.smooth_poses.apply(&mut replica.world);
        Some(result)
    }

    /// Whether the server is ours. Only known once we have the world.
    pub fn is_host(&self) -> bool {
        match (&self.status, &self.replica) {
            (ClientStatus::Joined { player }, Some(replica)) => {
                replica.session.host == Some(*player)
            }
            _ => false,
        }
    }

    /// Everyone who's playing, including ourselves
    pub fn players(&self) -> &BTreeMap<PlayerId, String> {
        &self.players
    }
}

#[cfg(test)]
mod tests {
    use std::{
        collections::BTreeSet,
        net::{TcpListener, TcpStream},
        thread,
        time::{Duration, Instant},
    };

    use hecs::Entity;
    use nat20_core::{
        components::{
            activity::Activity,
            d20::{D20CheckKind, D20CheckOutcome},
            damage::AttackSource,
            id::ActionId,
            items::equipment::weapon::WeaponKind,
            ownership::OwnedBy,
            time::EntityClock,
        },
        engine::{
            action_prompt::{ActionData, ActionDecision, ActionDecisionKind, ActionPromptKind},
            command::{ActionCommand, CharacterCommand, DebugCommand, HostCommand},
            event::EventKind,
        },
        persistence::{
            engine::{SaveFileTarget, can_save, save_engine_state},
            registry::LoadPolicy,
        },
        systems,
        test_utils::{
            fixtures::creatures::heroes,
            players::{GUEST, HOST},
            replication::assert_replica_matches,
            scenario::Scenario,
        },
    };

    use crate::{
        connection::Connection,
        protocol::test_keys::{GUEST_KEY, HOST_KEY},
        server::{REPLICATION_INTERVAL, Server},
    };

    use super::*;

    const FRAME: f32 = 1.0 / 60.0;

    fn joined(player: PlayerId) -> ClientStatus {
        ClientStatus::Joined { player }
    }

    fn names(client: &Client) -> Vec<(PlayerId, &str)> {
        let mut names: Vec<_> = client
            .players()
            .iter()
            .map(|(player, name)| (*player, name.as_str()))
            .collect();
        names.sort_by_key(|(player, _)| *player != HOST);
        names
    }

    /// Rejected for anyone but the host, and does nothing for them
    fn host_only() -> Command {
        Command::Debug(DebugCommand::Update { delta_time: 0.0 })
    }

    fn server_with_host() -> (Server, Client) {
        server_with_world(Scenario::new().engine_state)
    }

    fn server_with_world(engine_state: EngineState) -> (Server, Client) {
        let (client_end, server_end) = Connection::in_memory_pair();
        let server = Server::new(engine_state, server_end);
        (server, Client::new(client_end, "Host", HOST_KEY))
    }

    fn join(server: &mut Server, name: &str, player_key: PlayerKey) -> Client {
        let (client_end, server_end) = Connection::in_memory_pair();
        server.join(server_end);
        Client::new(client_end, name, player_key)
    }

    /// Returns what got rejected, per client
    fn tick(server: &mut Server, clients: &mut [&mut Client]) -> Vec<Vec<CommandId>> {
        assert!(server.tick().is_continue());
        clients
            .iter_mut()
            .map(|client| client.update(FRAME).rejected.iter().map(|r| r.id).collect())
            .collect()
    }

    /// Ticks until the changes have been sent, and checks that everyone has the same
    /// world as the server. Only lines up if it's the only thing that ticks the server.
    #[track_caller]
    fn sync(server: &mut Server, clients: &mut [&mut Client]) {
        for _ in 0..REPLICATION_INTERVAL {
            let rejected = tick(server, clients);
            assert!(rejected.iter().all(Vec::is_empty), "{rejected:?}");
        }
        for client in clients {
            client
                .with_real_poses(|replica| assert_replica_matches(replica, server.engine_state()))
                .unwrap();
        }
    }

    fn owned_by(engine_state: &EngineState, player: PlayerId) -> Vec<Entity> {
        engine_state
            .world
            .query::<&OwnedBy>()
            .iter()
            .filter(|(_, owned_by)| owned_by.0 == player)
            .map(|(entity, _)| entity)
            .collect()
    }

    #[test]
    fn clients_join_and_see_each_other() {
        let (mut server, mut host) = server_with_host();
        let mut guest = join(&mut server, "Guest", GUEST_KEY);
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
    fn everyone_sees_who_stands_in_for_a_player_who_left() {
        let mut scenario = Scenario::new();
        scenario
            .spawn_hero("hero", "hero.fighter")
            .owner(Some(GUEST))
            .spawn();
        let hero = scenario.entity("hero");
        let controller =
            |client: &Client| systems::control::controller(client.replica().unwrap(), hero);

        let (mut server, mut host) = server_with_world(scenario.engine_state);
        let mut guest = join(&mut server, "Guest", GUEST_KEY);
        sync(&mut server, &mut [&mut host, &mut guest]);
        assert_eq!(controller(&host), Some(GUEST));
        assert_eq!(controller(&guest), Some(GUEST));

        assert!(host.is_host());
        assert!(!guest.is_host());

        drop(guest);
        sync(&mut server, &mut [&mut host]);
        assert_eq!(controller(&host), Some(HOST));

        let mut guest = join(&mut server, "Guest", GUEST_KEY);
        sync(&mut server, &mut [&mut host, &mut guest]);
        assert_eq!(controller(&host), Some(GUEST));
        assert_eq!(controller(&guest), Some(GUEST));
    }

    #[test]
    fn rejected_commands_are_reported_by_id() {
        let (mut server, mut host) = server_with_host();
        let mut guest = join(&mut server, "Guest", GUEST_KEY);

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
    fn rejoining_with_the_same_key_gives_back_the_same_player() {
        let (mut server, mut host) = server_with_host();
        let mut guest = join(&mut server, "Guest", GUEST_KEY);
        tick(&mut server, &mut [&mut host, &mut guest]);

        let mut guest = join(&mut server, "Guest", GUEST_KEY);
        tick(&mut server, &mut [&mut host, &mut guest]);
        assert_eq!(*guest.status(), joined(GUEST));
        assert_eq!(names(&host), vec![(HOST, "Host"), (GUEST, "Guest")]);
    }

    #[test]
    fn replicas_follow_the_server() {
        let mut scenario = Scenario::new();
        scenario.spawn_hero("hero", "hero.fighter").spawn();
        let (mut server, mut host) = server_with_world(scenario.engine_state);
        assert!(host.replica().is_none());
        sync(&mut server, &mut [&mut host]);

        // Changed right before someone joins, so it's only in their `World`
        host.send(Command::Character(CharacterCommand::Create {
            template: heroes::wizard(1),
        }));
        let mut guest = join(&mut server, "Guest", GUEST_KEY);
        sync(&mut server, &mut [&mut host, &mut guest]);

        guest.send(Command::Character(CharacterCommand::Create {
            template: heroes::barbarian(1),
        }));
        sync(&mut server, &mut [&mut host, &mut guest]);
        for client in [&host, &guest] {
            let replica = client.replica().unwrap();
            assert_eq!(owned_by(replica, HOST).len(), 2);
            assert_eq!(owned_by(replica, GUEST).len(), 1);
        }
    }

    #[test]
    fn only_the_host_can_pause() {
        let mut scenario = Scenario::new();
        scenario.spawn_hero("hero", "hero.fighter").spawn();
        let hero = scenario.entity("hero");
        let (mut server, mut host) = server_with_world(scenario.engine_state);
        let mut guest = join(&mut server, "Guest", GUEST_KEY);
        sync(&mut server, &mut [&mut host, &mut guest]);

        let mut time_passes = |host: &mut Client, guest: &mut Client| {
            let clock = |server: &Server| {
                let world = &server.engine_state().world;
                format!("{:?}", world.get::<&EntityClock>(hero).unwrap())
            };
            let before = clock(&server);
            sync(&mut server, &mut [host, guest]);
            clock(&server) != before
        };
        assert!(time_passes(&mut host, &mut guest));

        guest.set_paused(true);
        assert!(time_passes(&mut host, &mut guest));

        host.set_paused(true);
        assert!(!time_passes(&mut host, &mut guest));

        // Commands still work, so the host can step through it
        host.send(Command::Debug(DebugCommand::Update { delta_time: 0.1 }));
        assert!(time_passes(&mut host, &mut guest));
        assert!(!time_passes(&mut host, &mut guest));

        host.set_paused(false);
        assert!(time_passes(&mut host, &mut guest));
    }

    #[test]
    fn loading_a_save_replaces_everyones_world() {
        let mut scenario = Scenario::new();
        scenario.spawn_hero("hero", "hero.fighter").spawn();
        let (mut server, mut host) = server_with_world(scenario.engine_state);
        let mut guest = join(&mut server, "Guest", GUEST_KEY);
        sync(&mut server, &mut [&mut host, &mut guest]);

        // Any replica will do, it has everything that goes into a save
        let save = host
            .with_real_poses(|replica| save_engine_state(replica, SaveFileTarget::String).unwrap())
            .unwrap();
        let hero = owned_by(host.replica().unwrap(), HOST)[0];
        host.send(Command::Debug(DebugCommand::Despawn { entity: hero }));
        guest.send(Command::Character(CharacterCommand::Create {
            template: heroes::wizard(1),
        }));
        sync(&mut server, &mut [&mut host, &mut guest]);
        assert!(!guest.replica().unwrap().world.contains(hero));

        host.send(Command::Host(HostCommand::Load {
            source: save,
            policy: LoadPolicy::Strict,
        }));
        sync(&mut server, &mut [&mut host, &mut guest]);
        for client in [&host, &guest] {
            let replica = client.replica().unwrap();
            assert_eq!(owned_by(replica, HOST), vec![hero]);
            assert_eq!(owned_by(replica, GUEST), vec![]);
            assert_eq!(replica.session.host, Some(HOST));
            assert_eq!(replica.session.players, BTreeSet::from([HOST, GUEST]));
        }

        // Changes to the new world arrive as well
        host.send(Command::Debug(DebugCommand::Despawn { entity: hero }));
        sync(&mut server, &mut [&mut host, &mut guest]);
    }

    /// The host's fighter attacks the guest's wizard, who can react with Shield
    fn waiting_for_a_reaction() -> (EngineState, Entity) {
        let mut scenario = Scenario::new();
        scenario.spawn_hero("attacker", "hero.fighter").spawn();
        scenario
            .spawn_hero("defender", "hero.wizard")
            .level(2)
            .owner(Some(GUEST))
            .position([1.0, 0.0, 0.0], false)
            .spawn();
        scenario.probe("attacker").d20_force_outcome(
            D20CheckKind::AttackRoll(AttackSource::Weapon(WeaponKind::Melee)),
            D20CheckOutcome::Success,
        );
        scenario
            .act("attacker", "action.melee_attack")
            .target_entity("defender")
            .perform();
        let defender = scenario.entity("defender");
        (scenario.engine_state, defender)
    }

    #[test]
    fn host_can_see_what_is_not_replicated() {
        fn executions(client: &Client) -> Vec<&str> {
            client
                .debug_info()
                .iter()
                .filter(|section| section.title == "Action Executions")
                .flat_map(|section| &section.entries)
                .map(|entry| entry.label.as_str())
                .collect()
        }

        let (engine_state, defender) = waiting_for_a_reaction();
        let (mut server, mut host) = server_with_world(engine_state);
        let mut guest = join(&mut server, "Guest", GUEST_KEY);
        sync(&mut server, &mut [&mut host, &mut guest]);
        assert!(host.debug_info().is_empty());

        host.set_debugging(true);
        guest.set_debugging(true);
        sync(&mut server, &mut [&mut host, &mut guest]);
        assert!(guest.debug_info().is_empty());
        let labels = executions(&host);
        assert_eq!(labels.len(), 1);
        assert!(labels[0].contains("action.melee_attack"), "{labels:?}");

        let decision = reaction_to_shield(&guest, defender).unwrap();
        guest.send(Command::Action(ActionCommand::Activity(Activity::Act {
            action: decision,
        })));
        let mut syncs = 0;
        while can_save(server.engine_state()).is_err() {
            sync(&mut server, &mut [&mut host, &mut guest]);
            syncs += 1;
            assert!(syncs < 200, "the attack should have finished");
        }
        assert!(executions(&host).is_empty());
    }

    /// The game waits for their reaction while they're gone, and they can still
    /// answer it once they're back
    #[test]
    fn rejoining_during_your_own_reaction() {
        let (engine_state, defender) = waiting_for_a_reaction();

        let (mut server, mut host) = server_with_world(engine_state);
        let mut guest = join(&mut server, "Guest", GUEST_KEY);
        sync(&mut server, &mut [&mut host, &mut guest]);
        let before = reaction_to_shield(&guest, defender).expect("should be asked to react");

        drop(guest);
        for _ in 0..10 {
            sync(&mut server, &mut [&mut host]);
        }
        assert_eq!(names(&host), vec![(HOST, "Host")]);
        assert!(can_save(server.engine_state()).is_err());

        let mut guest = join(&mut server, "Guest", GUEST_KEY);
        sync(&mut server, &mut [&mut host, &mut guest]);
        assert_eq!(*guest.status(), joined(GUEST));
        let decision = reaction_to_shield(&guest, defender).expect("should still be asked");
        assert_eq!(decision, before);

        guest.send(Command::Action(ActionCommand::Activity(Activity::Act {
            action: decision,
        })));
        let mut syncs = 0;
        while can_save(server.engine_state()).is_err() {
            sync(&mut server, &mut [&mut host, &mut guest]);
            syncs += 1;
            assert!(syncs < 200, "the attack should have finished");
        }
        sync(&mut server, &mut [&mut host, &mut guest]);
        for client in [&host, &guest] {
            let replica = client.replica().unwrap();
            assert!(reaction_to_shield(client, defender).is_none());
            assert!(replica.event_log.events.iter().any(|event| matches!(
                &event.kind,
                EventKind::ActionRequested { action } if is_shield(action)
            )));
        }
    }

    fn is_shield(action: &ActionData) -> bool {
        action.action_id == ActionId::new("nat20_core", "action.shield")
    }

    /// Built from what the client knows, as the GUI would
    fn reaction_to_shield(client: &Client, reactor: Entity) -> Option<ActionDecision> {
        let prompt = client.replica()?.next_prompt_entity(reactor)?;
        let ActionPromptKind::Reactions { event, options } = &prompt.kind else {
            return None;
        };
        let shield = options[&reactor].iter().find(|option| is_shield(option));
        Some(ActionDecision {
            response_to: prompt.id,
            kind: ActionDecisionKind::Reaction {
                event: event.id,
                reactor,
                choice: Some(shield.expect("Shield should be an option").clone()),
            },
        })
    }

    #[test]
    fn refusal_keeps_its_reason() {
        let (client_end, server_end): (ClientConnection, _) = Connection::in_memory_pair();
        let mut client = Client::new(client_end, "Guest", GUEST_KEY);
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
            client.update(FRAME);
            assert_eq!(*client.status(), refused);
        }
    }

    #[test]
    fn losing_the_server_is_a_disconnect() {
        let (client_end, server_end): (ClientConnection, _) = Connection::in_memory_pair();
        let mut client = Client::new(client_end, "Guest", GUEST_KEY);
        server_end
            .send(ServerMessage::Welcome { player: GUEST })
            .unwrap();
        drop(server_end);

        client.update(FRAME);
        assert_eq!(
            *client.status(),
            ClientStatus::Disconnected { reason: None }
        );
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
                rejected.extend(client.update(FRAME).rejected);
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
        let mut host = Client::new(host_end, "Host", HOST_KEY);
        // So the guest joins a server that's already running
        update_until(&mut host, |host, _| *host.status() == joined(HOST));

        let guest_stream = TcpStream::connect(address).unwrap();
        let mut guest = Client::new(Connection::tcp(guest_stream).unwrap(), "Guest", GUEST_KEY);

        update_until(&mut host, |host, _| host.players().len() == 2);
        update_until(&mut guest, |guest, _| guest.players().len() == 2);
        assert_eq!(*guest.status(), joined(GUEST));

        guest.send(Command::Character(CharacterCommand::Create {
            template: heroes::fighter(1),
        }));
        for client in [&mut guest, &mut host] {
            update_until(client, |client, _| {
                client
                    .replica()
                    .is_some_and(|replica| owned_by(replica, GUEST).len() == 1)
            });
        }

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
