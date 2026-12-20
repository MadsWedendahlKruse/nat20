use std::{
    io,
    net::{IpAddr, Ipv4Addr, SocketAddr, UdpSocket},
};

use nat20_core::engine::command::PlayerId;
use tracing::error;

use crate::{
    state::profile::Profile,
    windows::{
        main_menu::GameSetup,
        new_game::{NewGameAction, NewGamePage},
        save_load::{LoadGameAction, LoadGamePage},
        title_screen::BUTTON_SIZE,
    },
};

const DEFAULT_PORT: u16 = 7777;

/// Who can join a hosted game
#[derive(Clone, Copy, PartialEq, Eq)]
enum HostReach {
    ThisComputer,
    Network,
}

impl HostReach {
    fn listen_ip(self) -> IpAddr {
        match self {
            HostReach::ThisComputer => Ipv4Addr::LOCALHOST.into(),
            HostReach::Network => Ipv4Addr::UNSPECIFIED.into(),
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum HostedGame {
    New,
    Saved,
}

pub struct HostPage {
    port: u16,
    reach: HostReach,
    /// `None` if we're not on a network
    lan_ip: Option<IpAddr>,
    game: HostedGame,
    new_page: NewGamePage,
    load_page: LoadGamePage,
}

impl HostPage {
    fn new() -> Self {
        Self {
            port: DEFAULT_PORT,
            reach: HostReach::Network,
            lan_ip: lan_ip().ok(),
            game: HostedGame::New,
            new_page: NewGamePage::new(),
            load_page: LoadGamePage::new(),
        }
    }

    fn render(&mut self, ui: &imgui::Ui) -> Option<MultiplayerAction> {
        ui.text("Who can join?");
        ui.radio_button(
            "Only this computer",
            &mut self.reach,
            HostReach::ThisComputer,
        );
        ui.same_line();
        ui.radio_button("Network", &mut self.reach, HostReach::Network);

        ui.input_scalar("Port", &mut self.port).build();
        // 0 would listen on a random port
        self.port = self.port.max(1);

        let join_ip = match self.reach {
            HostReach::ThisComputer => Some(self.reach.listen_ip()),
            HostReach::Network => self.lan_ip,
        };
        match join_ip {
            Some(ip) => ui.text(format!(
                "Others can join at {}",
                SocketAddr::new(ip, self.port)
            )),
            None => ui.text("Couldn't find this computer's address on the network"),
        }

        ui.separator();
        ui.radio_button("New game", &mut self.game, HostedGame::New);
        ui.same_line();
        ui.radio_button("Load game", &mut self.game, HostedGame::Saved);

        let setup = match self.game {
            HostedGame::New => match self.new_page.render(ui)? {
                NewGameAction::Start { level } => GameSetup::New { level },
                NewGameAction::Back => return Some(MultiplayerAction::Back),
            },
            HostedGame::Saved => match self.load_page.render(ui)? {
                LoadGameAction::Load(save) => GameSetup::Load(save),
                LoadGameAction::Back => return Some(MultiplayerAction::Back),
            },
        };
        Some(MultiplayerAction::Host {
            address: self.listen_address(),
            setup,
        })
    }

    fn listen_address(&self) -> SocketAddr {
        SocketAddr::new(self.reach.listen_ip(), self.port)
    }
}

/// The address of the interface that traffic to other machines leaves through
fn lan_ip() -> io::Result<IpAddr> {
    let socket = UdpSocket::bind((Ipv4Addr::UNSPECIFIED, 0))?;
    // Connecting a UDP socket only picks a route, nothing is sent. The address
    // is one reserved for documentation.
    socket.connect((Ipv4Addr::new(192, 0, 2, 1), 9))?;
    Ok(socket.local_addr()?.ip())
}

/// Names aren't unique, so the start of the id is there to tell players apart
pub fn player_label(player: PlayerId, name: &str) -> String {
    let id = player.0.simple().to_string();
    format!("{name} ({})", &id[..4])
}

pub enum MultiplayerPage {
    Main,
    Host(HostPage),
    Join { address: String },
}

pub enum MultiplayerAction {
    Host {
        address: SocketAddr,
        setup: GameSetup,
    },
    Join {
        address: String,
    },
    Back,
}

impl MultiplayerPage {
    pub fn render(&mut self, ui: &imgui::Ui, profile: &mut Profile) -> Option<MultiplayerAction> {
        match self {
            MultiplayerPage::Main => {
                ui.separator_with_text("Multiplayer");

                ui.input_text("Your name", &mut profile.name).build();
                if ui.is_item_deactivated_after_edit()
                    && let Err(error) = profile.save_name()
                {
                    error!("Failed to save the player's name: {error}");
                }

                if ui.button_with_size("Host", BUTTON_SIZE) {
                    *self = MultiplayerPage::Host(HostPage::new());
                }

                if ui.button_with_size("Join", BUTTON_SIZE) {
                    *self = MultiplayerPage::Join {
                        address: SocketAddr::new(Ipv4Addr::LOCALHOST.into(), DEFAULT_PORT)
                            .to_string(),
                    };
                }

                ui.separator();

                if ui.button("Back") {
                    return Some(MultiplayerAction::Back);
                }

                None
            }

            MultiplayerPage::Host(page) => match page.render(ui)? {
                // Only back to our own main page
                MultiplayerAction::Back => {
                    *self = MultiplayerPage::Main;
                    None
                }
                action => Some(action),
            },

            MultiplayerPage::Join { address } => {
                ui.input_text("Address", address).build();

                if ui.button_with_size("Join", BUTTON_SIZE) {
                    return Some(MultiplayerAction::Join {
                        address: address.clone(),
                    });
                }

                if ui.button("Back") {
                    *self = MultiplayerPage::Main;
                }

                None
            }
        }
    }
}
