use std::{
    fs::{self, File},
    io::{self, ErrorKind, Write},
    path::Path,
};

use nat20_net::protocol::PlayerKey;
use uuid::Uuid;

// TODO: Like the assets, this only works on the machine it was built on
const PROFILES_FOLDER: &str = concat!(env!("CARGO_MANIFEST_DIR"), "/../profiles");

/// Which player we are. Two windows with the same profile are the same player, so
/// playing with yourself takes `--profile <name>`.
pub struct Profile {
    pub player_key: PlayerKey,
}

impl Profile {
    /// The error is for the player
    pub fn load(name: &str) -> Result<Self, String> {
        Self::load_from(Path::new(PROFILES_FOLDER), name)
            .map_err(|error| format!("Failed to load the profile {name:?}: {error}"))
    }

    /// Creates it if there isn't one yet
    fn load_from(folder: &Path, name: &str) -> io::Result<Self> {
        fs::create_dir_all(folder)?;
        let path = folder.join(format!("{name}.key"));
        let player_key = match File::create_new(&path) {
            Ok(mut file) => {
                let player_key = PlayerKey::generate();
                file.write_all(player_key.0.to_string().as_bytes())?;
                player_key
            }
            Err(error) if error.kind() == ErrorKind::AlreadyExists => read_key(&path)?,
            Err(error) => return Err(error),
        };
        Ok(Self { player_key })
    }
}

/// A broken key isn't replaced, since that would give up everything the player owns
fn read_key(path: &Path) -> io::Result<PlayerKey> {
    let text = fs::read_to_string(path)?;
    Uuid::parse_str(text.trim())
        .map(PlayerKey)
        .map_err(|error| {
            io::Error::new(
                ErrorKind::InvalidData,
                format!("{} is not a player key: {error}", path.display()),
            )
        })
}

#[cfg(test)]
mod tests {
    use std::env;

    use super::*;

    #[test]
    fn profiles_keep_their_own_key() {
        let folder = env::temp_dir().join(format!("nat20-profiles-{}", Uuid::new_v4()));
        let key = |name| Profile::load_from(&folder, name).map(|profile| profile.player_key);

        let default = key("default").unwrap();
        let guest = key("guest").unwrap();
        assert_ne!(default, guest);
        assert_eq!(key("default").unwrap(), default);
        assert_eq!(key("guest").unwrap(), guest);

        let broken = folder.join("broken.key");
        fs::write(&broken, "not a key").unwrap();
        assert!(key("broken").is_err());
        assert_eq!(fs::read_to_string(&broken).unwrap(), "not a key");

        fs::remove_dir_all(&folder).unwrap();
    }
}
