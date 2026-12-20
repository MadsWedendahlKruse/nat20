use std::{
    fs::{self, File},
    io::{self, ErrorKind, Write},
    path::{Path, PathBuf},
};

use nat20_net::protocol::PlayerKey;
use uuid::Uuid;

// TODO: Like the assets, this only works on the machine it was built on
const PROFILES_FOLDER: &str = concat!(env!("CARGO_MANIFEST_DIR"), "/../profiles");

const DEFAULT_NAME: &str = "Player";

/// Which player we are. Two windows with the same profile are the same player, so
/// playing with yourself takes `--profile <name>`.
pub struct Profile {
    pub player_key: PlayerKey,
    /// As the player typed it, see `player_name`
    pub name: String,
    /// Separate from the key, which should never be written again
    name_path: PathBuf,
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

        let name_path = folder.join(format!("{name}.name"));
        let name = match fs::read_to_string(&name_path) {
            Ok(name) => name,
            Err(error) if error.kind() == ErrorKind::NotFound => DEFAULT_NAME.to_string(),
            Err(error) => return Err(error),
        };
        Ok(Self {
            player_key,
            name,
            name_path,
        })
    }

    /// What the other players get to see
    pub fn player_name(&self) -> &str {
        match self.name.trim() {
            "" => DEFAULT_NAME,
            name => name,
        }
    }

    pub fn save_name(&self) -> io::Result<()> {
        fs::write(&self.name_path, self.player_name())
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
impl Profile {
    /// A new player, without any files
    pub fn unsaved(name: &str) -> Self {
        Self {
            player_key: PlayerKey::generate(),
            name: name.to_string(),
            name_path: PathBuf::new(),
        }
    }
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

    #[test]
    fn name_is_remembered() {
        let folder = env::temp_dir().join(format!("nat20-profiles-{}", Uuid::new_v4()));
        let load = || Profile::load_from(&folder, "default").unwrap();

        let mut profile = load();
        assert_eq!(profile.player_name(), DEFAULT_NAME);
        for (typed, expected) in [(" Mia ", "Mia"), ("  ", DEFAULT_NAME)] {
            profile.name = typed.to_string();
            profile.save_name().unwrap();
            assert_eq!(load().player_name(), expected);
        }
        assert_eq!(load().player_key, profile.player_key);

        fs::remove_dir_all(&folder).unwrap();
    }
}
