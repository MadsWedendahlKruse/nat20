use std::collections::BTreeSet;

use serde::{Deserialize, Serialize};

use crate::engine::command::PlayerId;

/// Who's playing right now. Kept up to date by the server, and not saved, since it
/// says nothing about the world.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
pub struct Session {
    /// The player whose machine the server is running on. There is none without a
    /// server, e.g. in tests.
    pub host: Option<PlayerId>,
    /// Everyone who's connected, including the host
    pub players: BTreeSet<PlayerId>,
}
