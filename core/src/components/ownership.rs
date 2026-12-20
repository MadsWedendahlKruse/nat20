use serde::{Deserialize, Serialize};

use crate::engine::command::PlayerId;

/// The player a creature belongs to. That doesn't mean they're in control of it
/// right now, see `systems::control::controller`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct OwnedBy(pub PlayerId);
