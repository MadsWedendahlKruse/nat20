use uuid::Uuid;

use crate::engine::command::PlayerId;

// What `net` derives from the keys its tests use, so a scenario's creatures belong to
// the players who join there
pub const HOST: PlayerId = PlayerId(Uuid::from_u128(0x9aea_1f3a_e286_5262_82fc_17b0_aa7f_a62f));
pub const GUEST: PlayerId = PlayerId(Uuid::from_u128(0xd413_fe75_0e65_5863_9714_fc24_730c_9732));
