use nat20_core::engine::{
    engine_state::EngineState,
    geometry::{WorldGeometry, WorldGeometrySource},
};

/// A private `EngineState` for windows that draft or preview creatures, so nothing
/// touches the real world until a command is sent
// TODO: Seems pretty scuffed to construct an entire new EngineState here?
pub fn scratch_engine_state() -> EngineState {
    EngineState::new(
        WorldGeometry::try_from(WorldGeometrySource::Cached {
            identifier: "test_terrain".to_string(),
        })
        .unwrap(),
    )
}
