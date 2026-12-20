use hecs::World;
use serde::Serialize;
use serde_json::{Value, json};

use crate::{engine::engine_state::EngineState, persistence::world::SavedComponentKey};

/// Compares everything that's replicated
#[track_caller]
pub fn assert_replica_matches(replica: &EngineState, original: &EngineState) {
    assert_same("world", &world(&replica.world), &world(&original.world));
    assert_same(
        "encounters",
        &value(&replica.encounters),
        &value(&original.encounters),
    );
    assert_same(
        "prompts",
        &value(&replica.prompts),
        &value(&original.prompts),
    );
    assert_same(
        "events",
        &value(&replica.event_log.events),
        &value(&original.event_log.events),
    );
    assert_eq!(replica.session, original.session);
    assert_eq!(
        replica.entity_census.departed(),
        original.entity_census.departed()
    );
}

fn world(world: &World) -> Value {
    let mut entities: Vec<_> = world.iter().collect();
    entities.sort_by_key(|entity| entity.entity());
    entities
        .into_iter()
        .map(|entity| {
            let components: Vec<_> = SavedComponentKey::ALL
                .iter()
                .filter_map(|key| key.get(entity))
                .map(|component| value(&component))
                .collect();
            json!([entity.entity().to_bits().get(), components])
        })
        .collect()
}

/// Points at what's different, since the values are far too big to read
#[track_caller]
fn assert_same(path: &str, actual: &Value, expected: &Value) {
    match (actual, expected) {
        (Value::Array(a), Value::Array(b)) if a.len() == b.len() => {
            for (i, (a, b)) in a.iter().zip(b).enumerate() {
                assert_same(&format!("{path}[{i}]"), a, b);
            }
        }
        (Value::Object(a), Value::Object(b)) if a.keys().eq(b.keys()) => {
            for (key, a) in a {
                assert_same(&format!("{path}.{key}"), a, &b[key]);
            }
        }
        _ => assert_eq!(actual, expected, "at {path}"),
    }
}

/// Sets have a random order, so arrays are compared without it
fn value(value: &impl Serialize) -> Value {
    fn sort(value: &mut Value) {
        match value {
            Value::Array(values) => {
                values.iter_mut().for_each(sort);
                values.sort_by_key(Value::to_string);
            }
            Value::Object(map) => map.values_mut().for_each(sort),
            _ => {}
        }
    }
    let mut value = serde_json::to_value(value).unwrap();
    sort(&mut value);
    value
}
