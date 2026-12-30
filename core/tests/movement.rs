use nat20_core::{registry::registry::rules, test_utils::scenario::Scenario};
use rstest::rstest;
use uom::si::velocity::meter_per_second;

const DASH: &str = "effect.dash";
const HALF_SPEED: &str = "effect.spell.spirit_guardians";
const TEN_FEET_LESS: &str = "effect.spell.ray_of_frost";

/// How much faster more movement makes them is up to the rules, but being slowed down is
/// always proportional
#[rstest]
#[case::normal(&[], 1.0, 1.0)]
#[case::dashing(&[DASH], 2.0, 1.0)]
#[case::dashing_twice(&[DASH, DASH], 3.0, 1.0)]
#[case::slowed(&[HALF_SPEED], 1.0, 0.5)]
#[case::dashing_while_slowed(&[DASH, HALF_SPEED], 2.0, 0.5)]
#[case::flat_penalty(&[TEN_FEET_LESS], 1.0, 20.0 / 30.0)]
#[case::dashing_with_flat_penalty(&[DASH, TEN_FEET_LESS], 2.0, 20.0 / 30.0)]
fn walking_speed_follows_the_movement(
    #[case] effects: &[&str],
    #[case] bonus: f32,
    #[case] penalty: f32,
) {
    const DELTA_TIME: f32 = 0.1;

    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .position([0.0, 0.0, 0.0], true)
        .spawn();
    let movement = scenario.probe("fighter").movement_speed() * bonus;
    let walking_speed = rules().walking_speed.with_movement(movement) * penalty;
    for effect in effects {
        scenario.probe("fighter").apply_effect(*effect);
    }

    scenario
        .probe("fighter")
        .try_move_to([20.0, 0.0, 0.0])
        .unwrap();
    // The first one only gets them to the start of the path
    scenario.update(DELTA_TIME);
    let start = scenario.position("fighter");
    scenario.update(DELTA_TIME);

    let distance = (scenario.position("fighter") - start).norm();
    let expected = walking_speed.get::<meter_per_second>() * DELTA_TIME;
    assert!(
        (distance - expected).abs() < 0.001,
        "Expected {expected} m, but they walked {distance} m"
    );
}
