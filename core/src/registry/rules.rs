use std::{collections::HashMap, path::Path};

use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use uom::si::{
    f32::{Length, Velocity},
    ratio::ratio,
};

use crate::{
    components::{
        id::{ActionId, FactionId},
        level::ChallengeRating,
        resource::ResourceAmountMap,
    },
    registry::{
        registry::{self, RegistryError},
        serialize::{
            quantity::{LengthExpressionDefinition, VelocityExpressionDefinition},
            schema::impl_schema_via,
        },
    },
};

#[derive(Debug, Clone, Deserialize, JsonSchema)]
pub struct Rules {
    /// The actions which are available to all creatures by default, and which
    /// don't require any special conditions to be used. Usually something like
    /// Dash or Disengage
    pub default_actions: Vec<ActionId>,
    /// The underlying actions which are actually performed when making an attack,
    /// i.e. melee_attack, ranged_attack, unarmed_attack, etc.
    /// These are granted to all creatures with a `Loadout`.
    pub loadout_attack_actions: Vec<ActionId>,
    /// Granted to all creatures with an `Inventory`, e.g. picking up items
    pub inventory_actions: Vec<ActionId>,
    /// The default faction assigned to all (player) characters.
    pub default_character_faction: FactionId,
    /// The default resources available to all creatures.
    pub default_resources: ResourceAmountMap,
    /// The amount of experience required to reach each character level.
    pub experience_per_level: HashMap<u8, u32>,
    /// The amount of experience awarded for defeating a creature of a given challenge
    /// rating.
    pub experience_by_challenge_rating: HashMap<ChallengeRating, u32>,
    /// Who receives the experience for defeating a creature, and how it's split
    pub experience_distribution: ExperienceDistribution,
    /// Whether a player's turn ends by itself if their character can't take actions,
    /// e.g. because they're Incapacitated. If not they have to end it themselves, which
    /// lets them move if they still can. At 0 HP the turn always ends by itself.
    pub auto_end_turn: bool,
    /// How fast creatures walk. Only changes how it looks in combat, but out of combat
    /// it's also how far they get each turn.
    pub walking_speed: WalkingSpeed,
}

#[derive(Debug, Clone, Deserialize, JsonSchema)]
pub struct WalkingSpeedDefinition {
    /// The creature everyone else's speed is based on
    pub reference: WalkingSpeedReference,
    /// How much more or less movement than the reference changes the speed. At 0 everyone
    /// walks at the same speed, at 1 someone with twice the movement walks twice as fast,
    /// and at 0.5 they walk 1.4 times as fast. Being slowed down isn't affected by it: at
    /// half Speed a creature always walks half as fast as it normally would.
    pub exponent: f32,
}

#[derive(Debug, Clone, Deserialize, JsonSchema)]
pub struct WalkingSpeedReference {
    /// How far it can move in a turn, usually "30 ft"
    pub movement: LengthExpressionDefinition,
    /// How fast it walks
    pub speed: VelocityExpressionDefinition,
}

#[derive(Debug, Clone, Deserialize)]
#[serde(try_from = "WalkingSpeedDefinition")]
pub struct WalkingSpeed {
    reference_movement: Length,
    reference_speed: Velocity,
    exponent: f32,
}

impl_schema_via!(WalkingSpeed, WalkingSpeedDefinition);

impl WalkingSpeed {
    /// The speed of a creature that can move this far in a turn, if nothing slows it down
    pub fn with_movement(&self, movement: Length) -> Velocity {
        self.reference_speed
            * (movement / self.reference_movement)
                .get::<ratio>()
                .powf(self.exponent)
    }
}

impl TryFrom<WalkingSpeedDefinition> for WalkingSpeed {
    type Error = String;

    fn try_from(definition: WalkingSpeedDefinition) -> Result<Self, Self::Error> {
        let reference_movement = definition
            .reference
            .movement
            .evaluate_constant()
            .map_err(|error| format!("Invalid walking speed movement: {error}"))?;
        let reference_speed = definition
            .reference
            .speed
            .evaluate_constant()
            .map_err(|error| format!("Invalid walking speed: {error}"))?;
        let exponent = definition.exponent;

        if reference_movement.value <= 0.0 || reference_speed.value <= 0.0 || exponent < 0.0 {
            return Err(format!(
                "The walking speed needs a positive reference movement and speed, and an \
                 exponent of at least 0: {definition:?}"
            ));
        }
        Ok(Self {
            reference_movement,
            reference_speed,
            exponent,
        })
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
pub struct ExperienceDistribution {
    pub recipients: ExperienceRecipients,
    pub split: ExperienceSplit,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum ExperienceRecipients {
    /// Every character in the party
    Party,
    /// The characters participating in the defeated creature's encounter, or the
    /// party if it wasn't in one
    EncounterParticipants,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum ExperienceSplit {
    /// The experience is divided evenly between the recipients, rounding down
    Divided,
    /// Every recipient gets the full amount
    Full,
}

impl Rules {
    pub fn load(path: &Path, errors: &mut Vec<RegistryError>) -> Option<Self> {
        match registry::load_file(path) {
            Ok(rules) => Some(rules),
            Err(error) => {
                error.clone().push_into(errors);
                None
            }
        }
    }

    pub fn max_level(&self) -> u8 {
        self.experience_per_level.keys().cloned().max().unwrap_or(0)
    }

    pub fn max_challenge_rating(&self) -> ChallengeRating {
        self.experience_by_challenge_rating
            .keys()
            .cloned()
            .max()
            .unwrap_or(ChallengeRating::Full(0))
    }
}

#[cfg(test)]
mod tests {
    use rstest::rstest;
    use uom::si::{length::foot, velocity::foot_per_second};

    use super::*;

    fn walking_speed(speed: &str, exponent: f32) -> Result<WalkingSpeed, serde_json::Error> {
        serde_json::from_value(serde_json::json!({
            "reference": { "movement": "30 ft", "speed": speed },
            "exponent": exponent
        }))
    }

    #[rstest]
    #[case::constant(0.0, 60.0, 15.0)]
    #[case::linear(1.0, 60.0, 30.0)]
    #[case::linear_slowed(1.0, 15.0, 7.5)]
    #[case::square_root(0.5, 120.0, 30.0)]
    #[case::unable_to_move(0.5, 0.0, 0.0)]
    fn speed_scales_with_movement(
        #[case] exponent: f32,
        #[case] movement: f32,
        #[case] expected: f32,
    ) {
        let speed = walking_speed("15 ft/s", exponent)
            .unwrap()
            .with_movement(Length::new::<foot>(movement))
            .get::<foot_per_second>();
        assert!((speed - expected).abs() < 0.001, "{speed} != {expected}");
    }

    #[rstest]
    #[case::standing_still("0 ft/s", 0.5)]
    #[case::faster_when_slowed("15 ft/s", -0.5)]
    fn invalid_walking_speeds_are_rejected(#[case] speed: &str, #[case] exponent: f32) {
        assert!(walking_speed(speed, exponent).is_err());
    }
}
