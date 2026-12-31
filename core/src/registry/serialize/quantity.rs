use std::{
    fmt::{Debug, Display},
    str::FromStr,
};

use hecs::{Entity, World};
use serde::{Deserialize, Serialize};
use uom::si::{
    angle::{degree, radian},
    f32::{Angle, Length, Mass, Time, Velocity},
    length::{foot, meter},
    mass::{kilogram, pound},
    time::{hour, minute, second},
    velocity::{foot_per_second, kilometer_per_hour, meter_per_second, mile_per_hour},
};

use crate::{
    components::actions::action::ActionContext,
    registry::serialize::{
        parser::{Evaluable, EvaluationError, FloatExpression, Parser},
        schema::EXPRESSION_VARIABLES_DOC,
    },
};

/// Dimension-specific behavior: which units there are, and how to turn a number in one of
/// them into a uom quantity.
pub trait QuantityDimension: Clone + 'static {
    /// The uom quantity type for this dimension (e.g. `uom::si::f32::Length`).
    type Quantity: Debug + Clone;

    /// Name for the JSON schema of expressions in this dimension.
    const SCHEMA_NAME: &'static str;
    /// Accepted unit names, for the JSON schema documentation.
    const SCHEMA_UNITS: &'static str;

    /// The function that makes a quantity from a number in this unit
    fn parse_unit(unit_name: &str) -> Result<fn(f32) -> Self::Quantity, String>;
}

/// Marker type for lengths
#[derive(Debug, Clone)]
pub struct LengthDim;

impl QuantityDimension for LengthDim {
    type Quantity = Length;

    const SCHEMA_NAME: &'static str = "LengthExpression";
    const SCHEMA_UNITS: &'static str = "`m`/`meter(s)`, `ft`/`foot`/`feet`";

    fn parse_unit(unit_name: &str) -> Result<fn(f32) -> Self::Quantity, String> {
        match unit_name.to_ascii_lowercase().as_str() {
            "m" | "meter" | "meters" => Ok(Length::new::<meter>),
            "ft" | "foot" | "feet" => Ok(Length::new::<foot>),
            other => Err(format!("Unknown length unit: '{}'", other)),
        }
    }
}

#[derive(Debug, Clone)]
pub struct TimeDim;

impl QuantityDimension for TimeDim {
    type Quantity = Time;

    const SCHEMA_NAME: &'static str = "TimeExpression";
    const SCHEMA_UNITS: &'static str = "`s`/`sec`/`second(s)`, `min`/`minute(s)`, `hr`/`hour(s)`";

    fn parse_unit(unit_name: &str) -> Result<fn(f32) -> Self::Quantity, String> {
        match unit_name.to_ascii_lowercase().as_str() {
            "s" | "sec" | "second" | "seconds" => Ok(Time::new::<second>),
            "min" | "minute" | "minutes" => Ok(Time::new::<minute>),
            "hr" | "hour" | "hours" => Ok(Time::new::<hour>),
            other => Err(format!("Unknown time unit: '{}'", other)),
        }
    }
}

#[derive(Debug, Clone)]
pub struct VelocityDim;

impl QuantityDimension for VelocityDim {
    type Quantity = Velocity;

    const SCHEMA_NAME: &'static str = "VelocityExpression";
    const SCHEMA_UNITS: &'static str = "`m/s`, `ft/s`, `km/h`, `mph`";

    fn parse_unit(unit_name: &str) -> Result<fn(f32) -> Self::Quantity, String> {
        match unit_name.to_ascii_lowercase().as_str() {
            "m/s" | "meter/second" | "meters/second" => Ok(Velocity::new::<meter_per_second>),
            "ft/s" | "foot/second" | "feet/second" => Ok(Velocity::new::<foot_per_second>),
            "km/h" | "kilometer/hour" | "kilometers/hour" => {
                Ok(Velocity::new::<kilometer_per_hour>)
            }
            "mph" | "mile/hour" | "miles/hour" => Ok(Velocity::new::<mile_per_hour>),
            other => Err(format!("Unknown velocity unit: '{}'", other)),
        }
    }
}

#[derive(Debug, Clone)]
pub struct AngleDim;

impl QuantityDimension for AngleDim {
    type Quantity = Angle;

    const SCHEMA_NAME: &'static str = "AngleExpression";
    const SCHEMA_UNITS: &'static str = "`deg`/`degree(s)`, `rad`/`radian(s)`";

    fn parse_unit(unit_name: &str) -> Result<fn(f32) -> Self::Quantity, String> {
        match unit_name.to_ascii_lowercase().as_str() {
            "deg" | "degree" | "degrees" => Ok(Angle::new::<degree>),
            "rad" | "radian" | "radians" => Ok(Angle::new::<radian>),
            other => Err(format!("Unknown angle unit: '{}'", other)),
        }
    }
}

#[derive(Debug, Clone)]
pub struct MassDim;

impl QuantityDimension for MassDim {
    type Quantity = uom::si::f32::Mass;

    const SCHEMA_NAME: &'static str = "MassExpression";
    const SCHEMA_UNITS: &'static str = "`kg`/`kilogram(s)`, `lb`/`pound(s)`";

    fn parse_unit(unit_name: &str) -> Result<fn(f32) -> Self::Quantity, String> {
        match unit_name.to_ascii_lowercase().as_str() {
            "kg" | "kilogram" | "kilograms" => Ok(Mass::new::<kilogram>),
            "lb" | "pound" | "pounds" => Ok(Mass::new::<pound>),
            other => Err(format!("Unknown mass unit: '{}'", other)),
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(try_from = "String", into = "String")]
pub struct QuantityExpressionDefinition<D: QuantityDimension> {
    pub raw: String,
    #[serde(skip)]
    pub expression: FloatExpression,
    #[serde(skip)]
    unit: fn(f32) -> D::Quantity,
}

impl<D: QuantityDimension> schemars::JsonSchema for QuantityExpressionDefinition<D> {
    fn schema_name() -> std::borrow::Cow<'static, str> {
        std::borrow::Cow::Borrowed(D::SCHEMA_NAME)
    }

    fn inline_schema() -> bool {
        true
    }

    fn json_schema(_: &mut schemars::SchemaGenerator) -> schemars::Schema {
        schemars::json_schema!({
            "type": "string",
            "description": format!(
                "`<expression> <unit>` (e.g. `10 + spell_level ft` or `7.5 ft` for a length) \
                 where the unit is one of {}. {}",
                D::SCHEMA_UNITS, EXPRESSION_VARIABLES_DOC),
        })
    }
}

impl<D: QuantityDimension> FromStr for QuantityExpressionDefinition<D> {
    type Err = String;

    fn from_str(input: &str) -> Result<Self, Self::Err> {
        let trimmed = input.trim();

        // Split on last space: "<expression> <unit>"
        let (expr_str, unit_str) = trimmed
            .rsplit_once(' ')
            .ok_or_else(|| format!("Expected '<expr> <unit>', got '{}'", trimmed))?;

        let mut parser = Parser::new(expr_str.trim());
        let expression = parser.parse_numeric_expression()?;

        Ok(QuantityExpressionDefinition {
            raw: trimmed.to_string(),
            expression,
            unit: D::parse_unit(unit_str)?,
        })
    }
}

impl<D: QuantityDimension> TryFrom<String> for QuantityExpressionDefinition<D> {
    type Error = String;

    fn try_from(value: String) -> Result<Self, Self::Error> {
        value.parse()
    }
}

impl<D: QuantityDimension> From<QuantityExpressionDefinition<D>> for String {
    fn from(spec: QuantityExpressionDefinition<D>) -> Self {
        spec.raw
    }
}

impl<D: QuantityDimension> Display for QuantityExpressionDefinition<D> {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "{}", self.raw)
    }
}

impl<D: QuantityDimension> Evaluable for QuantityExpressionDefinition<D> {
    type Output = D::Quantity;

    fn evaluate(
        &self,
        world: &World,
        entity: Entity,
        action_context: &ActionContext,
    ) -> Result<D::Quantity, EvaluationError> {
        self.expression
            .evaluate(world, entity, action_context)
            .map(self.unit)
    }
}

impl<D: QuantityDimension> QuantityExpressionDefinition<D> {
    pub fn evaluate_constant(&self) -> Result<D::Quantity, EvaluationError> {
        self.expression.evaluate_constant().map(self.unit)
    }
}

pub type LengthExpressionDefinition = QuantityExpressionDefinition<LengthDim>;
pub type TimeExpressionDefinition = QuantityExpressionDefinition<TimeDim>;
pub type VelocityExpressionDefinition = QuantityExpressionDefinition<VelocityDim>;
pub type AngleExpressionDefinition = QuantityExpressionDefinition<AngleDim>;
pub type MassExpressionDefinition = QuantityExpressionDefinition<MassDim>;

#[cfg(test)]
mod tests {
    use crate::components::{
        class::ClassAndSubclass,
        id::{ClassId, SpellId},
        spells::spellbook::SpellSource,
    };

    use super::*;

    #[test]
    fn length_expression_parsing() {
        let expr_str = "10 + spell_level ft";
        let expr: LengthExpressionDefinition = expr_str.parse().unwrap();

        assert_eq!(expr.raw, expr_str);
    }

    #[test]
    fn length_expression_evaluation() {
        let expr_str = "10 + spell_level ft";
        let expr: LengthExpressionDefinition = expr_str.parse().unwrap();

        let mut world = World::new();
        let entity = world.spawn(());

        let action_context = ActionContext::spell(
            SpellId::new("nat20_core", "spell.test"),
            SpellSource::Class(ClassAndSubclass {
                class: ClassId::new("nat20_core", "class.wizard"),
                subclass: None,
            }),
            5,
        );

        let length = expr.evaluate(&world, entity, &action_context).unwrap();

        assert_eq!(length.get::<foot>(), 15.0);
    }

    #[test]
    fn time_expression_parsing() {
        let expr_str = "2 * spell_level minutes";
        let expr: QuantityExpressionDefinition<TimeDim> = expr_str.parse().unwrap();

        assert_eq!(expr.raw, expr_str);
    }

    #[test]
    fn time_expression_evaluation() {
        let expr_str = "2 * spell_level minutes";
        let expr: QuantityExpressionDefinition<TimeDim> = expr_str.parse().unwrap();

        let mut world = World::new();
        let entity = world.spawn(());

        let action_context = ActionContext::spell(
            SpellId::new("nat20_core", "spell.test"),
            SpellSource::Class(ClassAndSubclass {
                class: ClassId::new("nat20_core", "class.wizard"),
                subclass: None,
            }),
            3,
        );

        let time = expr.evaluate(&world, entity, &action_context).unwrap();

        assert_eq!(time.get::<minute>(), 6.0);
    }

    #[test]
    fn quantities_can_have_decimals() {
        for (expression, expected) in [("1.5 seconds", 1.5), ("1 / 2 min", 30.0)] {
            let time = expression
                .parse::<TimeExpressionDefinition>()
                .unwrap()
                .evaluate_constant()
                .unwrap();
            assert_eq!(time.get::<second>(), expected, "{expression}");
        }
    }

    #[test]
    fn unknown_units_are_rejected() {
        let error = "15 fet".parse::<LengthExpressionDefinition>().unwrap_err();
        assert_eq!(error, "Unknown length unit: 'fet'");
    }

    #[test]
    fn mass_expression_parsing() {
        let expr_str = "5 + spell_level kg";
        let expr: MassExpressionDefinition = expr_str.parse().unwrap();

        assert_eq!(expr.raw, expr_str);
    }

    #[test]
    fn mass_expression_evaluation() {
        let expr_str = "5 + spell_level kg";
        let expr: MassExpressionDefinition = expr_str.parse().unwrap();

        let mut world = World::new();
        let entity = world.spawn(());

        let action_context = ActionContext::spell(
            SpellId::new("nat20_core", "spell.test"),
            SpellSource::Class(ClassAndSubclass {
                class: ClassId::new("nat20_core", "class.wizard"),
                subclass: None,
            }),
            4,
        );

        let mass = expr.evaluate(&world, entity, &action_context).unwrap();

        assert_eq!(mass.get::<kilogram>(), 9.0);
    }
}
