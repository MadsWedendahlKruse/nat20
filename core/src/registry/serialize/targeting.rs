use std::{
    collections::{HashMap, HashSet},
    fmt::Display,
    str::FromStr,
    sync::{Arc, LazyLock},
};

use hecs::{Entity, World};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use uom::si::{
    f32::{Length, Velocity},
    length::meter,
    velocity::meter_per_second,
};

use crate::{
    components::{
        actions::{
            action::{ActionContext, TargetingFunction},
            targeting::{
                AreaFilter, AreaShape, EntityFilter, LineOfSight, LineOfSightExtentTemplate,
                LineOfSightTrajectory, TargetingContext, TargetingKind, TargetingRange,
            },
        },
        faction::Attitude,
        health::life_state::LifeState,
        species::{CreatureSize, CreatureType},
    },
    registry::serialize::{
        parser::{Evaluable, EvaluationError, IntExpression, Parser},
        quantity::{
            AngleExpressionDefinition, LengthExpressionDefinition, VelocityExpressionDefinition,
        },
        schema::{EXPRESSION_VARIABLES_DOC, impl_string_schema},
        variables::{PARSER_VARIABLES, VariableMap},
    },
    systems,
};

static TARGETING_DEFAULTS: LazyLock<HashMap<String, Arc<TargetingFunction>>> =
    LazyLock::new(|| {
        HashMap::from([
            (
                "attack_context".to_string(),
                Arc::new(
                    |world: &World, entity: Entity, action_context: &ActionContext| {
                        let range =
                            systems::loadout::attack_targeting_range(world, entity, action_context);

                        let trajectory = if range.is_melee() {
                            LineOfSightTrajectory::Ray
                        } else {
                            LineOfSightTrajectory::Parabola {
                                // TODO: Default arrow speed?
                                launch_velocity: Velocity::new::<meter_per_second>(50.0),
                            }
                        };

                        TargetingContext {
                            kind: TargetingKind::Single,
                            range,
                            line_of_sight: LineOfSight {
                                trajectory,
                                extent: LineOfSightExtentTemplate::Point,
                            },
                            allowed_entities: vec![EntityFilter::not_dead(), EntityFilter::NotSelf],
                        }
                    },
                ) as Arc<TargetingFunction>,
            ),
            (
                "self".to_string(),
                Arc::new(|_: &World, _: Entity, _: &ActionContext| TargetingContext::self_target())
                    as Arc<TargetingFunction>,
            ),
        ])
    });

#[derive(Clone, Serialize, Deserialize, JsonSchema)]
#[serde(untagged)]
pub enum TargetingDefinition {
    Default(String),
    Custom(TargetingContextDefinition),
}

impl TargetingDefinition {
    pub fn is_area(&self) -> bool {
        matches!(
            self,
            TargetingDefinition::Custom(custom)
                if matches!(custom.kind, TargetingKindDefinition::Area { .. })
        )
    }
}

impl TargetingDefinition {
    pub fn function(&self) -> Arc<TargetingFunction> {
        match self {
            TargetingDefinition::Default(name) => {
                if let Some(function) = TARGETING_DEFAULTS.get(name) {
                    function.clone()
                } else {
                    panic!("Unknown TargetingDefinition default: {}", name);
                }
            }
            TargetingDefinition::Custom(definition) => definition.function(),
        }
    }

    pub fn is_self_target(&self) -> bool {
        match self {
            TargetingDefinition::Default(name) => name == "self",
            TargetingDefinition::Custom(definition) => {
                matches!(definition.kind, TargetingKindDefinition::SelfTarget)
            }
        }
    }
}

// TODO: Should this live somewhere else?
#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(try_from = "String", into = "String")]
pub struct IntExpressionDefinition {
    pub raw: String,
    pub expression: IntExpression,
}

impl Evaluable for IntExpressionDefinition {
    type Output = i32;

    fn evaluate(
        &self,
        world: &World,
        entity: Entity,
        context: &ActionContext,
        variables: &VariableMap,
    ) -> Result<i32, EvaluationError> {
        self.expression.evaluate(world, entity, context, variables)
    }
}

impl FromStr for IntExpressionDefinition {
    type Err = String;

    fn from_str(input: &str) -> Result<Self, Self::Err> {
        let mut parser = Parser::new(input);
        let expression = parser.parse_int_expression()?;
        Ok(IntExpressionDefinition {
            raw: input.to_string(),
            expression,
        })
    }
}

impl TryFrom<String> for IntExpressionDefinition {
    type Error = String;

    fn try_from(value: String) -> Result<Self, Self::Error> {
        value.parse()
    }
}

impl From<IntExpressionDefinition> for String {
    fn from(spec: IntExpressionDefinition) -> Self {
        spec.raw
    }
}

impl Display for IntExpressionDefinition {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "{}", self.raw)
    }
}

impl_string_schema!(
    IntExpressionDefinition,
    "IntExpression",
    "description": format!("Integer expression. {}", EXPRESSION_VARIABLES_DOC),
    "examples": ["1", "2 + spell_level"]
);

#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum AreaShapeDefinition {
    Sphere {
        radius: LengthExpressionDefinition,
    },
    Cone {
        angle: AngleExpressionDefinition,
        length: LengthExpressionDefinition,
    },
    Cube {
        side: LengthExpressionDefinition,
    },
    Cylinder {
        radius: LengthExpressionDefinition,
        height: LengthExpressionDefinition,
    },
    Line {
        length: LengthExpressionDefinition,
        width: LengthExpressionDefinition,
    },
    Emmanation {
        radius: LengthExpressionDefinition,
    },
    Actor,
}

impl Evaluable for AreaShapeDefinition {
    type Output = AreaShape;

    fn evaluate(
        &self,
        world: &World,
        entity: Entity,
        context: &ActionContext,
        variables: &VariableMap,
    ) -> Result<AreaShape, EvaluationError> {
        match self {
            AreaShapeDefinition::Cone {
                angle,
                length: radius,
            } => Ok(AreaShape::Cone {
                angle: angle.evaluate(world, entity, context, variables)?,
                length: radius.evaluate(world, entity, context, variables)?,
            }),
            AreaShapeDefinition::Sphere { radius } => Ok(AreaShape::Sphere {
                radius: radius.evaluate(world, entity, context, variables)?,
            }),
            AreaShapeDefinition::Cube { side } => Ok(AreaShape::Cube {
                side_length: side.evaluate(world, entity, context, variables)?,
            }),
            AreaShapeDefinition::Cylinder { radius, height } => Ok(AreaShape::Cylinder {
                radius: radius.evaluate(world, entity, context, variables)?,
                height: height.evaluate(world, entity, context, variables)?,
            }),
            AreaShapeDefinition::Line { length, width } => Ok(AreaShape::Line {
                length: length.evaluate(world, entity, context, variables)?,
                width: width.evaluate(world, entity, context, variables)?,
            }),
            AreaShapeDefinition::Emmanation { radius } => Ok(AreaShape::Emmanation {
                radius: radius.evaluate(world, entity, context, variables)?,
            }),
            AreaShapeDefinition::Actor => {
                let Some(actor_shape) = systems::geometry::get_shape(world, entity) else {
                    return Err(EvaluationError::Other(
                        "Actor does not have a shape, cannot use 'actor' area shape".to_string(),
                    ));
                };
                let Some(capsule) = actor_shape.shape.as_capsule() else {
                    return Err(EvaluationError::Other(
                        "Actor shape is not a capsule, cannot use 'actor' area shape".to_string(),
                    ));
                };
                Ok(AreaShape::Capsule {
                    half_height: Length::new::<meter>(capsule.half_height()),
                    radius: Length::new::<meter>(capsule.radius),
                })
            }
        }
    }
}

#[derive(Clone, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum TargetingKindDefinition {
    SelfTarget,
    Single,
    Multiple {
        max_targets: IntExpressionDefinition,
        allow_duplicates: bool,
    },
    Area {
        shape: AreaShapeDefinition,
        fixed_on_actor: bool,
        #[serde(default)]
        filters: Vec<AreaFilterDefinition>,
    },
}

impl Evaluable for TargetingKindDefinition {
    type Output = TargetingKind;

    fn evaluate(
        &self,
        world: &World,
        entity: Entity,
        context: &ActionContext,
        variables: &VariableMap,
    ) -> Result<TargetingKind, EvaluationError> {
        match self {
            TargetingKindDefinition::SelfTarget => Ok(TargetingKind::SelfTarget),
            TargetingKindDefinition::Single => Ok(TargetingKind::Single),
            TargetingKindDefinition::Multiple {
                max_targets,
                allow_duplicates,
            } => {
                let value = max_targets
                    .expression
                    .evaluate(world, entity, context, variables)?;

                Ok(TargetingKind::Multiple {
                    max_targets: value.max(0) as usize,
                    allow_duplicates: *allow_duplicates,
                })
            }
            TargetingKindDefinition::Area {
                shape,
                fixed_on_actor,
                filters,
            } => Ok(TargetingKind::Area {
                shape: shape.evaluate(world, entity, context, variables)?,
                fixed_on_actor: *fixed_on_actor,
                filters: filters.iter().map(|f| f.clone().into()).collect(),
            }),
        }
    }
}

// TODO: This looks pretty weird in JSON format, see "Hold Person"
#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
#[serde(untagged)]
pub enum EntityFilterDefinition {
    Tags {
        tag: EntityFilterTag,
    },
    LifeState {
        life_states: HashSet<LifeState>,
        #[serde(default)]
        invert: bool,
    },
    CreatureType {
        creature_types: HashSet<CreatureType>,
        #[serde(default)]
        invert: bool,
    },
    Size {
        sizes: HashSet<CreatureSize>,
        #[serde(default)]
        invert: bool,
    },
    Attitude {
        attitudes: HashSet<Attitude>,
        #[serde(default)]
        invert: bool,
    },
}

#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum EntityFilterTag {
    All,
    Characters,
    Monsters,
    Creatures,
    NotSelf,
    WorldItems,
}

impl From<EntityFilterDefinition> for EntityFilter {
    fn from(value: EntityFilterDefinition) -> Self {
        match value {
            EntityFilterDefinition::Tags { tag } => match tag {
                EntityFilterTag::All => EntityFilter::All,
                EntityFilterTag::Characters => EntityFilter::Characters,
                EntityFilterTag::Monsters => EntityFilter::Monsters,
                EntityFilterTag::Creatures => EntityFilter::Creatures,
                EntityFilterTag::NotSelf => EntityFilter::NotSelf,
                EntityFilterTag::WorldItems => EntityFilter::WorldItems,
            },

            EntityFilterDefinition::LifeState {
                life_states,
                invert,
            } => {
                if invert {
                    EntityFilter::NotLifeStates(life_states.clone())
                } else {
                    EntityFilter::LifeStates(life_states.clone())
                }
            }

            EntityFilterDefinition::CreatureType {
                creature_types,
                invert,
            } => {
                if invert {
                    EntityFilter::NotCreatureTypes(creature_types.clone())
                } else {
                    EntityFilter::CreatureTypes(creature_types.clone())
                }
            }

            EntityFilterDefinition::Size { sizes, invert } => {
                if invert {
                    EntityFilter::NotSizes(sizes.clone())
                } else {
                    EntityFilter::Sizes(sizes.clone())
                }
            }

            EntityFilterDefinition::Attitude { attitudes, invert } => {
                if invert {
                    EntityFilter::NotAttitudes(attitudes.clone())
                } else {
                    EntityFilter::Attitudes(attitudes.clone())
                }
            }
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum AreaFilterDefinition {
    Unoccupied,
    Walkable,
}

impl From<AreaFilterDefinition> for AreaFilter {
    fn from(value: AreaFilterDefinition) -> Self {
        match value {
            AreaFilterDefinition::Unoccupied => AreaFilter::Unoccupied,
            AreaFilterDefinition::Walkable => AreaFilter::Walkable,
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum LineOfSightTrajectoryDefinition {
    Ignore,
    Ray,
    Parabola {
        launch_velocity: VelocityExpressionDefinition,
    },
}

impl Evaluable for LineOfSightTrajectoryDefinition {
    type Output = LineOfSightTrajectory;

    fn evaluate(
        &self,
        world: &World,
        entity: Entity,
        context: &ActionContext,
        variables: &VariableMap,
    ) -> Result<LineOfSightTrajectory, EvaluationError> {
        match self {
            LineOfSightTrajectoryDefinition::Ignore => Ok(LineOfSightTrajectory::Ignore),
            LineOfSightTrajectoryDefinition::Ray => Ok(LineOfSightTrajectory::Ray),
            LineOfSightTrajectoryDefinition::Parabola { launch_velocity } => {
                Ok(LineOfSightTrajectory::Parabola {
                    launch_velocity: launch_velocity.evaluate(world, entity, context, variables)?,
                })
            }
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, Default, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum LineOfSightExtentTemplateDefinition {
    #[default]
    Point,
    Shape {
        shape: AreaShapeDefinition,
        fixed_on_actor: bool,
    },
}

impl Evaluable for LineOfSightExtentTemplateDefinition {
    type Output = LineOfSightExtentTemplate;

    fn evaluate(
        &self,
        world: &World,
        entity: Entity,
        context: &ActionContext,
        variables: &VariableMap,
    ) -> Result<LineOfSightExtentTemplate, EvaluationError> {
        match self {
            LineOfSightExtentTemplateDefinition::Point => Ok(LineOfSightExtentTemplate::Point),
            LineOfSightExtentTemplateDefinition::Shape {
                shape,
                fixed_on_actor,
            } => Ok(LineOfSightExtentTemplate::Shape {
                shape: shape.evaluate(world, entity, context, variables)?,
                fixed_on_actor: *fixed_on_actor,
            }),
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
pub struct LineOfSightDefinition {
    pub trajectory: LineOfSightTrajectoryDefinition,
    #[serde(default)]
    pub extent: LineOfSightExtentTemplateDefinition,
}

impl Evaluable for LineOfSightDefinition {
    type Output = LineOfSight;

    fn evaluate(
        &self,
        world: &World,
        entity: Entity,
        context: &ActionContext,
        variables: &VariableMap,
    ) -> Result<LineOfSight, EvaluationError> {
        Ok(LineOfSight {
            trajectory: self
                .trajectory
                .evaluate(world, entity, context, variables)?,
            extent: self.extent.evaluate(world, entity, context, variables)?,
        })
    }
}

#[derive(Clone, Serialize, Deserialize, JsonSchema)]
pub struct TargetingContextDefinition {
    pub kind: TargetingKindDefinition,
    pub range: LengthExpressionDefinition,
    pub line_of_sight: LineOfSightDefinition,
    pub allowed_targets: Vec<EntityFilterDefinition>,
}

impl TargetingContextDefinition {
    pub fn function(&self) -> Arc<TargetingFunction> {
        Arc::new({
            let definition = self.clone();
            move |world: &World, entity: Entity, action_context: &ActionContext| {
                let range = definition
                    .range
                    .evaluate(world, entity, action_context, &PARSER_VARIABLES)
                    .unwrap();
                let range = TargetingRange::new::<meter>(range.get::<meter>());

                TargetingContext {
                    kind: definition
                        .kind
                        .evaluate(world, entity, action_context, &PARSER_VARIABLES)
                        .unwrap(),
                    range,
                    line_of_sight: definition
                        .line_of_sight
                        .evaluate(world, entity, action_context, &PARSER_VARIABLES)
                        .unwrap(),
                    allowed_entities: definition
                        .allowed_targets
                        .iter()
                        .map(|entity_filter| entity_filter.clone().into())
                        .collect(),
                }
            }
        })
    }
}
