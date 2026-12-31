use std::{any::type_name, str::FromStr};

use hecs::{Entity, World};
use num_traits::{AsPrimitive, Signed};
use strum::Display;

use crate::{
    components::{
        actions::action::ActionContext,
        dice::DiceSet,
        modifier::{FlatModifierMap, ModifierKind, ModifierMap, ModifierSource},
    },
    registry::serialize::variables::Variable,
};

#[derive(Debug, Clone)]
pub enum NumericExpression<T> {
    Literal(T),
    Variable(Variable),
    Add(Box<Self>, Box<Self>),
    Subtract(Box<Self>, Box<Self>),
    Multiply(Box<Self>, Box<Self>),
    Divide(Box<Self>, Box<Self>),
    Negate(Box<Self>),
}

/// Division rounds down like the rules do, e.g. for how cantrips scale
pub type IntExpression = NumericExpression<i32>;
pub type FloatExpression = NumericExpression<f32>;

#[derive(Debug, Clone, Display)]
pub enum EvaluationError {
    #[strum(to_string = "The variable '{0}' can't be used here")]
    NotConstant(Variable),
    #[strum(to_string = "Division by zero")]
    DivisionByZero,
    #[strum(to_string = "{0}")]
    Other(String),
}

pub trait Evaluable {
    type Output;

    fn evaluate(
        &self,
        world: &World,
        entity: Entity,
        action_context: &ActionContext,
    ) -> Result<Self::Output, EvaluationError>;
}

impl<T: Signed + Copy> NumericExpression<T> {
    /// Fails if there are any variables in the expression
    pub fn evaluate_constant(&self) -> Result<T, EvaluationError> {
        self.evaluate_with(&|variable| Err(EvaluationError::NotConstant(variable.clone())))
    }

    fn evaluate_with(
        &self,
        value_of: &dyn Fn(&Variable) -> Result<T, EvaluationError>,
    ) -> Result<T, EvaluationError> {
        match self {
            Self::Literal(value) => Ok(*value),
            Self::Variable(variable) => value_of(variable),
            Self::Add(left, right) => {
                Ok(left.evaluate_with(value_of)? + right.evaluate_with(value_of)?)
            }
            Self::Subtract(left, right) => {
                Ok(left.evaluate_with(value_of)? - right.evaluate_with(value_of)?)
            }
            Self::Multiply(left, right) => {
                Ok(left.evaluate_with(value_of)? * right.evaluate_with(value_of)?)
            }
            Self::Divide(left, right) => {
                let denominator = right.evaluate_with(value_of)?;
                if denominator.is_zero() {
                    return Err(EvaluationError::DivisionByZero);
                }
                Ok(left.evaluate_with(value_of)? / denominator)
            }
            Self::Negate(inner) => Ok(-inner.evaluate_with(value_of)?),
        }
    }
}

impl<T> Evaluable for NumericExpression<T>
where
    T: Signed + Copy + 'static,
    i32: AsPrimitive<T>,
{
    type Output = T;

    fn evaluate(
        &self,
        world: &World,
        entity: Entity,
        action_context: &ActionContext,
    ) -> Result<T, EvaluationError> {
        self.evaluate_with(&|variable| Ok(variable.value(world, entity, action_context).as_()))
    }
}

impl IntExpression {
    /// What the value should be attributed to. Only a variable on its own has a source,
    /// anything calculated from one is part of the base.
    fn source(
        &self,
        world: &World,
        entity: Entity,
        action_context: &ActionContext,
    ) -> ModifierSource {
        match self {
            IntExpression::Variable(variable) => variable.source(world, entity, action_context),
            IntExpression::Negate(inner) => inner.source(world, entity, action_context),
            _ => ModifierSource::Base,
        }
    }

    /// The parts of a sum, e.g. `a + (b - 2)` is `a`, `b` and `-2`
    fn addends(&self) -> Vec<IntExpression> {
        let negate = |expression: IntExpression| IntExpression::Negate(Box::new(expression));
        match self {
            IntExpression::Add(left, right) => {
                left.addends().into_iter().chain(right.addends()).collect()
            }
            IntExpression::Subtract(left, right) => left
                .addends()
                .into_iter()
                .chain(right.addends().into_iter().map(negate))
                .collect(),
            IntExpression::Negate(inner) => inner.addends().into_iter().map(negate).collect(),
            other => vec![other.clone()],
        }
    }
}

#[derive(Debug, Clone)]
pub struct DiceExpression {
    pub count_expression: IntExpression,
    pub size_expression: IntExpression,
}

impl Evaluable for DiceExpression {
    type Output = DiceSet;

    fn evaluate(
        &self,
        world: &World,
        entity: Entity,
        action_context: &ActionContext,
    ) -> Result<DiceSet, EvaluationError> {
        let count = self
            .count_expression
            .evaluate(world, entity, action_context)?;
        let size = self
            .size_expression
            .evaluate(world, entity, action_context)?;

        Ok(DiceSet::from_str(format!("{}d{}", count, size).as_str()).unwrap())
    }
}

impl DiceExpression {
    pub fn evaluate_constant(&self) -> Result<DiceSet, EvaluationError> {
        let count = self.count_expression.evaluate_constant()?;
        let size = self.size_expression.evaluate_constant()?;

        Ok(DiceSet::from_str(format!("{}d{}", count, size).as_str()).unwrap())
    }
}

#[derive(Debug, Clone)]
pub enum ModifierExpression {
    Int(IntExpression),
    Dice(DiceExpression),
    Composite(Vec<ModifierExpression>),
}

impl Evaluable for ModifierExpression {
    type Output = ModifierKind;

    fn evaluate(
        &self,
        world: &World,
        entity: Entity,
        action_context: &ActionContext,
    ) -> Result<ModifierKind, EvaluationError> {
        match self {
            ModifierExpression::Int(int_expr) => {
                let value = int_expr.evaluate(world, entity, action_context)?;
                Ok(ModifierKind::Flat(value))
            }
            ModifierExpression::Dice(dice_expr) => {
                let dice_set = dice_expr.evaluate(world, entity, action_context)?;
                Ok(ModifierKind::Dice(dice_set))
            }
            ModifierExpression::Composite(expressions) => {
                let mut modifier_source = ModifierKind::Composite(Vec::new());
                for expr in expressions {
                    let evaluated = expr.evaluate(world, entity, action_context)?;
                    if let ModifierKind::Composite(ref mut vec) = modifier_source {
                        vec.push(evaluated);
                    }
                }
                Ok(modifier_source)
            }
        }
    }
}

impl ModifierExpression {
    /// Like `evaluate`, but keeps track of where each part comes from, e.g. for
    /// `1d8 + wisdom.modifier` the dice are the base and the rest is from Wisdom
    pub fn evaluate_by_source(
        &self,
        world: &World,
        entity: Entity,
        action_context: &ActionContext,
    ) -> Result<ModifierMap, EvaluationError> {
        let mut modifiers = ModifierMap::default();
        match self {
            ModifierExpression::Int(expression) => {
                let mut flat = FlatModifierMap::default();
                for addend in expression.addends() {
                    flat.add_modifier(
                        addend.source(world, entity, action_context),
                        addend.evaluate(world, entity, action_context)?,
                    );
                }
                for (source, value) in flat.iter() {
                    modifiers.add_modifier(source.clone(), *value);
                }
            }
            ModifierExpression::Dice(expression) => modifiers.add_modifier(
                ModifierSource::Base,
                expression.evaluate(world, entity, action_context)?,
            ),
            ModifierExpression::Composite(expressions) => {
                for expression in expressions {
                    modifiers.add_modifier_map(&expression.evaluate_by_source(
                        world,
                        entity,
                        action_context,
                    )?);
                }
            }
        }
        Ok(modifiers)
    }

    pub fn evaluate_constant(&self) -> Result<ModifierKind, EvaluationError> {
        match self {
            ModifierExpression::Int(int_expr) => {
                let value = int_expr.evaluate_constant()?;
                Ok(ModifierKind::Flat(value))
            }
            ModifierExpression::Dice(dice_expr) => {
                let dice_set = dice_expr.evaluate_constant()?;
                Ok(ModifierKind::Dice(dice_set))
            }
            ModifierExpression::Composite(expressions) => {
                let mut modifier_source = ModifierKind::Composite(Vec::new());
                for expr in expressions {
                    let evaluated = expr.evaluate_constant()?;
                    if let ModifierKind::Composite(ref mut vec) = modifier_source {
                        vec.push(evaluated);
                    }
                }
                Ok(modifier_source)
            }
        }
    }
}

#[derive(Debug)]
pub struct Parser<'a> {
    input: &'a str,
    position: usize,
}

impl<'a> Parser<'a> {
    pub fn new(input: &'a str) -> Self {
        Parser { input, position: 0 }
    }

    fn peek_char(&self) -> Option<char> {
        self.input[self.position..].chars().next()
    }

    fn next_char(&mut self) -> Option<char> {
        if let Some(character) = self.peek_char() {
            self.position += character.len_utf8();
            Some(character)
        } else {
            None
        }
    }

    fn consume_whitespace(&mut self) {
        while matches!(self.peek_char(), Some(character) if character.is_whitespace()) {
            self.next_char();
        }
    }

    fn expect_char(&mut self, expected: char) -> Result<(), String> {
        self.consume_whitespace();
        match self.next_char() {
            Some(character) if character == expected => Ok(()),
            Some(character) => Err(format!("Expected '{}', found '{}'", expected, character)),
            None => Err(format!("Expected '{}', found end of input", expected)),
        }
    }

    fn is_at_end(&self) -> bool {
        self.position >= self.input.len()
    }

    fn parse_identifier(&mut self) -> Result<String, String> {
        self.consume_whitespace();
        let mut identifier = String::new();

        match self.peek_char() {
            Some(character)
                if character.is_ascii_alphabetic() || character == '_' || character == '.' =>
            {
                identifier.push(self.next_char().unwrap());
            }
            _ => return Err("Expected identifier".to_string()),
        }

        while let Some(character) = self.peek_char() {
            if character.is_ascii_alphanumeric() || character == '_' || character == '.' {
                identifier.push(self.next_char().unwrap());
            } else {
                break;
            }
        }

        Ok(identifier)
    }

    fn parse_variable(&mut self) -> Result<Variable, String> {
        self.parse_identifier()?.parse()
    }

    fn parse_number<T: FromStr>(&mut self) -> Result<T, String> {
        self.consume_whitespace();
        let start = self.position;
        while matches!(self.peek_char(), Some(character) if character.is_ascii_digit() || character == '.')
        {
            self.next_char();
        }

        let number = &self.input[start..self.position];
        number
            .parse()
            .map_err(|_| format!("'{}' is not a valid {}", number, type_name::<T>()))
    }

    fn parse_factor<T: FromStr>(&mut self) -> Result<NumericExpression<T>, String> {
        self.consume_whitespace();

        if let Some(character) = self.peek_char() {
            return match character {
                '(' => {
                    self.next_char(); // consume '('
                    let expression = self.parse_expression()?; // still fine: expression handles precedence
                    self.consume_whitespace();
                    self.expect_char(')')?;
                    Ok(expression)
                }
                '-' => {
                    self.next_char(); // consume '-'
                    let inner_expression = self.parse_factor()?;
                    Ok(NumericExpression::Negate(Box::new(inner_expression)))
                }
                character if character.is_ascii_digit() => {
                    let value = self.parse_number()?;
                    Ok(NumericExpression::Literal(value))
                }
                character if character.is_ascii_alphabetic() || character == '_' => {
                    Ok(NumericExpression::Variable(self.parse_variable()?))
                }
                _ => Err(format!("Unexpected character in factor: '{}'", character)),
            };
        }

        Err("Unexpected end of input while parsing factor".to_string())
    }

    /// term := factor (('*' | '/') factor)*
    fn parse_term<T: FromStr>(&mut self) -> Result<NumericExpression<T>, String> {
        let mut expression = self.parse_factor()?;

        loop {
            self.consume_whitespace();
            let operator = match self.peek_char() {
                Some('*') => {
                    self.next_char();
                    '*'
                }
                Some('/') => {
                    self.next_char();
                    '/'
                }
                _ => break,
            };

            let right_expression = self.parse_factor()?;
            expression = match operator {
                '*' => {
                    NumericExpression::Multiply(Box::new(expression), Box::new(right_expression))
                }
                '/' => NumericExpression::Divide(Box::new(expression), Box::new(right_expression)),
                _ => unreachable!(),
            };
        }

        Ok(expression)
    }

    /// expression := term (('+' | '-') term)*
    fn parse_expression<T: FromStr>(&mut self) -> Result<NumericExpression<T>, String> {
        let mut expression = self.parse_term()?;

        loop {
            self.consume_whitespace();
            let operator = match self.peek_char() {
                Some('+') => {
                    self.next_char();
                    '+'
                }
                Some('-') => {
                    self.next_char();
                    '-'
                }
                _ => break,
            };

            let right_expression = self.parse_term()?;
            expression = match operator {
                '+' => NumericExpression::Add(Box::new(expression), Box::new(right_expression)),
                '-' => {
                    NumericExpression::Subtract(Box::new(expression), Box::new(right_expression))
                }
                _ => unreachable!(),
            };
        }

        Ok(expression)
    }

    /// Simple count for dice: either a single literal / variable, or a parenthesized expression.
    fn parse_dice_count(&mut self) -> Result<IntExpression, String> {
        self.consume_whitespace();

        match self.peek_char() {
            Some('(') => {
                // Parenthesized full expression, e.g. "(8 + spell_level - 3)"
                self.next_char(); // consume '('
                let expression = self.parse_expression()?;
                self.consume_whitespace();
                self.expect_char(')')?;
                Ok(expression)
            }
            Some(character) if character.is_ascii_digit() => {
                // Single integer literal
                let value = self.parse_number()?;
                Ok(IntExpression::Literal(value))
            }
            Some(character)
                if character.is_ascii_alphabetic() || character == '_' || character == '.' =>
            {
                // Single variable name
                Ok(IntExpression::Variable(self.parse_variable()?))
            }
            Some(character) => Err(format!(
                "Invalid start of dice count: '{}'. Use a literal, variable, or '(...)'.",
                character
            )),
            None => Err("Unexpected end of input while parsing dice count".to_string()),
        }
    }

    fn parse_dice_size(&mut self) -> Result<IntExpression, String> {
        // TODO: Just do the same as parse_dice_count for now
        self.parse_dice_count()
    }

    /// dice_core := dice_count 'd' dice_size
    fn parse_dice_core(&mut self) -> Result<DiceExpression, String> {
        let count_expression = self.parse_dice_count()?;
        self.expect_char('d')?;
        let size_expression = self.parse_dice_size()?;

        Ok(DiceExpression {
            count_expression,
            size_expression,
        })
    }

    /// dice_expr := dice_core
    pub fn parse_dice_expression(&mut self) -> Result<DiceExpression, String> {
        let dice_expression = self.parse_dice_core()?;

        self.consume_whitespace();
        if !self.is_at_end() {
            return Err("Unexpected characters after dice expression".to_string());
        }

        Ok(dice_expression)
    }

    /// Parses a standalone numeric expression and ensures there is no trailing junk.
    pub fn parse_numeric_expression<T: FromStr>(&mut self) -> Result<NumericExpression<T>, String> {
        let expression = self.parse_expression()?;
        self.consume_whitespace();
        if !self.is_at_end() {
            return Err("Unexpected characters after numeric expression".to_string());
        }
        Ok(expression)
    }

    /// A single term of a modifier expression: either a dice core or an
    /// integer term ('*' and '/' bind tighter than the '+'/'-' between terms).
    fn parse_modifier_term(&mut self, negated: bool) -> Result<ModifierExpression, String> {
        let start = self.position;
        if let Ok(dice_expression) = self.parse_dice_core() {
            if negated {
                return Err(
                    "Subtracting dice is not supported in a modifier expression".to_string()
                );
            }
            return Ok(ModifierExpression::Dice(dice_expression));
        }

        self.position = start;
        let mut expression = self.parse_term()?;
        if negated {
            expression = IntExpression::Negate(Box::new(expression));
        }
        Ok(ModifierExpression::Int(expression))
    }

    /// modifier_expr := modifier_term (('+' | '-') modifier_term)*
    /// modifier_term := dice_core | term
    pub fn parse_modifier_expression(&mut self) -> Result<ModifierExpression, String> {
        let mut terms = vec![self.parse_modifier_term(false)?];

        loop {
            self.consume_whitespace();
            let negated = match self.peek_char() {
                Some('+') => false,
                Some('-') => true,
                _ => break,
            };
            self.next_char(); // consume '+' or '-'
            let term = self.parse_modifier_term(negated)?;

            // Fold adjacent int terms so pure-integer input stays a single Int
            // expression instead of a Composite of flat parts.
            match (terms.last_mut(), term) {
                (Some(ModifierExpression::Int(last)), ModifierExpression::Int(new_expression)) => {
                    let left = std::mem::replace(last, IntExpression::Literal(0));
                    *last = IntExpression::Add(Box::new(left), Box::new(new_expression));
                }
                (_, term) => terms.push(term),
            }
        }

        self.consume_whitespace();
        if !self.is_at_end() {
            return Err("Unexpected characters after modifier expression".to_string());
        }

        if terms.len() == 1 {
            Ok(terms.pop().unwrap())
        } else {
            Ok(ModifierExpression::Composite(terms))
        }
    }
}

#[cfg(test)]
mod tests {
    use crate::{
        components::{
            ability::{Ability, AbilityScore, AbilityScoreMap},
            class::ClassAndSubclass,
            dice::DieSize,
            id::{ClassId, SpellId},
            level::CharacterLevels,
            spells::spellbook::SpellSource,
        },
        registry::serialize::variables::Variable,
    };

    use super::*;

    fn expect_literal(expr: &IntExpression, expected: i32) {
        match expr {
            IntExpression::Literal(value) => assert_eq!(*value, expected),
            other => panic!("Expected literal {}, found {:?}", expected, other),
        }
    }

    fn expect_variable(expr: &IntExpression, expected: Variable) {
        match expr {
            IntExpression::Variable(variable) => assert_eq!(*variable, expected),
            other => panic!("Expected variable {:?}, found {:?}", expected, other),
        }
    }

    #[test]
    fn parses_simple_literal_dice_equation() {
        let mut parser = Parser::new("3d6");
        let dice_expression = parser.parse_dice_expression().expect("failed to parse");

        expect_literal(&dice_expression.count_expression, 3);
        expect_literal(&dice_expression.size_expression, 6);
    }

    #[test]
    fn respects_operator_precedence_in_count_expression() {
        let mut parser = Parser::new("(2 + 3 * 4)d6");
        let dice_expression = parser.parse_dice_expression().expect("failed to parse");

        match &dice_expression.count_expression {
            IntExpression::Add(left, right) => {
                expect_literal(left.as_ref(), 2);
                match right.as_ref() {
                    IntExpression::Multiply(mult_left, mult_right) => {
                        expect_literal(mult_left.as_ref(), 3);
                        expect_literal(mult_right.as_ref(), 4);
                    }
                    other => panic!("Expected multiplication, found {:?}", other),
                }
            }
            other => panic!("Expected addition, found {:?}", other),
        }

        expect_literal(&dice_expression.size_expression, 6);
    }

    #[test]
    fn parses_parenthesized_expressions() {
        let mut parser = Parser::new("(1 + 2) d (3 + 4)");
        let dice_expression = parser.parse_dice_expression().expect("failed to parse");

        match dice_expression.count_expression {
            IntExpression::Add(left, right) => {
                expect_literal(left.as_ref(), 1);
                expect_literal(right.as_ref(), 2);
            }
            other => panic!("Expected addition in count, found {:?}", other),
        }

        match dice_expression.size_expression {
            IntExpression::Add(left, right) => {
                expect_literal(left.as_ref(), 3);
                expect_literal(right.as_ref(), 4);
            }
            other => panic!("Expected addition in size, found {:?}", other),
        }
    }

    #[test]
    fn parses_dice_equation_with_modifier() {
        let mut parser = Parser::new("2d8 + 3");
        let modifier_expression = parser.parse_modifier_expression().expect("failed to parse");

        let terms = match modifier_expression {
            ModifierExpression::Composite(terms) => terms,
            other => panic!("Expected composite, found {:?}", other),
        };
        assert_eq!(terms.len(), 2);

        match &terms[0] {
            ModifierExpression::Dice(dice_expression) => {
                expect_literal(&dice_expression.count_expression, 2);
                expect_literal(&dice_expression.size_expression, 8);
            }
            other => panic!("Expected dice term, found {:?}", other),
        }

        match &terms[1] {
            ModifierExpression::Int(int_expression) => expect_literal(int_expression, 3),
            other => panic!("Expected int term, found {:?}", other),
        }
    }

    #[test]
    fn parses_single_term_modifier_expressions() {
        match Parser::new("1d6").parse_modifier_expression() {
            Ok(ModifierExpression::Dice(_)) => {}
            other => panic!("Expected dice expression, found {:?}", other),
        }

        match Parser::new("spell_level + 2").parse_modifier_expression() {
            Ok(ModifierExpression::Int(_)) => {}
            other => panic!("Expected int expression, found {:?}", other),
        }
    }

    #[test]
    fn parses_negated_flat_modifier_term() {
        let mut parser = Parser::new("1d4 - 1");
        let modifier_expression = parser.parse_modifier_expression().expect("failed to parse");

        let terms = match modifier_expression {
            ModifierExpression::Composite(terms) => terms,
            other => panic!("Expected composite, found {:?}", other),
        };

        match &terms[1] {
            ModifierExpression::Int(IntExpression::Negate(inner)) => {
                expect_literal(inner.as_ref(), 1)
            }
            other => panic!("Expected negated int term, found {:?}", other),
        }
    }

    #[test]
    fn subtracting_dice_error() {
        let result = Parser::new("1d4 - 1d6").parse_modifier_expression();
        assert!(result.is_err());
    }

    #[test]
    fn missing_parenthesis_error() {
        let mut parser = Parser::new("3 * 4 d6");
        let result = parser.parse_dice_expression();

        assert!(result.is_err());
    }

    #[test]
    fn parses_negation() {
        let mut parser = Parser::new("(8 - 2)d6");
        let dice_expression = parser.parse_dice_expression().expect("failed to parse");
        match &dice_expression.count_expression {
            IntExpression::Subtract(left, right) => {
                expect_literal(left.as_ref(), 8);
                expect_literal(right.as_ref(), 2);
            }
            other => panic!("Expected subtraction, found {:?}", other),
        }
        expect_literal(&dice_expression.size_expression, 6);
    }

    #[test]
    fn parses_variable_identifiers() {
        let mut parser = Parser::new("spell_level d caster_level");
        let dice_expression = parser.parse_dice_expression().expect("failed to parse");

        expect_variable(&dice_expression.count_expression, Variable::SpellLevel);
        expect_variable(&dice_expression.size_expression, Variable::CasterLevel);
    }

    #[test]
    fn trailing_characters_error() {
        let mut parser = Parser::new("1d6 + 1 lorem ipsum");
        let result = parser.parse_dice_expression();
        assert!(result.is_err());
    }

    #[test]
    fn only_floats_have_decimals() {
        for (expression, int, float) in [
            ("7 / 2", Some(3), Some(3.5)),
            ("7 / 2 * 2", Some(6), Some(7.0)),
            ("1.5 * 2", None, Some(3.0)),
            ("-0.25", None, Some(-0.25)),
            ("1.2.3", None, None),
        ] {
            let evaluated_int = Parser::new(expression)
                .parse_numeric_expression::<i32>()
                .ok()
                .map(|expression| expression.evaluate_constant().unwrap());
            let evaluated_float = Parser::new(expression)
                .parse_numeric_expression::<f32>()
                .ok()
                .map(|expression| expression.evaluate_constant().unwrap());
            assert_eq!(evaluated_int, int, "{expression}");
            assert_eq!(evaluated_float, float, "{expression}");
        }
    }

    #[test]
    fn dice_and_modifiers_cannot_have_decimals() {
        for expression in ["1.5d6", "1d6.5", "1d6 + 1.5", "1.5"] {
            let result = Parser::new(expression).parse_modifier_expression();
            assert!(result.is_err(), "{expression}: {result:?}");
        }
    }

    #[test]
    fn unknown_variable_error_names_the_variable() {
        for expression in [
            "1d4 + wisdm.modifier",
            "(1 + wisdm.modifier)d4",
            "2 * wisdm.modifier",
        ] {
            assert_eq!(
                Parser::new(expression)
                    .parse_modifier_expression()
                    .unwrap_err(),
                "Unknown variable 'wisdm.modifier'",
                "{expression}"
            );
        }
    }

    #[test]
    fn constants_cannot_have_variables() {
        let error = Parser::new("1d4 + wisdom.modifier")
            .parse_modifier_expression()
            .unwrap()
            .evaluate_constant()
            .unwrap_err();
        assert_eq!(
            error.to_string(),
            "The variable 'wisdom.modifier' can't be used here"
        );
    }

    #[test]
    fn division_by_zero_error() {
        let expression = "1 / (2 - 2)";
        let int = Parser::new(expression).parse_numeric_expression::<i32>();
        let float = Parser::new(expression).parse_numeric_expression::<f32>();
        assert!(matches!(
            int.unwrap().evaluate_constant(),
            Err(EvaluationError::DivisionByZero)
        ));
        assert!(matches!(
            float.unwrap().evaluate_constant(),
            Err(EvaluationError::DivisionByZero)
        ));
    }

    /// A level 5 wizard and level 2 fighter with 18 Wisdom, casting a level 3 spell
    fn spellcaster() -> (World, Entity, ActionContext) {
        let wizard = ClassId::from("class.wizard");
        let mut levels = CharacterLevels::new();
        for (class, level) in [(&wizard, 5), (&"class.fighter".into(), 2)] {
            for _ in 0..level {
                levels.level_up(class).unwrap();
            }
        }
        let mut ability_scores = AbilityScoreMap::new();
        ability_scores.set(Ability::Wisdom, AbilityScore::new(Ability::Wisdom, 18));

        let mut world = World::new();
        let entity = world.spawn((levels, ability_scores));
        let context = ActionContext::spell(
            SpellId::from("spell.test"),
            SpellSource::Class(ClassAndSubclass {
                class: wizard,
                subclass: None,
            }),
            3,
        );
        (world, entity, context)
    }

    #[test]
    fn modifiers_are_attributed_to_the_variable_they_come_from() {
        let (world, entity, context) = spellcaster();
        let wisdom = ModifierSource::Ability(Ability::Wisdom);
        let dice = ModifierKind::Dice(DiceSet::new(2, DieSize::D4));
        let base = |flat| ModifierKind::Composite(vec![dice.clone(), ModifierKind::Flat(flat)]);

        for (expression, expected) in [
            (
                "2d4 + wisdom.modifier",
                vec![
                    (ModifierSource::Base, dice.clone()),
                    (wisdom.clone(), 4.into()),
                ],
            ),
            (
                "2d4 + 1 - (wisdom.modifier - spell_level)",
                vec![
                    (ModifierSource::Base, base(4)),
                    (wisdom.clone(), (-4).into()),
                ],
            ),
            // Calculated from the modifier, so it's not the modifier itself
            (
                "2d4 + wisdom.modifier * 2",
                vec![(ModifierSource::Base, base(8))],
            ),
        ] {
            let modifiers = Parser::new(expression)
                .parse_modifier_expression()
                .unwrap()
                .evaluate_by_source(&world, entity, &context)
                .unwrap();
            assert_eq!(modifiers, ModifierMap::from_iter(expected), "{expression}");
        }
    }

    #[test]
    fn evaluates_modifier_expression_with_variables() {
        let mut parser = Parser::new("(spell_level + 2) d (caster_level * 2) + character_level");
        let modifier_expression = parser.parse_modifier_expression().expect("failed to parse");

        let (world, entity, context) = spellcaster();

        let modifier = modifier_expression
            .evaluate(&world, entity, &context)
            .expect("failed to evaluate");

        assert_eq!(
            modifier,
            ModifierKind::Composite(vec![
                ModifierKind::Dice(DiceSet::new(5, DieSize::D10)), // (spell_level (3) + 2) d (caster_level (5) * 2)
                ModifierKind::Flat(7),                             // character_level (7)
            ])
        );
    }
}
