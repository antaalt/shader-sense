//! Preprocessor conditions, as found in `#if` / `#elif` directives (HLSL / GLSL) or `@if` / `@elif`
//! attributes (WESL).
//!
//! A [`ShaderCondition`] is parsed once from the [`tree_sitter`] AST and can then be either:
//! - evaluated with [`ShaderCondition::evaluate`], to know whether a region is active in a given context.
//! - solved with [`ShaderCondition::solve`], to find which defines make it evaluate to a given value.

use tree_sitter::Node;

/// A preprocessor condition expression.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ShaderCondition {
    /// `defined(NAME)`, or `#ifdef NAME`.
    Defined(String),
    /// Macro evaluated from its value (HLSL / GLSL).
    Macro(String),
    /// Feature flag, enabled or not (WESL).
    Feature(String),
    Number(i64),
    Bool(bool),
    Unary(String, Box<ShaderCondition>),
    Binary(Box<ShaderCondition>, String, Box<ShaderCondition>),
    /// Expression that is not handled, such as a macro call. Store its source text.
    Unsupported(String),
}

/// Resolve the leaves of a condition when evaluating it.
pub trait ShaderConditionResolver {
    /// Whether the macro is defined.
    fn is_defined(&mut self, name: &str) -> bool;
    /// Value of a macro used in an expression.
    fn get_macro_value(&mut self, name: &str) -> Result<i64, String>;
    /// Whether a feature flag is enabled.
    fn is_feature_enabled(&mut self, name: &str) -> bool;
}

/// A define required for a condition to evaluate to a given value.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ShaderDefineRequirement {
    pub name: String,
    /// Value the define must have, or `None` if it must not be defined.
    pub value: Option<String>,
}

/// List of [`ShaderDefineRequirement`], where the first requirement for a define wins.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ShaderDefineRequirements {
    pub defines: Vec<ShaderDefineRequirement>,
}

impl ShaderDefineRequirements {
    pub fn require(&mut self, name: &str, value: Option<String>) {
        if !self.defines.iter().any(|define| define.name == name) {
            self.defines.push(ShaderDefineRequirement {
                name: name.into(),
                value,
            });
        }
    }
}

fn node_text<'a>(content: &'a str, node: Node) -> &'a str {
    &content[node.byte_range()]
}

impl ShaderCondition {
    pub fn not(condition: ShaderCondition) -> Self {
        Self::Unary("!".into(), Box::new(condition))
    }
    /// Parse an expression of a `#if` / `#elif` directive (HLSL / GLSL grammars).
    pub fn from_c_node(content: &str, node: Node) -> Self {
        let unsupported = || Self::Unsupported(node_text(content, node).trim().into());
        match node.kind() {
            "identifier" => Self::Macro(node_text(content, node).into()),
            "preproc_defined" => match node.named_child(0) {
                Some(identifier) => Self::Defined(node_text(content, identifier).into()),
                None => unsupported(),
            },
            "number_literal" => match Self::parse_number(node_text(content, node)) {
                Some(number) => Self::Number(number),
                None => unsupported(),
            },
            "true" => Self::Bool(true),
            "false" => Self::Bool(false),
            "parenthesized_expression" => match node.named_child(0) {
                Some(inner) => Self::from_c_node(content, inner),
                None => unsupported(),
            },
            "unary_expression" => match (
                node.child_by_field_name("operator"),
                node.child_by_field_name("argument"),
            ) {
                (Some(operator), Some(argument)) => Self::Unary(
                    node_text(content, operator).into(),
                    Box::new(Self::from_c_node(content, argument)),
                ),
                _ => unsupported(),
            },
            "binary_expression" => match (
                node.child_by_field_name("left"),
                node.child_by_field_name("operator"),
                node.child_by_field_name("right"),
            ) {
                (Some(left), Some(operator), Some(right)) => Self::Binary(
                    Box::new(Self::from_c_node(content, left)),
                    node_text(content, operator).into(),
                    Box::new(Self::from_c_node(content, right)),
                ),
                _ => unsupported(),
            },
            _ => unsupported(),
        }
    }
    /// Parse an expression of a `@if` / `@elif` attribute (WESL grammar).
    pub fn from_wgsl_node(content: &str, node: Node) -> Self {
        let unsupported = || Self::Unsupported(node_text(content, node).trim().into());
        match node.kind() {
            "identifier" => Self::Feature(node_text(content, node).into()),
            "bool_literal" => Self::Bool(node_text(content, node) == "true"),
            "paren_expression" => match node.named_child(0) {
                Some(inner) => Self::from_wgsl_node(content, inner),
                None => unsupported(),
            },
            "unary_expression" => match node.child_by_field_name("operand") {
                // Only logical not is allowed in feature expressions.
                Some(operand) => Self::not(Self::from_wgsl_node(content, operand)),
                None => unsupported(),
            },
            "binary_expression" => match (
                node.child_by_field_name("left"),
                node.child_by_field_name("operator"),
                node.child_by_field_name("right"),
            ) {
                (Some(left), Some(operator), Some(right)) => Self::Binary(
                    Box::new(Self::from_wgsl_node(content, left)),
                    node_text(content, operator).into(),
                    Box::new(Self::from_wgsl_node(content, right)),
                ),
                _ => unsupported(),
            },
            _ => unsupported(),
        }
    }
    /// Parse a number literal, handling hexadecimal, octal and integer suffixes.
    pub fn parse_number(number: &str) -> Option<i64> {
        let number = number
            .trim()
            .trim_end_matches(|c: char| matches!(c, 'u' | 'U' | 'l' | 'L'));
        if let Some(hex) = number
            .strip_prefix("0x")
            .or_else(|| number.strip_prefix("0X"))
        {
            i64::from_str_radix(hex, 16).ok()
        } else if number.len() > 1 && number.starts_with('0') {
            i64::from_str_radix(&number[1..], 8).ok()
        } else {
            number.parse::<i64>().ok()
        }
    }

    /// Evaluate the condition. Non zero value means the condition is true.
    pub fn evaluate(&self, resolver: &mut dyn ShaderConditionResolver) -> Result<i64, String> {
        match self {
            Self::Defined(name) => Ok(resolver.is_defined(name) as i64),
            Self::Macro(name) => resolver.get_macro_value(name),
            Self::Feature(name) => Ok(resolver.is_feature_enabled(name) as i64),
            Self::Number(number) => Ok(*number),
            Self::Bool(value) => Ok(*value as i64),
            Self::Unary(operator, argument) => {
                let value = argument.evaluate(resolver)?;
                match operator.as_str() {
                    "!" => Ok((value == 0) as i64),
                    "-" => Ok(value.wrapping_neg()),
                    "+" => Ok(value),
                    "~" => Ok(!value),
                    operator => Err(format!("Unary operator {} is not handled.", operator)),
                }
            }
            Self::Binary(left, operator, right) => {
                // Short circuit logical operators, as the preprocessor does.
                match operator.as_str() {
                    "&&" => {
                        return Ok(
                            (left.evaluate(resolver)? != 0 && right.evaluate(resolver)? != 0)
                                as i64,
                        )
                    }
                    "||" => {
                        return Ok(
                            (left.evaluate(resolver)? != 0 || right.evaluate(resolver)? != 0)
                                as i64,
                        )
                    }
                    _ => {}
                }
                let left = left.evaluate(resolver)?;
                let right = right.evaluate(resolver)?;
                match operator.as_str() {
                    "|" => Ok(left | right),
                    "&" => Ok(left & right),
                    "^" => Ok(left ^ right),
                    "==" => Ok((left == right) as i64),
                    "!=" => Ok((left != right) as i64),
                    "<" => Ok((left < right) as i64),
                    ">" => Ok((left > right) as i64),
                    "<=" => Ok((left <= right) as i64),
                    ">=" => Ok((left >= right) as i64),
                    ">>" => Ok(left.wrapping_shr(right as u32)),
                    "<<" => Ok(left.wrapping_shl(right as u32)),
                    "+" => Ok(left.wrapping_add(right)),
                    "-" => Ok(left.wrapping_sub(right)),
                    "*" => Ok(left.wrapping_mul(right)),
                    "/" => left
                        .checked_div(right)
                        .ok_or_else(|| "Division by zero in condition.".to_string()),
                    "%" => left
                        .checked_rem(right)
                        .ok_or_else(|| "Division by zero in condition.".to_string()),
                    operator => Err(format!("Binary operator {} is not handled.", operator)),
                }
            }
            Self::Unsupported(text) => Err(format!("Condition could not be evaluated ({}).", text)),
        }
    }

    /// Find defines so that the condition evaluates to `expected`, and add them to `requirements`.
    /// Return false if the condition could not be solved.
    pub fn solve(&self, expected: bool, requirements: &mut ShaderDefineRequirements) -> bool {
        match self {
            Self::Defined(name) => {
                requirements.require(name, expected.then(|| "1".into()));
                true
            }
            Self::Macro(name) => {
                requirements.require(name, Some(if expected { "1" } else { "0" }.into()));
                true
            }
            // Features are disabled when not defined.
            Self::Feature(name) => {
                requirements.require(name, expected.then(|| "1".into()));
                true
            }
            // Nothing to set, check if it already match.
            Self::Number(number) => (*number != 0) == expected,
            Self::Bool(value) => *value == expected,
            Self::Unary(operator, argument) if operator == "!" => {
                argument.solve(!expected, requirements)
            }
            Self::Binary(left, operator, right) => match (operator.as_str(), expected) {
                // Both sides must match.
                ("&&", true) | ("||", false) => {
                    let left_solved = left.solve(expected, requirements);
                    let right_solved = right.solve(expected, requirements);
                    left_solved && right_solved
                }
                // A single side is enough. Pick the first one we can solve.
                ("&&", false) | ("||", true) => {
                    let mut attempt = requirements.clone();
                    if left.solve(expected, &mut attempt) {
                        *requirements = attempt;
                        true
                    } else {
                        right.solve(expected, requirements)
                    }
                }
                (operator, expected) => {
                    Self::solve_comparison(left, operator, right, expected, requirements)
                }
            },
            _ => false,
        }
    }

    /// Solve `MACRO <op> NUMBER` or `NUMBER <op> MACRO`.
    fn solve_comparison(
        left: &ShaderCondition,
        operator: &str,
        right: &ShaderCondition,
        expected: bool,
        requirements: &mut ShaderDefineRequirements,
    ) -> bool {
        let (name, number, operator) = match (left, right) {
            (Self::Macro(name), Self::Number(number)) => (name, *number, operator),
            // Mirror operator to get the macro on the left.
            (Self::Number(number), Self::Macro(name)) => (
                name,
                *number,
                match operator {
                    "<" => ">",
                    ">" => "<",
                    "<=" => ">=",
                    ">=" => "<=",
                    operator => operator,
                },
            ),
            _ => return false,
        };
        // Negate the operator if we want the comparison to fail.
        let operator = if expected {
            operator
        } else {
            match operator {
                "==" => "!=",
                "!=" => "==",
                "<" => ">=",
                ">=" => "<",
                ">" => "<=",
                "<=" => ">",
                _ => return false,
            }
        };
        let value = match operator {
            "==" | ">=" | "<=" => number,
            "!=" | ">" => number + 1,
            "<" => number - 1,
            _ => return false,
        };
        requirements.require(name, Some(value.to_string()));
        true
    }
}

#[cfg(test)]
mod tests {
    use std::collections::HashMap;

    use super::*;

    struct MapResolver(HashMap<&'static str, i64>);
    impl ShaderConditionResolver for MapResolver {
        fn is_defined(&mut self, name: &str) -> bool {
            self.0.contains_key(name)
        }
        fn get_macro_value(&mut self, name: &str) -> Result<i64, String> {
            Ok(*self.0.get(name).unwrap_or(&0))
        }
        fn is_feature_enabled(&mut self, name: &str) -> bool {
            self.0.get(name).map(|v| *v != 0).unwrap_or(false)
        }
    }
    fn macro_(name: &str) -> Box<ShaderCondition> {
        Box::new(ShaderCondition::Macro(name.into()))
    }
    fn number(value: i64) -> Box<ShaderCondition> {
        Box::new(ShaderCondition::Number(value))
    }
    fn binary(l: Box<ShaderCondition>, op: &str, r: Box<ShaderCondition>) -> ShaderCondition {
        ShaderCondition::Binary(l, op.into(), r)
    }

    /// Solving a condition then evaluating it with the solution must give the expected value.
    #[test]
    fn test_solve_then_evaluate() {
        let conditions = vec![
            binary(macro_("A"), "==", number(3)),
            binary(number(2), "<", macro_("A")),
            binary(macro_("A"), "<=", number(-1)),
            binary(
                Box::new(binary(macro_("A"), ">=", number(4))),
                "&&",
                Box::new(ShaderCondition::not(ShaderCondition::Defined("B".into()))),
            ),
        ];
        for condition in conditions {
            for expected in [true, false] {
                let mut requirements = ShaderDefineRequirements::default();
                assert!(
                    condition.solve(expected, &mut requirements),
                    "{:?}",
                    condition
                );
                let mut resolver = MapResolver(
                    requirements
                        .defines
                        .iter()
                        .filter_map(|d| {
                            d.value.as_ref().map(|v| {
                                (
                                    &*Box::leak(d.name.clone().into_boxed_str()),
                                    v.parse::<i64>().unwrap(),
                                )
                            })
                        })
                        .collect(),
                );
                let value = condition.evaluate(&mut resolver);
                assert_eq!(
                    value.map(|v| v != 0),
                    Ok(expected),
                    "{:?} with {:?}",
                    condition,
                    requirements
                );
            }
        }
    }

    #[test]
    fn test_solve_unsupported() {
        // A single side of || is enough for true, both are needed for false.
        let condition = binary(
            macro_("A"),
            "||",
            Box::new(ShaderCondition::Unsupported("F(x)".into())),
        );
        let mut requirements = ShaderDefineRequirements::default();
        assert!(condition.solve(true, &mut requirements));
        assert!(!condition.solve(false, &mut ShaderDefineRequirements::default()));
    }

    #[test]
    fn test_evaluate_errors() {
        let mut resolver = MapResolver(HashMap::new());
        assert!(binary(number(1), "/", number(0))
            .evaluate(&mut resolver)
            .is_err());
        assert!(ShaderCondition::Unsupported("F(x)".into())
            .evaluate(&mut resolver)
            .is_err());
        assert_eq!(ShaderCondition::parse_number("0x1F"), Some(31));
        assert_eq!(ShaderCondition::parse_number("010"), Some(8));
        assert_eq!(ShaderCondition::parse_number("42u"), Some(42));
    }
}
