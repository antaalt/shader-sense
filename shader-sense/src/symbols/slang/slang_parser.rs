//! Tree-sitter symbol parsers for Slang.
//!
//! Slang grammar is derived from HLSL (itself derived from C++), so queries are close to HLSL ones,
//! with Slang specific additions:
//! - generic functions (`T f<T : IFoo>(T x)`), parsed as `template_function`.
//! - `let` / `var` declarations, with optional type hint (`var x : int = 0;`).
//! - `interface` declarations, with methods without body.
//! - `__init` constructors & `property` members in structs.
//! - enum values without explicit value.
//!
//! Captures are read by index, which is the order of first appearance of a capture name in the query.

use std::path::Path;

use tree_sitter::{Node, QueryMatch, StreamingIterator};

use crate::{
    position::ShaderRange,
    symbols::{
        symbol_parser::{get_name, ShaderSymbolListBuilder, SymbolTreeParser},
        symbols::{
            ShaderEnumValue, ShaderMember, ShaderMethod, ShaderParameter, ShaderScope,
            ShaderSignature, ShaderSymbol, ShaderSymbolArray, ShaderSymbolData, ShaderSymbolMode,
            ShaderSymbolRuntime,
        },
    },
};

pub fn get_slang_parsers() -> Vec<Box<dyn SymbolTreeParser>> {
    vec![
        Box::new(SlangFunctionTreeParser { is_field: false }),
        Box::new(SlangStructTreeParser::new(SlangStructKind::Struct)),
        Box::new(SlangStructTreeParser::new(SlangStructKind::Interface)),
        Box::new(SlangVariableTreeParser { is_field: false }),
        Box::new(SlangCallExpressionTreeParser {}),
        Box::new(SlangEnumTreeParser {}),
    ]
}

fn slang_language() -> tree_sitter::Language {
    tree_sitter_slang::LANGUAGE_SLANG.into()
}

/// Parse parameters of a parameter_list node.
/// Parameters are registered as variables in the given scope stack if any.
fn parse_parameters(
    parameter_list: Node,
    file_path: &Path,
    shader_content: &str,
    parameter_scope_stack: Option<&Vec<ShaderScope>>,
    symbols: &mut ShaderSymbolListBuilder,
) -> Vec<ShaderParameter> {
    let mut cursor = parameter_list.walk();
    parameter_list
        .named_children(&mut cursor)
        .filter(|parameter| {
            matches!(
                parameter.kind(),
                "parameter_declaration" | "optional_parameter_declaration"
            )
        })
        .filter_map(|parameter| {
            let ty_node = parameter.child_by_field_name("type")?;
            let decl_node = parameter.child_by_field_name("declarator")?;
            let ty: String = get_name(shader_content, ty_node).into();
            let label: String = get_name(shader_content, decl_node).into();
            let range = ShaderRange::from(decl_node.range());
            // in / out / inout are anonymous children of the parameter declaration.
            let mut parameter_cursor = parameter.walk();
            let modifier = parameter
                .children(&mut parameter_cursor)
                .find(|child| matches!(child.kind(), "in" | "out" | "inout"))
                .map(|child| child.kind().to_string());
            if let Some(parameter_scope_stack) = parameter_scope_stack {
                symbols.add_variable(ShaderSymbol {
                    label: label.clone(),
                    requirement: None,
                    data: ShaderSymbolData::Variables {
                        ty: ty.clone(),
                        count: None,
                    },
                    mode: ShaderSymbolMode::Runtime(ShaderSymbolRuntime::new(
                        file_path.into(),
                        range.clone(),
                        None,
                        parameter_scope_stack.clone(),
                    )),
                });
            }
            Some(ShaderParameter {
                ty,
                label,
                count: None,
                description: "".into(),
                range: Some(range),
                modifier,
            })
        })
        .collect()
}

fn functions_to_methods(context: &str, functions: Vec<ShaderSymbol>) -> Vec<ShaderMethod> {
    functions
        .into_iter()
        .filter_map(|f| match f.data {
            ShaderSymbolData::Functions { mut signatures } if !signatures.is_empty() => {
                Some(ShaderMethod {
                    context: context.into(),
                    label: f.label.clone(),
                    signature: signatures.remove(0),
                    range: f.mode.map_runtime().map(|r| r.range.clone()),
                })
            }
            _ => None,
        })
        .collect()
}

fn variables_to_members(context: &str, variables: Vec<ShaderSymbol>) -> Vec<ShaderMember> {
    variables
        .into_iter()
        .filter_map(|v| match &v.data {
            ShaderSymbolData::Variables { ty, count } => Some(ShaderMember {
                context: context.into(),
                parameters: ShaderParameter {
                    label: v.label.clone(),
                    ty: ty.clone(),
                    count: count.clone(),
                    description: "".into(),
                    range: v.mode.map_runtime().map(|r| r.range.clone()),
                    modifier: None,
                },
            }),
            _ => None,
        })
        .collect()
}

struct SlangFunctionTreeParser {
    is_field: bool,
}

impl SlangFunctionTreeParser {
    const RETURN: u32 = 0;
    const LABEL: u32 = 1;
    const PARAMETERS: u32 = 2;
    const SCOPE: u32 = 3;
}

impl SymbolTreeParser for SlangFunctionTreeParser {
    fn get_query(&self) -> String {
        // Methods use field identifier, free functions use identifier.
        let (identifier, template) = if self.is_field {
            ("field_identifier", "template_method")
        } else {
            ("identifier", "template_function")
        };
        format!(
            r#"(function_definition
            type: (_) @function.return
            declarator: (function_declarator
                declarator: [
                    ({identifier}) @function.label
                    ({template}
                        name: ({identifier}) @function.label
                    )
                ]
                parameters: (parameter_list) @function.parameters
            )
            body: (compound_statement) @function.scope
        )"#
        )
    }
    fn process_match(
        &self,
        symbol_match: &QueryMatch,
        file_path: &Path,
        shader_content: &str,
        scopes: &Vec<ShaderScope>,
        symbols: &mut ShaderSymbolListBuilder,
    ) {
        let get = |index: u32| {
            symbol_match
                .captures
                .iter()
                .find(|c| c.index == index)
                .map(|c| c.node)
        };
        let (Some(return_node), Some(label_node), Some(parameters_node), Some(scope_node)) = (
            get(Self::RETURN),
            get(Self::LABEL),
            get(Self::PARAMETERS),
            get(Self::SCOPE),
        ) else {
            return;
        };
        let range = ShaderRange::from(label_node.range());
        let scope_stack = self.compute_scope_stack(scopes, &range);
        let scope = ShaderScope::new(ShaderRange::from(scope_node.range()));
        let parameter_scope_stack = {
            let mut s = scope_stack.clone();
            s.push(scope.clone());
            s
        };
        let parameters = parse_parameters(
            parameters_node,
            file_path,
            shader_content,
            Some(&parameter_scope_stack),
            symbols,
        );
        symbols.add_function(ShaderSymbol {
            label: get_name(shader_content, label_node).into(),
            requirement: None,
            data: ShaderSymbolData::Functions {
                signatures: vec![ShaderSignature {
                    returnType: get_name(shader_content, return_node).into(),
                    description: "".into(),
                    parameters,
                }],
            },
            mode: ShaderSymbolMode::Runtime(ShaderSymbolRuntime::new(
                file_path.into(),
                range,
                Some(scope),
                scope_stack,
            )),
        });
    }
}

/// Method declaration without body, as found in interfaces.
struct SlangMethodDeclarationTreeParser {}

impl SlangMethodDeclarationTreeParser {
    const RETURN: u32 = 0;
    const LABEL: u32 = 1;
    const PARAMETERS: u32 = 2;
}

impl SymbolTreeParser for SlangMethodDeclarationTreeParser {
    fn get_query(&self) -> String {
        r#"(field_declaration
            type: (_) @method.return
            declarator: (function_declarator
                declarator: [
                    (field_identifier) @method.label
                    (template_method
                        name: (field_identifier) @method.label
                    )
                ]
                parameters: (parameter_list) @method.parameters
            )
        )"#
        .into()
    }
    fn process_match(
        &self,
        symbol_match: &QueryMatch,
        file_path: &Path,
        shader_content: &str,
        scopes: &Vec<ShaderScope>,
        symbols: &mut ShaderSymbolListBuilder,
    ) {
        let get = |index: u32| {
            symbol_match
                .captures
                .iter()
                .find(|c| c.index == index)
                .map(|c| c.node)
        };
        let (Some(return_node), Some(label_node), Some(parameters_node)) =
            (get(Self::RETURN), get(Self::LABEL), get(Self::PARAMETERS))
        else {
            return;
        };
        let range = ShaderRange::from(label_node.range());
        let scope_stack = self.compute_scope_stack(scopes, &range);
        // No body, so do not register parameters as variables.
        let parameters =
            parse_parameters(parameters_node, file_path, shader_content, None, symbols);
        symbols.add_function(ShaderSymbol {
            label: get_name(shader_content, label_node).into(),
            requirement: None,
            data: ShaderSymbolData::Functions {
                signatures: vec![ShaderSignature {
                    returnType: get_name(shader_content, return_node).into(),
                    description: "".into(),
                    parameters,
                }],
            },
            mode: ShaderSymbolMode::Runtime(ShaderSymbolRuntime::new(
                file_path.into(),
                range,
                None,
                scope_stack,
            )),
        });
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum SlangStructKind {
    Struct,
    Interface,
}

struct SlangStructTreeParser {
    kind: SlangStructKind,
    var_parser: SlangVariableTreeParser,
    var_query: tree_sitter::Query,
    func_parser: SlangFunctionTreeParser,
    func_query: tree_sitter::Query,
    method_decl_parser: SlangMethodDeclarationTreeParser,
    method_decl_query: tree_sitter::Query,
    init_query: tree_sitter::Query,
    property_query: tree_sitter::Query,
}

impl SlangStructTreeParser {
    const LABEL: u32 = 0;
    const CONTENT: u32 = 1;

    pub fn new(kind: SlangStructKind) -> Self {
        // Cache for perf.
        let lang = slang_language();
        let func_parser = SlangFunctionTreeParser { is_field: true };
        let var_parser = SlangVariableTreeParser { is_field: true };
        let method_decl_parser = SlangMethodDeclarationTreeParser {};
        Self {
            kind,
            var_query: tree_sitter::Query::new(&lang, &var_parser.get_query()).unwrap(),
            var_parser,
            func_query: tree_sitter::Query::new(&lang, &func_parser.get_query()).unwrap(),
            func_parser,
            method_decl_query: tree_sitter::Query::new(&lang, &method_decl_parser.get_query())
                .unwrap(),
            method_decl_parser,
            init_query: tree_sitter::Query::new(
                &lang,
                r#"(init_declaration (parameter_list) @init.parameters)"#,
            )
            .unwrap(),
            property_query: tree_sitter::Query::new(
                &lang,
                r#"(property_declaration
                    (type_descriptor) @property.type
                    (identifier) @property.label
                )"#,
            )
            .unwrap(),
        }
    }
    /// Run a field parser on direct content of the struct and collect its symbols.
    fn query_fields(
        query: &tree_sitter::Query,
        parser: &dyn SymbolTreeParser,
        content_node: Node,
        file_path: &Path,
        shader_content: &str,
        scopes: &Vec<ShaderScope>,
    ) -> crate::symbols::symbol_list::ShaderSymbolList {
        let mut query_cursor = tree_sitter::QueryCursor::new();
        let mut all_matches = query_cursor.matches(query, content_node, shader_content.as_bytes());
        let mut builder = ShaderSymbolListBuilder::new(&|_| true);
        while let Some(field_match) = all_matches.next() {
            // Skip fields of nested structs, they belong to them.
            let is_direct_child = field_match
                .captures
                .first()
                .and_then(|c| Self::find_field_list(c.node))
                .map_or(false, |list| list.id() == content_node.id());
            if is_direct_child {
                parser.process_match(field_match, file_path, shader_content, scopes, &mut builder);
            }
        }
        builder.get_shader_symbol_list()
    }
    /// Find the closest field_declaration_list containing this node.
    fn find_field_list(node: Node) -> Option<Node> {
        let mut current = node.parent();
        while let Some(parent) = current {
            if parent.kind() == "field_declaration_list" {
                return Some(parent);
            }
            current = parent.parent();
        }
        None
    }
}

impl SymbolTreeParser for SlangStructTreeParser {
    fn get_query(&self) -> String {
        let specifier = match self.kind {
            SlangStructKind::Struct => "struct_specifier",
            SlangStructKind::Interface => "interface_specifier",
        };
        format!(
            r#"({specifier}
            name: (type_identifier) @struct.type
            body: (field_declaration_list) @struct.content
        )"#
        )
    }
    fn process_match(
        &self,
        symbol_match: &QueryMatch,
        file_path: &Path,
        shader_content: &str,
        scopes: &Vec<ShaderScope>,
        symbols: &mut ShaderSymbolListBuilder,
    ) {
        let get = |index: u32| {
            symbol_match
                .captures
                .iter()
                .find(|c| c.index == index)
                .map(|c| c.node)
        };
        let (Some(label_node), Some(content_node)) = (get(Self::LABEL), get(Self::CONTENT)) else {
            return;
        };
        let struct_name: String = get_name(shader_content, label_node).into();
        let range = ShaderRange::from(label_node.range());
        let scope_stack = self.compute_scope_stack(scopes, &range);

        // Methods with body.
        let mut methods = functions_to_methods(
            &struct_name,
            Self::query_fields(
                &self.func_query,
                &self.func_parser,
                content_node,
                file_path,
                shader_content,
                scopes,
            )
            .functions,
        );
        // Methods without body (interfaces).
        methods.extend(functions_to_methods(
            &struct_name,
            Self::query_fields(
                &self.method_decl_query,
                &self.method_decl_parser,
                content_node,
                file_path,
                shader_content,
                scopes,
            )
            .functions,
        ));
        // Members.
        let mut members = variables_to_members(
            &struct_name,
            Self::query_fields(
                &self.var_query,
                &self.var_parser,
                content_node,
                file_path,
                shader_content,
                scopes,
            )
            .variables,
        );
        // Properties are exposed as members.
        let mut query_cursor = tree_sitter::QueryCursor::new();
        let mut property_matches = query_cursor.matches(
            &self.property_query,
            content_node,
            shader_content.as_bytes(),
        );
        while let Some(property_match) = property_matches.next() {
            if property_match.captures.len() != 2 {
                continue;
            }
            let ty_node = property_match.captures[0].node;
            let label_node = property_match.captures[1].node;
            members.push(ShaderMember {
                context: struct_name.clone(),
                parameters: ShaderParameter {
                    ty: get_name(shader_content, ty_node).into(),
                    label: get_name(shader_content, label_node).into(),
                    count: None,
                    description: "".into(),
                    range: Some(ShaderRange::from(label_node.range())),
                    modifier: None,
                },
            });
        }
        // Constructors from __init.
        let mut constructors = Vec::new();
        let mut query_cursor = tree_sitter::QueryCursor::new();
        let mut init_matches =
            query_cursor.matches(&self.init_query, content_node, shader_content.as_bytes());
        while let Some(init_match) = init_matches.next() {
            let parameters_node = init_match.captures[0].node;
            if Self::find_field_list(parameters_node).map(|n| n.id()) != Some(content_node.id()) {
                continue; // Nested struct constructor.
            }
            let mut builder = ShaderSymbolListBuilder::new(&|_| true);
            constructors.push(ShaderSignature {
                returnType: struct_name.clone(),
                description: "".into(),
                parameters: parse_parameters(
                    parameters_node,
                    file_path,
                    shader_content,
                    None,
                    &mut builder,
                ),
            });
        }
        symbols.add_type(ShaderSymbol {
            label: struct_name,
            requirement: None,
            data: ShaderSymbolData::Struct {
                constructors,
                members,
                methods,
            },
            mode: ShaderSymbolMode::Runtime(ShaderSymbolRuntime::new(
                file_path.into(),
                range,
                Some(ShaderScope::new(ShaderRange::from(content_node.range()))),
                scope_stack,
            )),
        });
    }
}

struct SlangVariableTreeParser {
    is_field: bool,
}

impl SlangVariableTreeParser {
    const TYPE: u32 = 0;
    const LABEL: u32 = 1;
    const SIZE: u32 = 2;
    const HINT: u32 = 3;
}

impl SymbolTreeParser for SlangVariableTreeParser {
    fn get_query(&self) -> String {
        // Field default values (`float a = 1;`) are not init_declarator, they match the identifier.
        // Captures must keep the order type, label, size, hint.
        let (declaration, identifier) = if self.is_field {
            ("field_declaration", "field_identifier")
        } else {
            ("declaration", "identifier")
        };
        let array = format!(
            r#"(array_declarator
                    declarator: ({identifier}) @variable.label
                    size: (_) @variable.size
                )"#
        );
        // let / var are placeholder_type_specifier, with optional type hint.
        let declarators = if self.is_field {
            format!(
                r#"{array}
                ({identifier}) @variable.label"#
            )
        } else {
            let hinted = format!(
                r#"(type_hinted_declarator
                    ({identifier}) @variable.label
                    (type_hint (_) @variable.hint)
                )"#
            );
            format!(
                r#"(init_declarator
                    declarator: [
                        ({identifier}) @variable.label
                        {array}
                        {hinted}
                    ]
                    value: (_)
                )
                {array}
                {hinted}
                ({identifier}) @variable.label"#
            )
        };
        format!(
            r#"({declaration}
            type: [
                (template_type
                    name: (type_identifier) @variable.type
                )
                (identifier) @variable.type
                (type_identifier) @variable.type
                (primitive_type) @variable.type
                (placeholder_type_specifier) @variable.type
            ]
            declarator: [
                {declarators}
            ]
        )"#
        )
    }
    fn process_match(
        &self,
        symbol_match: &QueryMatch,
        file_path: &Path,
        shader_content: &str,
        scopes: &Vec<ShaderScope>,
        symbol_builder: &mut ShaderSymbolListBuilder,
    ) {
        let get = |index: u32| {
            symbol_match
                .captures
                .iter()
                .find(|c| c.index == index)
                .map(|c| c.node)
        };
        let (Some(type_node), Some(label_node)) = (get(Self::TYPE), get(Self::LABEL)) else {
            return;
        };
        // Type hint is more precise than let / var.
        let ty = get(Self::HINT).unwrap_or(type_node);
        let range = ShaderRange::from(label_node.range());
        let scope_stack = self.compute_scope_stack(scopes, &range);
        symbol_builder.add_variable(ShaderSymbol {
            label: get_name(shader_content, label_node).into(),
            requirement: None,
            data: ShaderSymbolData::Variables {
                ty: get_name(shader_content, ty).into(),
                count: get(Self::SIZE).map(|s| match get_name(shader_content, s).parse::<u32>() {
                    Ok(value) => ShaderSymbolArray::Fixed(value),
                    Err(_) => ShaderSymbolArray::Unsized, // TODO: resolve the size expression.
                }),
            },
            mode: ShaderSymbolMode::Runtime(ShaderSymbolRuntime::new(
                file_path.into(),
                range,
                None,
                scope_stack,
            )),
        });
    }
}

struct SlangEnumTreeParser {}

impl SlangEnumTreeParser {
    const LABEL: u32 = 0;
    const VALUE_LABEL: u32 = 1;
    const VALUE_VALUE: u32 = 2;
    const SCOPE: u32 = 3;
}

impl SymbolTreeParser for SlangEnumTreeParser {
    fn get_query(&self) -> String {
        // Slang allow enum values without explicit value.
        r#"(enum_specifier
            name: (type_identifier) @enum.label
            body: (enumerator_list
                ((enumerator
                    name: (identifier) @enum.value.label
                    value: (_)? @enum.value.value
                )(",")?)*
            ) @enum.scope
        )"#
        .into()
    }
    fn process_match(
        &self,
        symbol_match: &QueryMatch,
        file_path: &Path,
        shader_content: &str,
        scopes: &Vec<ShaderScope>,
        symbol_builder: &mut ShaderSymbolListBuilder,
    ) {
        let mut label_node = None;
        let mut scope_node = None;
        let mut values: Vec<ShaderEnumValue> = Vec::new();
        for capture in symbol_match.captures {
            match capture.index {
                Self::LABEL => label_node = Some(capture.node),
                Self::SCOPE => scope_node = Some(capture.node),
                Self::VALUE_LABEL => values.push(ShaderEnumValue {
                    label: get_name(shader_content, capture.node).into(),
                    description: "".into(),
                    value: None,
                    range: Some(ShaderRange::from(capture.node.range())),
                }),
                Self::VALUE_VALUE => {
                    if let Some(value) = values.last_mut() {
                        value.value = Some(get_name(shader_content, capture.node).into());
                    }
                }
                _ => {}
            }
        }
        let (Some(label_node), Some(scope_node)) = (label_node, scope_node) else {
            return;
        };
        let range = ShaderRange::from(label_node.range());
        let scope_stack = self.compute_scope_stack(scopes, &range);
        symbol_builder.add_type(ShaderSymbol {
            label: get_name(shader_content, label_node).into(),
            requirement: None,
            data: ShaderSymbolData::Enum { values },
            mode: ShaderSymbolMode::Runtime(ShaderSymbolRuntime::new(
                file_path.into(),
                range,
                Some(ShaderScope::new(ShaderRange::from(scope_node.range()))),
                scope_stack,
            )),
        });
    }
}

struct SlangCallExpressionTreeParser {}

impl SlangCallExpressionTreeParser {
    const IDENTIFIER: u32 = 0;
    const PARAMETER: u32 = 1;
}

impl SymbolTreeParser for SlangCallExpressionTreeParser {
    fn get_query(&self) -> String {
        r#"(call_expression
            function: [
                (identifier) @call.identifier
                (template_function
                    name: (identifier) @call.identifier
                )
            ]
            arguments: (argument_list
                "("
                    (
                        [
                            (identifier)
                            (number_literal)
                            (string_literal)
                            (true)
                            (false)
                            (call_expression)
                            (unary_expression)
                            (field_expression)
                            (subscript_expression)
                            (binary_expression)
                            (parenthesized_expression)
                            (conditional_expression)
                        ] @call.parameter
                    (",")?)*
                ")"
            )
        )"#
        .into()
    }
    fn process_match(
        &self,
        symbol_match: &QueryMatch,
        file_path: &Path,
        shader_content: &str,
        scopes: &Vec<ShaderScope>,
        symbol_builder: &mut ShaderSymbolListBuilder,
    ) {
        let Some(label_node) = symbol_match
            .captures
            .iter()
            .find(|c| c.index == Self::IDENTIFIER)
            .map(|c| c.node)
        else {
            return;
        };
        let range = ShaderRange::from(label_node.range());
        let scope_stack = self.compute_scope_stack(scopes, &range);
        let label: String = get_name(shader_content, label_node).into();
        symbol_builder.add_call_expression(ShaderSymbol {
            label: label.clone(),
            requirement: None,
            data: ShaderSymbolData::CallExpression {
                label,
                range: range.clone(),
                parameters: symbol_match
                    .captures
                    .iter()
                    .filter(|c| c.index == Self::PARAMETER)
                    .map(|c| {
                        (
                            get_name(shader_content, c.node).into(),
                            ShaderRange::from(c.node.range()),
                        )
                    })
                    .collect(),
            },
            mode: ShaderSymbolMode::Runtime(ShaderSymbolRuntime::new(
                file_path.into(),
                range,
                None,
                scope_stack,
            )),
        });
    }
}

#[cfg(test)]
mod slang_parser_tests {
    use std::path::Path;

    use tree_sitter::{Query, QueryCursor, StreamingIterator};

    use super::*;
    use crate::{
        include::canonicalize,
        shader::ShadingLanguage,
        symbols::{shader_module_parser::ShaderModuleParser, symbol_list::ShaderSymbolList},
    };

    fn parse<Parser: SymbolTreeParser>(parser: &Parser, shader_content: &str) -> ShaderSymbolList {
        let file_path = canonicalize(Path::new("./test/slang/shader.slang")).unwrap();
        let mut symbol_list_builder = ShaderSymbolListBuilder::new(&|_| true);
        let mut query_cursor = QueryCursor::new();
        let query = Query::new(&slang_language(), parser.get_query().as_str()).unwrap();
        let mut shader_module_parser =
            ShaderModuleParser::from_shading_language(ShadingLanguage::Slang);
        let module = shader_module_parser
            .create_module(&file_path, shader_content)
            .unwrap();
        let mut all_matches =
            query_cursor.matches(&query, module.tree.root_node(), module.content.as_bytes());
        while let Some(symbol_match) = all_matches.next() {
            parser.process_match(
                symbol_match,
                &module.file_path,
                &module.content,
                &vec![],
                &mut symbol_list_builder,
            );
        }
        symbol_list_builder.get_shader_symbol_list()
    }

    fn signature(symbol: &ShaderSymbol) -> &ShaderSignature {
        match &symbol.data {
            ShaderSymbolData::Functions { signatures } => &signatures[0],
            data => panic!("Not a function: {:#?}", data),
        }
    }

    #[test]
    fn all_queries_compile() {
        for parser in get_slang_parsers() {
            Query::new(&slang_language(), parser.get_query().as_str()).unwrap();
        }
    }

    #[test]
    fn function_parser() {
        let symbols = parse(
            &SlangFunctionTreeParser { is_field: false },
            "float h(in float a, out float b, inout float c = 1.0) { return a; }
            T gen<T : IFoo>(T x) { return x; }",
        );
        assert_eq!(symbols.functions.len(), 2);
        let h = &symbols.functions[0];
        assert_eq!(h.label, "h");
        let modifiers: Vec<(&str, &str, Option<&str>)> = signature(h)
            .parameters
            .iter()
            .map(|p| (p.ty.as_str(), p.label.as_str(), p.modifier.as_deref()))
            .collect();
        assert_eq!(
            modifiers,
            vec![
                ("float", "a", Some("in")),
                ("float", "b", Some("out")),
                ("float", "c", Some("inout")),
            ]
        );
        assert_eq!(signature(h).returnType, "float");
        // Generic function.
        let gen = &symbols.functions[1];
        assert_eq!(gen.label, "gen");
        assert_eq!(signature(gen).returnType, "T");
        assert_eq!(signature(gen).parameters[0].label, "x");
        // Parameters are variables of the function scope.
        let labels: Vec<&str> = symbols.variables.iter().map(|v| v.label.as_str()).collect();
        assert_eq!(labels, vec!["a", "b", "c", "x"]);
    }

    #[test]
    fn variable_parser() {
        let symbols = parse(
            &SlangVariableTreeParser { is_field: false },
            "uniform float time;
            static const int N = 4;
            void f() { let k = 1; var j : int = 2; var l : float3; float q[4]; }",
        );
        let variables: Vec<(&str, String, bool)> = symbols
            .variables
            .iter()
            .map(|v| match &v.data {
                ShaderSymbolData::Variables { ty, count } => {
                    (v.label.as_str(), ty.clone(), count.is_some())
                }
                data => panic!("Not a variable: {:#?}", data),
            })
            .collect();
        assert_eq!(
            variables,
            vec![
                ("time", "float".into(), false),
                ("N", "int".into(), false),
                ("k", "let".into(), false),
                ("j", "int".into(), false),
                ("l", "float3".into(), false),
                ("q", "float".into(), true),
            ]
        );
    }

    #[test]
    fn struct_parser() {
        let symbols = parse(
            &SlangStructTreeParser::new(SlangStructKind::Struct),
            "struct S {
                float a;
                float b = 5;
                float m(int x) { return a; }
                __init(float v) { a = v; }
                property int p { get { return 0; } }
                struct Nested { float inner; }
            }",
        );
        let s = symbols.types.iter().find(|t| t.label == "S").unwrap();
        match &s.data {
            ShaderSymbolData::Struct {
                constructors,
                members,
                methods,
            } => {
                let members: Vec<&str> = members
                    .iter()
                    .map(|m| m.parameters.label.as_str())
                    .collect();
                assert_eq!(members, vec!["a", "b", "p"]);
                let methods: Vec<&str> = methods.iter().map(|m| m.label.as_str()).collect();
                assert_eq!(methods, vec!["m"]);
                assert_eq!(constructors.len(), 1);
                assert_eq!(constructors[0].parameters[0].label, "v");
            }
            data => panic!("Not a struct: {:#?}", data),
        }
        // Nested struct is parsed separately.
        let nested = symbols.types.iter().find(|t| t.label == "Nested").unwrap();
        match &nested.data {
            ShaderSymbolData::Struct { members, .. } => {
                assert_eq!(members.len(), 1);
                assert_eq!(members[0].parameters.label, "inner");
            }
            data => panic!("Not a struct: {:#?}", data),
        }
    }

    #[test]
    fn interface_parser() {
        let symbols = parse(
            &SlangStructTreeParser::new(SlangStructKind::Interface),
            "interface IFoo { float get(int i); associatedtype T; }",
        );
        assert_eq!(symbols.types.len(), 1);
        assert_eq!(symbols.types[0].label, "IFoo");
        match &symbols.types[0].data {
            ShaderSymbolData::Struct { methods, .. } => {
                assert_eq!(methods.len(), 1);
                assert_eq!(methods[0].label, "get");
                assert_eq!(methods[0].signature.returnType, "float");
                assert_eq!(methods[0].signature.parameters[0].label, "i");
            }
            data => panic!("Not a struct: {:#?}", data),
        }
    }

    #[test]
    fn enum_parser() {
        let symbols = parse(
            &SlangEnumTreeParser {},
            "enum E { A = 0, B, C = 4 }
            enum class E2 { D }",
        );
        assert_eq!(symbols.types.len(), 2);
        match &symbols.types[0].data {
            ShaderSymbolData::Enum { values } => {
                let values: Vec<(&str, Option<&str>)> = values
                    .iter()
                    .map(|v| (v.label.as_str(), v.value.as_deref()))
                    .collect();
                assert_eq!(
                    values,
                    vec![("A", Some("0")), ("B", None), ("C", Some("4"))]
                );
            }
            data => panic!("Not an enum: {:#?}", data),
        }
        assert_eq!(symbols.types[1].label, "E2");
    }

    #[test]
    fn call_expression_parser() {
        let symbols = parse(
            &SlangCallExpressionTreeParser {},
            "void main() { h(1.0, b, c); gen<S>(s); }",
        );
        let calls: Vec<(&str, usize)> = symbols
            .call_expression
            .iter()
            .map(|c| match &c.data {
                ShaderSymbolData::CallExpression { parameters, .. } => {
                    (c.label.as_str(), parameters.len())
                }
                data => panic!("Not a call: {:#?}", data),
            })
            .collect();
        assert_eq!(calls, vec![("h", 3), ("gen", 1)]);
    }
}
