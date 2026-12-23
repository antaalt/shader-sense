//! Main entry point to inspect symbols from a file
use std::{cell::RefCell, path::Path, rc::Rc};

use tree_sitter::{Query, QueryCursor, StreamingIterator};

use crate::{
    position::{ShaderFileRange, ShaderPosition, ShaderRange},
    shader::{ShaderCompilationParams, ShaderParams, ShadingLanguage, ShadingLanguageTag},
    shader_error::{ShaderDiagnostic, ShaderDiagnosticSeverity, ShaderError},
    symbols::{
        glsl::create_glsl_symbol_provider,
        hlsl::create_hlsl_symbol_provider,
        shader_module_parser::get_tree_sitter_language,
        symbol_parser::{get_name, ShaderWordRange},
        symbols::{ShaderParameter, ShaderSignature, ShaderSymbolData, ShaderSymbolMode},
        wgsl::create_wgsl_symbol_provider,
    },
};

use super::{
    prepocessor::{
        ShaderPreprocessor, ShaderPreprocessorContext, ShaderPreprocessorDefine,
        ShaderPreprocessorInclude, ShaderPreprocessorMode,
    },
    shader_module::{ShaderModule, ShaderModuleHandle, ShaderSymbols},
    shader_module_parser::ShaderModuleParser,
    symbol_list::ShaderSymbolList,
    symbol_parser::{
        ShaderSymbolListBuilder, SymbolRegionFinder, SymbolTreeParser,
        SymbolTreePreprocessorParser, SymbolWordProvider,
    },
    symbols::{ShaderNamespace, ShaderScope, ShaderSymbol},
};

/// A symbol provider is responsible of querying a file using tree-sitter AST in order to find all [`ShaderSymbol`] and return them to user as a [`ShaderSymbolList`]
/// It performs on a [`ShaderModule`] which need to be created by a [`ShaderModuleParser`]
pub struct SymbolProvider {
    symbol_parsers: Vec<(Box<dyn SymbolTreeParser>, tree_sitter::Query)>,
    shading_language: ShadingLanguage,
    scope_query: Query,
    namespace_query: Option<Query>,
    error_query: Query,
    macro_struct_query: Option<Query>,

    preprocessor_parsers: Vec<(Box<dyn SymbolTreePreprocessorParser>, tree_sitter::Query)>,
    region_finder: Box<dyn SymbolRegionFinder>,
    word_provider: Box<dyn SymbolWordProvider>,

    // cache
    postprocess_identifier_regex: regex::Regex,
    postprocess_pasting_regex: regex::Regex,
}

pub type SymbolIncludeCallback<'a> =
    dyn FnMut(&ShaderPreprocessorInclude) -> Result<Option<ShaderModuleHandle>, ShaderError> + 'a;

pub fn default_include_callback<T: ShadingLanguageTag>(
    include: &ShaderPreprocessorInclude,
) -> Result<Option<ShaderModuleHandle>, ShaderError> {
    let mut shader_module_parser = ShaderModuleParser::from_shading_language(T::get_language());
    let include_module = shader_module_parser.create_module(
        &include.get_absolute_path(),
        std::fs::read_to_string(&include.get_absolute_path())
            .unwrap()
            .as_str(),
    )?;
    Ok(Some(Rc::new(RefCell::new(include_module))))
}

pub struct ProxyTree {
    text: String,
    parser: tree_sitter::Parser,
    tree: tree_sitter::Tree,
}

/// Proxy tree to quickly parse small strings without recreating a whole tree.
impl ProxyTree {
    pub fn new(lang: &tree_sitter::Language) -> Self {
        let mut tree_sitter_parser = tree_sitter::Parser::new();
        tree_sitter_parser
            .set_language(lang)
            .expect("Error loading grammar");

        Self {
            text: "".into(),
            tree: tree_sitter_parser.parse("", None).unwrap(),
            parser: tree_sitter_parser,
        }
    }
    pub fn parse(&mut self, text: &str) -> Option<&tree_sitter::Tree> {
        let old_end_position = ShaderRange::whole(&self.text).end;
        let new_end_position = ShaderRange::whole(&text).end;
        self.tree.edit(&tree_sitter::InputEdit {
            start_byte: 0,
            old_end_byte: self.text.len(), // Should use byte_offset instead
            new_end_byte: text.len(),
            start_position: tree_sitter::Point::new(0, 0),
            old_end_position: tree_sitter::Point::new(
                old_end_position.line as usize,
                old_end_position.pos as usize,
            ),
            new_end_position: tree_sitter::Point::new(
                new_end_position.line as usize,
                new_end_position.pos as usize,
            ),
        });
        self.text = text.into();
        self.tree = self.parser.parse(&self.text, Some(&self.tree))?;
        Some(&self.tree)
    }
}

impl SymbolProvider {
    pub fn glsl() -> Self {
        create_glsl_symbol_provider()
    }
    pub fn hlsl() -> Self {
        create_hlsl_symbol_provider()
    }
    pub fn wgsl() -> Self {
        create_wgsl_symbol_provider()
    }
    pub fn from_shading_language(shading_language: ShadingLanguage) -> Self {
        match shading_language {
            ShadingLanguage::Wgsl => Self::wgsl(),
            ShadingLanguage::Hlsl => Self::hlsl(),
            ShadingLanguage::Glsl => Self::glsl(),
        }
    }
    pub(crate) fn new(
        shading_language: ShadingLanguage,
        parsers: Vec<Box<dyn SymbolTreeParser>>,
        preprocessor_parsers: Vec<Box<dyn SymbolTreePreprocessorParser>>,
        region_finder: Box<dyn SymbolRegionFinder>,
        word_provider: Box<dyn SymbolWordProvider>,
    ) -> Self {
        let scope_query = r#"(compound_statement
            "{"? @scope.start
            "}"? @scope.end
        ) @scope"#;
        let namespace_query = r#"(namespace_definition
            name: (namespace_identifier) @namespace.name
            body: (declaration_list
                "{"? @namespace.scope.start
                "}"? @namespace.scope.end
            ) @namespace.scope
        )"#;
        let error_query = r#"(ERROR) @error"#;
        // `MACRO Name { ... }` is parsed as a function without parameters list.
        let macro_struct_query = r#"(function_definition
            type: (type_identifier) @struct.macro
            declarator: (identifier) @struct.name
            body: (compound_statement) @struct.body
        )"#;
        let language = get_tree_sitter_language(shading_language);
        Self {
            shading_language,
            symbol_parsers: parsers
                .into_iter()
                .map(|e| {
                    // Cache query
                    let query = Query::new(&language, e.get_query().as_str()).unwrap();
                    (e, query)
                })
                .collect(),
            scope_query: tree_sitter::Query::new(&language, scope_query).unwrap(),
            namespace_query: if shading_language == ShadingLanguage::Hlsl {
                Some(tree_sitter::Query::new(&language, namespace_query).unwrap())
            } else {
                None
            },
            error_query: tree_sitter::Query::new(&language, error_query).unwrap(),
            macro_struct_query: match shading_language {
                ShadingLanguage::Hlsl | ShadingLanguage::Glsl => {
                    Some(tree_sitter::Query::new(&language, macro_struct_query).unwrap())
                }
                ShadingLanguage::Wgsl => None, // No macro.
            },
            preprocessor_parsers: preprocessor_parsers
                .into_iter()
                .map(|e| {
                    // Cache query
                    let query = Query::new(&language, e.get_query().as_str()).unwrap();
                    (e, query)
                })
                .collect(),
            region_finder: region_finder,
            word_provider,
            // cache
            postprocess_identifier_regex: regex::Regex::new(r"[A-Za-z_][A-Za-z0-9_]*").unwrap(),
            postprocess_pasting_regex: regex::Regex::new(r"\s*##\s*").unwrap(),
        }
    }
    pub fn query_file_scopes(&self, shader_module: &ShaderModule) -> Vec<ShaderScope> {
        // Should be per lang instead.
        // TODO: wgsl ?
        let mut query_cursor = QueryCursor::new();
        let mut scopes = Vec::new();
        let mut all_matches = query_cursor.matches(
            &self.scope_query,
            shader_module.tree.root_node(),
            shader_module.content.as_bytes(),
        );
        while let Some(symbol_match) = all_matches.next() {
            scopes.push(match symbol_match.captures.len() {
                // one body
                1 => ShaderScope::new(ShaderRange::from(symbol_match.captures[0].node.range())),
                // a bit weird, a body and single curly brace ? mergin them to be safe.
                2 => ShaderScope::new(ShaderRange::join(
                    ShaderRange::from(symbol_match.captures[0].node.range()),
                    ShaderRange::from(symbol_match.captures[1].node.range()),
                )),
                // Remove curly braces from scope.
                3 => {
                    let curly_start = symbol_match.captures[1].node.range();
                    let curly_end = symbol_match.captures[2].node.range();
                    ShaderScope::new(ShaderRange::from(tree_sitter::Range {
                        start_byte: curly_start.end_byte,
                        end_byte: curly_end.start_byte,
                        start_point: curly_start.end_point,
                        end_point: curly_end.start_point,
                    }))
                }
                _ => unreachable!("Query should not return more than 3 match."),
            });
        }
        // Namespaces are only supported in HLSL.
        if let Some(namespace_query) = &self.namespace_query {
            let mut query_cursor = QueryCursor::new();
            let mut all_namespace_matches = query_cursor.matches(
                namespace_query,
                shader_module.tree.root_node(),
                shader_module.content.as_bytes(),
            );
            while let Some(symbol_match) = all_namespace_matches.next() {
                scopes.push(match symbol_match.captures.len() {
                    // one body
                    2 => ShaderScope::new_namespace(
                        ShaderRange::from(symbol_match.captures[1].node.range()),
                        get_name(&shader_module.content, symbol_match.captures[0].node).into(),
                    ),
                    // a bit weird, a body and single curly brace ? mergin them to be safe.
                    3 => ShaderScope::new_namespace(
                        ShaderRange::join(
                            ShaderRange::from(symbol_match.captures[1].node.range()),
                            ShaderRange::from(symbol_match.captures[2].node.range()),
                        ),
                        get_name(&shader_module.content, symbol_match.captures[0].node).into(),
                    ),
                    // Remove curly braces from scope.
                    4 => {
                        let curly_start = symbol_match.captures[2].node.range();
                        let curly_end = symbol_match.captures[3].node.range();
                        ShaderScope::new_namespace(
                            ShaderRange::from(tree_sitter::Range {
                                start_byte: curly_start.end_byte,
                                end_byte: curly_end.start_byte,
                                start_point: curly_start.end_point,
                                end_point: curly_end.start_point,
                            }),
                            get_name(&shader_module.content, symbol_match.captures[0].node).into(),
                        )
                    }
                    _ => unreachable!("Query should not return more than 3 match."),
                });
            }
        }
        // Nested matches are returned before their parent, sort them so that scope stacks go from outer to inner.
        scopes.sort_by(|lhs, rhs| lhs.range.start.cmp(&rhs.range.start));
        scopes
    }
    pub fn query_symbols_with_context<'a>(
        &self,
        shader_module: &ShaderModule,
        context: &mut ShaderPreprocessorContext,
        shader_params: &ShaderCompilationParams,
        include_callback: &'a mut SymbolIncludeCallback<'a>,
        old_symbols: Option<ShaderSymbols>,
    ) -> Result<ShaderSymbols, ShaderError> {
        // Either we create it from context, or we store it in context (no need to store 2 ref to it).
        let preprocessor = self.query_preprocessor(
            shader_module,
            context,
            &shader_params,
            include_callback,
            old_symbols,
        )?;
        let mut symbol_list = if let ShaderPreprocessorMode::OnceVisited = preprocessor.mode {
            ShaderSymbolList::default() // if once, no symbols.
        } else {
            // TODO: should not always need to recompute this.
            let mut symbol_list = self.query_file_symbols(shader_module, &shader_params)?;
            if shader_params.experimental_macro_expansion {
                self.expand_macro_structs(
                    shader_module,
                    &mut symbol_list,
                    &preprocessor,
                    context,
                    shader_params,
                );
            }
            symbol_list
        };
        if shader_params.experimental_macro_expansion {
            self.postprocess_symbols(
                &shader_module.file_path,
                &mut symbol_list,
                &preprocessor,
                shader_params,
            );
        }
        Ok(ShaderSymbols {
            file_path: shader_module.file_path.clone(),
            preprocessor,
            symbol_list,
        })
    }
    // Check if the macro used at given position stands for the struct keyword,
    // with or without attributes: `#define SHADER_STRUCT struct alignas(16)`
    fn is_struct_macro(
        name: &str,
        position: &ShaderPosition,
        file_path: &Path,
        preprocessor: &ShaderPreprocessor,
        context: &ShaderPreprocessorContext,
    ) -> bool {
        const MAX_DEPTH: usize = 5; // Macro might be defined with another macro.
        let mut name = name;
        for _ in 0..MAX_DEPTH {
            // Last definition in this file before its usage, or the last one from includes & config.
            let define = preprocessor
                .defines
                .iter()
                .rev()
                .find(|define| define.get_name() == name && define.get_range().end <= *position)
                .map(|define| define.get_symbol())
                .or_else(|| {
                    context.get_defines().iter().rev().find(|define| {
                        define.label == name
                            && define
                                .mode
                                .map_runtime()
                                .map_or(true, |runtime| runtime.file_path != file_path)
                    })
                });
            let value = match define.map(|define| &define.data) {
                Some(ShaderSymbolData::Macro { value, parameters }) if parameters.is_empty() => {
                    value.trim_start()
                }
                _ => return false,
            };
            let keyword_end = value
                .find(|c: char| !c.is_alphanumeric() && c != '_')
                .unwrap_or(value.len());
            match &value[..keyword_end] {
                "struct" => return true,
                keyword => name = keyword,
            }
        }
        false
    }
    // Struct whose keyword is behind a macro (`SHADER_STRUCT Name { ... };`) are parsed as a function
    // by tree-sitter. Parse them again with the struct keyword instead.
    fn expand_macro_structs(
        &self,
        shader_module: &ShaderModule,
        symbol_list: &mut ShaderSymbolList,
        preprocessor: &ShaderPreprocessor,
        context: &ShaderPreprocessorContext,
        shader_params: &ShaderCompilationParams,
    ) {
        const STRUCT_KEYWORD: &str = "struct";
        let Some(macro_struct_query) = &self.macro_struct_query else {
            return;
        };
        // Created only if there is a struct to expand.
        let mut cache: Option<(ProxyTree, Vec<ShaderScope>)> = None;
        let mut query_cursor = QueryCursor::new();
        let mut all_matches = query_cursor.matches(
            macro_struct_query,
            shader_module.tree.root_node(),
            shader_module.content.as_bytes(),
        );
        while let Some(symbol_match) = all_matches.next() {
            let macro_node = symbol_match.captures[0].node;
            let name_range = ShaderRange::from(symbol_match.captures[1].node.range());
            let body_node = symbol_match.captures[2].node;
            if !Self::is_struct_macro(
                get_name(&shader_module.content, macro_node),
                &ShaderPosition::from(macro_node.range().start_point),
                &shader_module.file_path,
                preprocessor,
                context,
            ) {
                continue;
            }
            // Pad the struct so that everything after the macro keeps its position in the file.
            // The keyword might be longer than the macro, so put it on the previous line if any.
            let macro_end = macro_node.range().end_point;
            let padding = if macro_end.row > 0 {
                format!(
                    "{}{}\n{}",
                    "\n".repeat(macro_end.row - 1),
                    STRUCT_KEYWORD,
                    " ".repeat(macro_end.column)
                )
            } else if macro_end.column >= STRUCT_KEYWORD.len() {
                format!("{:>width$}", STRUCT_KEYWORD, width = macro_end.column)
            } else {
                continue; // No room for the keyword.
            };
            let content = format!(
                "{}{}",
                padding,
                &shader_module.content[macro_node.end_byte()..body_node.end_byte()]
            );
            let (proxy_tree, scopes) = cache.get_or_insert_with(|| {
                (
                    ProxyTree::new(&get_tree_sitter_language(self.shading_language)),
                    self.query_file_scopes(shader_module),
                )
            });
            let Some(tree) = proxy_tree.parse(&content).cloned() else {
                continue;
            };
            let struct_module = ShaderModule {
                file_path: shader_module.file_path.clone(),
                content,
                tree,
            };
            // Symbols nested in the struct are already in the list, only the struct itself is missing.
            let struct_symbol = self
                .query_tree_symbols(&struct_module, scopes, shader_params)
                .types
                .into_iter()
                .find(|ty| {
                    ty.mode
                        .map_runtime()
                        .map_or(false, |runtime| runtime.range == name_range)
                });
            let Some(struct_symbol) = struct_symbol else {
                continue;
            };
            // Members & methods were parsed as variables & functions, remove them.
            if let ShaderSymbolData::Struct {
                members, methods, ..
            } = &struct_symbol.data
            {
                let is_not_in = |symbol: &ShaderSymbol, ranges: &Vec<&ShaderRange>| {
                    symbol
                        .mode
                        .map_runtime()
                        .map_or(true, |runtime| !ranges.contains(&&runtime.range))
                };
                let member_ranges = members
                    .iter()
                    .filter_map(|m| m.parameters.range.as_ref())
                    .collect();
                let method_ranges = methods.iter().filter_map(|m| m.range.as_ref()).collect();
                symbol_list
                    .variables
                    .retain(|symbol| is_not_in(symbol, &member_ranges));
                symbol_list
                    .functions
                    .retain(|symbol| is_not_in(symbol, &method_ranges));
            }
            symbol_list.types.push(struct_symbol);
        }
    }
    pub fn postprocess_symbols(
        &self,
        file_path: &Path,
        symbol_list: &mut ShaderSymbolList,
        preprocessor: &ShaderPreprocessor,
        shader_compilation_params: &ShaderCompilationParams,
    ) {
        debug_assert!(
            shader_compilation_params.experimental_macro_expansion,
            "This should only be reached if feature is enabled."
        );
        // TODO: might need to be moved to HLSL / GLSL folder instead.
        match self.shading_language {
            // This is mostly designed for HLSL & GLSL
            ShadingLanguage::Wgsl => return,
            ShadingLanguage::Hlsl | ShadingLanguage::Glsl => {}
        }
        // A preprocess step that filter out and develop content.
        let mut tree = ProxyTree::new(&get_tree_sitter_language(self.shading_language));
        let mut expand_symbol_list = |call_expressions: &Vec<ShaderSymbol>| {
            let mut new_symbols = ShaderSymbolList::default();
            for call_expression in call_expressions {
                if let ShaderSymbolData::CallExpression {
                    label: _,
                    range: call_range,
                    parameters: call_parameters,
                } = &call_expression.data
                {
                    let expressions = preprocessor
                        .defines
                        .iter()
                        .filter(|define| define.get_name() == &call_expression.label);
                    for expression in expressions {
                        if let (Some(value), Some(macro_parameters)) =
                            (expression.get_value(), expression.get_parameters())
                        {
                            // Really basic macro parser.
                            fn parse_macro(
                                value: &str,
                                args: &Vec<(String, String)>,
                                identifier_regex: &regex::Regex,
                                pasting_regex: &regex::Regex,
                            ) -> String {
                                // Remove \ that allow new line break in macro.
                                let formatted_value = value.replace("\\", "");
                                // Replace arguments
                                let mut formatted_value = identifier_regex
                                    .replace_all(&formatted_value, |captures: &regex::Captures| {
                                        let word = &captures[0];
                                        args.iter()
                                            .find(|(name, _)| name == word)
                                            .map(|(_, arg)| arg.clone())
                                            .unwrap_or_else(|| word.to_string())
                                    })
                                    .into_owned();
                                // Token pasting, now that parameters are replaced: Vertex##Data -> VertexData
                                formatted_value =
                                    pasting_regex.replace_all(&formatted_value, "").into_owned();
                                // replace "##value" or "value##" by the value of parameter
                                // replace "value" by the value of parameter
                                // TODO: replace __VA_ARGS__ and other specific macros.
                                formatted_value
                            }
                            if macro_parameters.len() != call_parameters.len() {
                                // Macro do not match.
                                continue;
                            }
                            let parameters = call_parameters
                                .iter()
                                .zip(macro_parameters.iter())
                                .map(|((call_parameter, _), macro_parameter)| {
                                    (macro_parameter.clone(), call_parameter.clone())
                                })
                                .collect();

                            let formatted_value = parse_macro(
                                value,
                                &parameters,
                                &self.postprocess_identifier_regex,
                                &self.postprocess_pasting_regex,
                            );
                            if let Some(tree) = tree.parse(&formatted_value) {
                                let module = ShaderModule {
                                    file_path: file_path.into(),
                                    content: formatted_value.clone(),
                                    tree: tree.clone(), // TODO: ref somehow this should be done by proxy tree.
                                };
                                if let Ok(mut macro_symbols) = self.query_file_symbols(
                                    &module,
                                    &ShaderCompilationParams {
                                        entry_point: None, // Remove the entry point.
                                        shader_stage: shader_compilation_params.shader_stage,
                                        experimental_macro_expansion: shader_compilation_params
                                            .experimental_macro_expansion,
                                        hlsl: shader_compilation_params.hlsl.clone(),
                                        glsl: shader_compilation_params.glsl.clone(),
                                        wgsl: shader_compilation_params.wgsl.clone(),
                                    },
                                ) {
                                    // Fix line of declaration.
                                    macro_symbols.for_each_mut(|_ty, symbol| {
                                        // Update main range
                                        if let ShaderSymbolMode::Runtime(mode) = &mut symbol.mode {
                                            mode.range = call_range.clone();
                                        } else {
                                            unreachable!();
                                        }
                                        // TODO: hack to update inside values range.
                                        // Should have some way to easily offset ranges...
                                        fn move_parameters(
                                            parameters: &mut [ShaderParameter],
                                            range: &ShaderRange,
                                        ) {
                                            for parameter in parameters {
                                                if let Some(parameter_range) = &mut parameter.range
                                                {
                                                    *parameter_range = range.clone();
                                                }
                                            }
                                        }
                                        fn move_signatures(
                                            signatures: &mut [ShaderSignature],
                                            range: &ShaderRange,
                                        ) {
                                            for signature in signatures {
                                                move_parameters(&mut signature.parameters, range);
                                            }
                                        }
                                        match &mut symbol.data {
                                            ShaderSymbolData::Types { constructors } => {
                                                move_signatures(constructors, call_range)
                                            }
                                            ShaderSymbolData::Struct {
                                                constructors,
                                                members,
                                                methods,
                                            } => {
                                                move_signatures(constructors, call_range);
                                                for member in members {
                                                    if let Some(range) =
                                                        &mut member.parameters.range
                                                    {
                                                        *range = call_range.clone();
                                                    }
                                                }
                                                for method in methods {
                                                    if let Some(range) = &mut method.range {
                                                        *range = call_range.clone();
                                                    }
                                                    move_parameters(
                                                        &mut method.signature.parameters,
                                                        call_range,
                                                    );
                                                }
                                            }
                                            ShaderSymbolData::Functions { signatures }
                                            | ShaderSymbolData::Method { signatures, .. } => {
                                                move_signatures(signatures, call_range)
                                            }
                                            ShaderSymbolData::Enum { values } => {
                                                for value in values {
                                                    if let Some(range) = &mut value.range {
                                                        *range = call_range.clone();
                                                    }
                                                }
                                            }
                                            ShaderSymbolData::CallExpression {
                                                range,
                                                parameters,
                                                ..
                                            } => {
                                                *range = call_range.clone();
                                                for (_, parameter_range) in parameters {
                                                    *parameter_range = call_range.clone();
                                                }
                                            }
                                            // No range in their data.
                                            ShaderSymbolData::Constants { .. }
                                            | ShaderSymbolData::Parameter { .. }
                                            | ShaderSymbolData::Keyword {}
                                            | ShaderSymbolData::Variables { .. }
                                            | ShaderSymbolData::Include { .. }
                                            | ShaderSymbolData::Macro { .. } => {}
                                        }
                                    });
                                    new_symbols.append(macro_symbols);
                                } else {
                                }
                            } else {
                                // failed to parse macro value. Ignore.
                            }
                        } else {
                            // no value for macro. Ignore.
                        }
                    }
                } else {
                    unreachable!("call expression is not a call expression")
                }
            }
            new_symbols
        };
        let new_symbols = expand_symbol_list(&symbol_list.call_expression);
        // Look for nested symbols inside expressions. Up to depth of 5.
        let mut nested_call_expressions = new_symbols.call_expression.clone();
        symbol_list.append(new_symbols);
        if nested_call_expressions.len() > 0 {
            for _ in 0..5 {
                let new_nested_symbols = expand_symbol_list(&nested_call_expressions);
                nested_call_expressions = new_nested_symbols.call_expression.clone();
                symbol_list.append(new_nested_symbols);
                if nested_call_expressions.len() == 0 {
                    break;
                }
            }
        }
    }
    pub fn query_symbols<'a>(
        &self,
        shader_module: &ShaderModule,
        shader_params: ShaderParams,
        include_callback: &'a mut SymbolIncludeCallback<'a>,
        old_symbols: Option<ShaderSymbols>,
    ) -> Result<ShaderSymbols, ShaderError> {
        let mut context =
            ShaderPreprocessorContext::main(&shader_module.file_path, shader_params.context);
        self.query_symbols_with_context(
            shader_module,
            &mut context,
            &shader_params.compilation,
            include_callback,
            old_symbols,
        )
    }
    pub(super) fn process_include<'a>(
        &self,
        context: &mut ShaderPreprocessorContext,
        include: &mut ShaderPreprocessorInclude,
        shader_params: &ShaderCompilationParams,
        include_callback: &'a mut SymbolIncludeCallback<'a>,
        old_symbols: Option<ShaderSymbols>,
    ) -> Result<(), ShaderError> {
        if context.increase_depth() {
            // Get module handle using callback.
            let result = match include_callback(&include) {
                Ok(include_module_handle) => match include_module_handle {
                    Some(include_module_handle) => {
                        // Include found, deal with it.
                        let module = RefCell::borrow(&include_module_handle);
                        match self.query_symbols_with_context(
                            &module,
                            context,
                            shader_params,
                            include_callback,
                            old_symbols,
                        ) {
                            Ok(cache) => {
                                include.cache = Some(cache);
                                Ok(())
                            }
                            Err(err) => Err(err),
                        }
                    }
                    None => {
                        // Include not found.
                        Err(ShaderError::SymbolQueryError(
                            format!("Failed to find include {}", include.get_relative_path()),
                            include
                                .get_range()
                                .clone()
                                .into_file(include.get_absolute_path().into()),
                        ))
                    }
                },
                Err(err) => Err(err),
            };
            context.decrease_depth();
            assert!(
                include.cache.is_some(),
                "Failed to compute cache for file {}",
                include.get_absolute_path().display()
            );
            result
        } else {
            // Set empty symbols to avoid crash when getting symbols.
            include.cache = Some(ShaderSymbols::empty(include.get_absolute_path()));
            // Notify
            return Err(ShaderError::SymbolQueryError(
                format!(
                    "Include {} reached maximum include depth",
                    include.get_relative_path()
                ),
                include
                    .get_range()
                    .clone()
                    .into_file(include.get_absolute_path().into()),
            ));
        }
    }
    fn query_preprocessor<'a>(
        &self,
        shader_module: &ShaderModule,
        context: &'a mut ShaderPreprocessorContext,
        shader_params: &ShaderCompilationParams,
        include_callback: &'a mut SymbolIncludeCallback<'a>,
        old_symbols: Option<ShaderSymbols>,
    ) -> Result<ShaderPreprocessor, ShaderError> {
        let mut preprocessor = ShaderPreprocessor::new(context.clone());

        // Check if context dirty and we need a recompute
        // or if we can reuse old_symbols instead.
        let is_dirty = match &old_symbols {
            Some(old_symbol) => old_symbol
                .get_preprocessor()
                .context
                .is_dirty(&shader_module.file_path, &context),
            None => true, // No old_symbol.
        };
        if is_dirty {
            // Recompute everything as its dirty.
            for parser in &self.preprocessor_parsers {
                let mut query_cursor = QueryCursor::new();
                let mut all_matches = query_cursor.matches(
                    &parser.1,
                    shader_module.tree.root_node(),
                    shader_module.content.as_bytes(),
                );
                while let Some(symbol_match) = all_matches.next() {
                    parser.0.process_match(
                        symbol_match,
                        &shader_module.file_path,
                        &shader_module.content,
                        &mut preprocessor,
                        context,
                    );
                }
            }
            // Check pragma once macro.
            if preprocessor.mode == ShaderPreprocessorMode::OnceVisited {
                // Return a clean preprocessor.
                let mut empty_preprocessor = ShaderPreprocessor::new(context.clone());
                empty_preprocessor.mode = preprocessor.mode;
                return Ok(empty_preprocessor);
            }
            // Query regions.
            // Will filter includes & defines in inactive regions
            preprocessor.regions = self.region_finder.query_regions_in_node(
                shader_module,
                self,
                shader_params,
                shader_module.tree.root_node(),
                &mut preprocessor,
                context,
                include_callback,
                old_symbols,
            )?;
            // Add errors
            let mut query_error_cursor = QueryCursor::new();
            let mut all_matches = query_error_cursor.matches(
                &self.error_query,
                shader_module.tree.root_node(),
                shader_module.content.as_bytes(),
            );
            while let Some(symbol_match) = all_matches.next() {
                preprocessor.diagnostics.push(ShaderDiagnostic {
                    severity: ShaderDiagnosticSeverity::Warning,
                    error:
                        "Failed to parse this code. Some symbols might be missing from providers."
                            .into(),
                    range: ShaderFileRange::from(
                        shader_module.file_path.clone(),
                        ShaderRange::from(symbol_match.captures[0].node.range()),
                    ),
                });
            }
            Ok(preprocessor)
        } else {
            // Retrieve old symbol, maintain context up to date
            let mut old_symbols = old_symbols.unwrap();
            let included_preprocessor = old_symbols.get_preprocessor_mut();
            let included_includes: Vec<&mut ShaderPreprocessorInclude> =
                included_preprocessor.includes.iter_mut().collect();
            let mut last_position = ShaderPosition::zero();
            for included_include in included_includes {
                // Append directory stack and defines.
                context.push_directory_stack(included_include.get_absolute_path());
                context.append_defines(
                    included_preprocessor
                        .defines
                        .iter()
                        .filter(|define| {
                            let range = define.get_range();
                            range.start >= last_position
                                && range.end <= included_include.get_range().start
                        })
                        .cloned()
                        .collect::<Vec<ShaderPreprocessorDefine>>(),
                );
                // Here we take old include cache as we want to compute it.
                let old_include_cache = included_include.cache.take();
                self.process_include(
                    context,
                    included_include,
                    shader_params,
                    include_callback,
                    old_include_cache,
                )?;
                last_position = included_include.get_range().end.clone();
            }
            // Add all defines after last include to context
            let define_left = included_preprocessor
                .defines
                .iter_mut()
                .filter(|define| {
                    let range = define.get_range();
                    range.start > last_position
                })
                .map(|d| d.clone())
                .collect::<Vec<ShaderPreprocessorDefine>>();
            context.append_defines(define_left);
            Ok(old_symbols.preprocessor)
        }
    }
    fn query_file_symbols(
        &self,
        shader_module: &ShaderModule,
        shader_compilation_params: &ShaderCompilationParams,
    ) -> Result<ShaderSymbolList, ShaderError> {
        // Symbols store their namespaces in their scope stack, visibility is checked when filtering them.
        let scopes = self.query_file_scopes(shader_module);
        let mut symbol_list =
            self.query_tree_symbols(shader_module, &scopes, shader_compilation_params);
        // Store namespace blocks with their full path. Scopes are in document order, so outer namespaces come first.
        symbol_list.namespaces = scopes
            .iter()
            .filter(|scope| scope.namespace.is_some())
            .map(|namespace_scope| ShaderNamespace {
                file_path: shader_module.file_path.clone(),
                path: scopes
                    .iter()
                    .filter(|scope| scope.range.contain_bounds(&namespace_scope.range))
                    .filter_map(|scope| scope.namespace.clone())
                    .collect(),
                range: namespace_scope.range.clone(),
            })
            .collect();
        Ok(symbol_list)
    }
    // Query symbols from the tree, using scopes of the file it belongs to.
    fn query_tree_symbols(
        &self,
        shader_module: &ShaderModule,
        scopes: &Vec<ShaderScope>,
        shader_compilation_params: &ShaderCompilationParams,
    ) -> ShaderSymbolList {
        let filter_symbol = |symbol: &ShaderSymbol| -> bool {
            // Dont filter inactive regions here on parsing, to avoid recomputing all symbols on regions update.
            match &symbol.requirement {
                Some(requirement) => requirement.is_met(shader_compilation_params),
                None => true, // Not filtered
            }
        };
        let mut symbol_list_builder = ShaderSymbolListBuilder::new(&filter_symbol);
        for parser in &self.symbol_parsers {
            let mut query_cursor = QueryCursor::new();
            let mut all_matches = query_cursor.matches(
                &parser.1,
                shader_module.tree.root_node(),
                shader_module.content.as_bytes(),
            );
            while let Some(symbol_match) = all_matches.next() {
                parser.0.process_match(
                    symbol_match,
                    &shader_module.file_path,
                    &shader_module.content,
                    scopes,
                    &mut symbol_list_builder,
                );
            }
        }
        symbol_list_builder.get_shader_symbol_list()
    }
    pub fn get_word_range_at_position(
        &self,
        shader_module: &ShaderModule,
        position: &ShaderPosition,
    ) -> Result<ShaderWordRange, ShaderError> {
        self.word_provider.find_word_at_position_in_node(
            shader_module,
            shader_module.tree.root_node(),
            position,
        )
    }
}
