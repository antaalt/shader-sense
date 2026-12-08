use tree_sitter::{Query, QueryCursor, StreamingIterator};

use crate::{
    position::{ShaderFileRange, ShaderPosition, ShaderRange},
    shader::{ShaderCompilationParams, ShadingLanguage},
    shader_error::{ShaderDiagnostic, ShaderDiagnosticSeverity, ShaderError},
    symbols::{
        condition::{ShaderCondition, ShaderConditionResolver},
        intrinsics::ShaderIntrinsics,
        prepocessor::{
            ShaderPreprocessor, ShaderPreprocessorContext, ShaderPreprocessorDefine,
            ShaderPreprocessorInclude, ShaderRegion, ShaderRegionCondition,
        },
        shader_module::{ShaderModule, ShaderSymbols},
        shader_module_parser::get_tree_sitter_language,
        symbol_parser::{get_name, SymbolRegionFinder},
        symbol_provider::{ProxyTree, SymbolIncludeCallback, SymbolProvider},
        symbols::ShaderSymbolData,
    },
};

// Some nice query resources
// https://davisvaughan.github.io/r-tree-sitter/reference/query-matches-and-captures.html
// https://parsiya.net/blog/knee-deep-tree-sitter-queries/
// Check https://github.com/tree-sitter/tree-sitter-cpp/blob/master/src/grammar.json & grammar.json to inspect how node are layout
// All symbols details can be found here
// https://github.com/tree-sitter/tree-sitter-cpp/blob/master/src/grammar.json
// Here the goal is mostly to compute #if regions & mark them as active or not
// This try resolving condition using macros through tree sitter.

macro_rules! assert_tree_sitter {
    ($file_path:expr, $condition:expr) => {
        if !$condition {
            return Err(ShaderError::InternalErr(format!(
                "Unexpected query failure {}:{} at : {}",
                file!(),
                line!(),
                $file_path.display(),
            )));
        }
    };
}
macro_rules! assert_field_name {
    ($file_path:expr, $cursor:expr, $value:expr) => {
        match $cursor.field_name() {
            Some(field_name) => {
                if field_name != $value {
                    return Err(ShaderError::SymbolQueryError(
                        format!(
                            "Unexpected query field name \"{}\" (at {}:{})",
                            field_name,
                            file!(),
                            line!(),
                        ),
                        ShaderFileRange::from(
                            $file_path.clone(),
                            ShaderRange::from($cursor.node().range()),
                        ),
                    ));
                }
            }
            None => {
                return Err(ShaderError::SymbolQueryError(
                    format!("Missing query field name (at {}:{})", file!(), line!(),),
                    ShaderFileRange::from(
                        $file_path.clone(),
                        ShaderRange::from($cursor.node().range()),
                    ),
                ));
            }
        }
    };
}
pub struct HlslSymbolRegionFinder {
    shading_language: ShadingLanguage,
    query_if: tree_sitter::Query,
}

/// Resolve macros of a condition from the preprocessor context.
struct HlslConditionResolver<'a> {
    proxy_tree: Option<&'a mut ProxyTree>,
    context: &'a ShaderPreprocessorContext,
    shading_language: ShadingLanguage,
    shader_params: &'a ShaderCompilationParams,
    depth: u32, // Avoid infinite recursion with recursive macros.
}

impl<'a> HlslConditionResolver<'a> {
    const MAX_DEPTH: u32 = 16;
    fn new(
        proxy_tree: Option<&'a mut ProxyTree>,
        context: &'a ShaderPreprocessorContext,
        shading_language: ShadingLanguage,
        shader_params: &'a ShaderCompilationParams,
    ) -> Self {
        Self {
            proxy_tree,
            context,
            shading_language,
            shader_params,
            depth: Self::MAX_DEPTH,
        }
    }
    fn look_for_define(&self, value: &str) -> Option<String> {
        // Check context macro then intrinsics ones.
        self.context.get_define_value(value).or_else(|| {
            let intrinsics = ShaderIntrinsics::get(self.shading_language);
            // This is kinda heavy... Should be done only at higher level and cached...
            let intrinsics_in_context = intrinsics.get_intrinsics_symbol(self.shader_params);
            intrinsics_in_context
                .macros
                .iter()
                .find(|symbol| *symbol.label == *value)
                .map(|symbol| match &symbol.data {
                    ShaderSymbolData::Macro {
                        value,
                        parameters: _,
                    } => value.clone(),
                    _ => panic!("Expected ShaderSymbolData::Macro"),
                })
        })
    }
    /// Evaluate a macro or its value, which might be another macro, a number or an expression.
    fn evaluate_value(&mut self, value: &str) -> Result<i64, String> {
        if self.depth == 0 {
            return Err(format!("Macro expansion limit reached for {}.", value));
        }
        self.depth -= 1;
        let result = match self.look_for_define(value) {
            Some(define_value) => self.evaluate_value(&define_value),
            None => match ShaderCondition::parse_number(value) {
                Some(number) => Ok(number),
                None => {
                    // Non exhaustive list of character marking an expression
                    let chars = ['?', '!', '+', '-', '|', '&', '^', '/', '*', '<', '>', '='];
                    if value.chars().any(|c| chars.contains(&c)) {
                        self.evaluate_expression(value)
                    } else {
                        Ok(0) // Undefined macro evaluate to 0.
                    }
                }
            },
        };
        self.depth += 1;
        result
    }
    /// Parse a macro value as an expression and evaluate it.
    fn evaluate_expression(&mut self, value: &str) -> Result<i64, String> {
        let tree = match self.proxy_tree.as_mut() {
            Some(proxy_tree) => match proxy_tree.parse(value) {
                Some(tree) => tree.clone(),
                None => return Err(format!("Macro expression could not be parsed ({}).", value)),
            },
            None => return Ok(0), // Default value when macro expansion is disabled.
        };
        let mut node = tree.root_node().named_child(0); // Skip translation_unit node.
        while let Some(current) = node {
            match current.kind() {
                "expression_statement" => {
                    return match current.named_child(0) {
                        Some(expression) => {
                            ShaderCondition::from_c_node(value, expression).evaluate(self)
                        }
                        None => break,
                    }
                }
                // Might be a wrong child, try to go futher if its valid
                "ERROR" => node = current.named_child(0),
                _ => break,
            }
        }
        Err(format!("Macro expression could not be solved ({}).", value))
    }
}

impl<'a> ShaderConditionResolver for HlslConditionResolver<'a> {
    fn is_defined(&mut self, name: &str) -> bool {
        self.look_for_define(name).is_some()
    }
    fn get_macro_value(&mut self, name: &str) -> Result<i64, String> {
        self.evaluate_value(name)
    }
    fn is_feature_enabled(&mut self, name: &str) -> bool {
        self.is_defined(name)
    }
}

impl HlslSymbolRegionFinder {
    pub fn new(shading_language: ShadingLanguage) -> Self {
        let lang = get_tree_sitter_language(shading_language);
        let query_if = Query::new(
            &lang,
            r#"
        [
            (preproc_if)
            (preproc_ifdef)
        ] @inactive
        "#,
        )
        .unwrap();
        Self {
            shading_language,
            query_if,
        }
    }
}
impl SymbolRegionFinder for HlslSymbolRegionFinder {
    fn query_regions_in_node<'a>(
        &self,
        shader_module: &ShaderModule,
        symbol_provider: &SymbolProvider,
        shader_params: &ShaderCompilationParams,
        node: tree_sitter::Node,
        preprocessor: &mut ShaderPreprocessor,
        context: &'a mut ShaderPreprocessorContext,
        include_callback: &'a mut SymbolIncludeCallback<'a>,
        mut old_symbols: Option<ShaderSymbols>,
    ) -> Result<Vec<ShaderRegion>, ShaderError> {
        fn get_defined_macros_for_position(
            last_position: &ShaderPosition,
            position: &ShaderPosition,
            defines: &Vec<ShaderPreprocessorDefine>,
        ) -> Vec<ShaderPreprocessorDefine> {
            defines
                .iter()
                .filter(|define| {
                    let range = define.get_range();
                    range.start >= *last_position && range.end <= *position
                })
                .cloned()
                .collect::<Vec<ShaderPreprocessorDefine>>()
        }
        // Query regions
        let mut query_cursor = QueryCursor::new();
        let mut regions = Vec::new();
        let mut last_processed_position = ShaderPosition::zero();
        let mut all_match =
            query_cursor.matches(&self.query_if, node, shader_module.content.as_bytes());
        while let Some(region_match) = all_match.next() {
            fn parse_region<'a>(
                proxy_tree: &mut Option<&mut ProxyTree>,
                shader_module: &ShaderModule,
                symbol_provider: &SymbolProvider,
                shader_params: &ShaderCompilationParams,
                preprocessor: &mut ShaderPreprocessor,
                cursor: &mut tree_sitter::TreeCursor,
                found_active_region: bool,
                branch: usize,
                context: &mut ShaderPreprocessorContext,
                include_callback: &mut SymbolIncludeCallback<'a>,
                mut old_symbols: &mut Option<ShaderSymbols>,
                last_processed_position: &mut ShaderPosition,
                shading_language: ShadingLanguage,
            ) -> Result<Vec<ShaderRegion>, ShaderError> {
                assert_tree_sitter!(shader_module.file_path, cursor.goto_first_child());
                // Process includes here as they will impact defines which impact regions.
                let region_start = ShaderPosition::from(cursor.node().range().start_point);
                // Find include before this region that defines its context.
                // Need to filter already processed includes.
                let includes_before = preprocessor
                    .includes
                    .iter_mut()
                    .filter(|include| {
                        include.get_range().end < region_start
                            && include.get_range().start > *last_processed_position
                    })
                    .collect::<Vec<&mut ShaderPreprocessorInclude>>();
                for include_before in includes_before {
                    // Mark as processed before computing its child.
                    context.push_directory_stack(&include_before.get_absolute_path());
                    context.append_defines(get_defined_macros_for_position(
                        last_processed_position,
                        &include_before.get_range().start,
                        &preprocessor.defines,
                    ));
                    // Find include and take its data.
                    let include_old_symbol = match &mut old_symbols {
                        Some(old_symbols) => {
                            match old_symbols.preprocessor.includes.iter_mut().find(|i| {
                                i.get_absolute_path() == include_before.get_absolute_path()
                            }) {
                                Some(include) => include.cache.take(),
                                None => None,
                            }
                        }
                        None => None,
                    };
                    match symbol_provider.process_include(
                        context,
                        include_before,
                        shader_params,
                        include_callback,
                        include_old_symbol,
                    ) {
                        Ok(_) => {}
                        Err(err) => match err {
                            ShaderError::SymbolQueryError(message, shader_range) => {
                                // Include not found or limit reached.
                                preprocessor.diagnostics.push(ShaderDiagnostic {
                                    severity: ShaderDiagnosticSeverity::Warning,
                                    error: message,
                                    range: shader_range,
                                });
                            }
                            err => Err(err)?, // Propagate the error.
                        },
                    }
                    *last_processed_position = include_before.get_range().end.clone();
                }
                // Include should handle adding defines, but if no include or defines after last include, need to add remaining ones.
                context.append_defines(get_defined_macros_for_position(
                    last_processed_position,
                    &region_start,
                    &preprocessor.defines,
                ));
                *last_processed_position = region_start;
                // Process regions
                let directive = cursor.node().kind();
                let (condition, region_start) = match directive {
                    "#ifdef" | "#ifndef" | "#elifdef" | "#elifndef" => {
                        assert_tree_sitter!(shader_module.file_path, cursor.goto_next_sibling());
                        assert_field_name!(shader_module.file_path, cursor, "name");
                        let name = get_name(&shader_module.content, cursor.node());
                        let defined = ShaderCondition::Defined(name.into());
                        (
                            Some(ShaderRegionCondition {
                                directive: directive.into(),
                                text: name.into(),
                                range: ShaderRange::from(cursor.node().range()),
                                condition: if directive.ends_with("ndef") {
                                    ShaderCondition::not(defined)
                                } else {
                                    defined
                                },
                            }),
                            ShaderPosition::from(cursor.node().range().end_point),
                        )
                    }
                    "#if" | "#elif" => {
                        assert_tree_sitter!(shader_module.file_path, cursor.goto_next_sibling());
                        assert_field_name!(shader_module.file_path, cursor, "condition");
                        (
                            Some(ShaderRegionCondition {
                                directive: directive.into(),
                                text: get_name(&shader_module.content, cursor.node())
                                    .trim()
                                    .into(),
                                range: ShaderRange::from(cursor.node().range()),
                                condition: ShaderCondition::from_c_node(
                                    &shader_module.content,
                                    cursor.node(),
                                ),
                            }),
                            ShaderPosition::from(cursor.node().range().end_point),
                        )
                    }
                    "#else" => (None, ShaderPosition::from(cursor.node().range().end_point)),
                    child => {
                        return Err(ShaderError::SymbolQueryError(
                            format!("preproc operator not implemented: {}", child),
                            ShaderFileRange::from(
                                shader_module.file_path.clone(),
                                ShaderRange::from(cursor.node().range()),
                            ),
                        ));
                    }
                };
                // Only first valid branch of the chain is active.
                let is_active_region = if found_active_region {
                    false
                } else {
                    match &condition {
                        None => true, // #else
                        Some(condition) => {
                            let mut resolver = HlslConditionResolver::new(
                                proxy_tree.as_deref_mut(),
                                context,
                                shading_language,
                                shader_params,
                            );
                            match condition.condition.evaluate(&mut resolver) {
                                Ok(value) => value != 0,
                                Err(message) => {
                                    preprocessor.diagnostics.push(ShaderDiagnostic {
                                        severity: ShaderDiagnosticSeverity::Warning,
                                        error: message,
                                        range: ShaderFileRange::from(
                                            shader_module.file_path.clone(),
                                            condition.range.clone(),
                                        ),
                                    });
                                    false
                                }
                            }
                        }
                    }
                };
                // Now find alternative blocks & loop on it
                let mut regions = Vec::new();
                let mut previous_node = cursor.node();
                while cursor.goto_next_sibling() {
                    match cursor.field_name() {
                        Some(field_name) => {
                            if field_name == "alternative" {
                                let region_end =
                                    ShaderPosition::from(previous_node.range().end_point);
                                let region_range = ShaderRange::new(region_start, region_end);
                                regions.push(ShaderRegion::new_branch(
                                    region_range.clone(),
                                    is_active_region,
                                    condition,
                                    branch,
                                ));
                                // Filter out local define & include in region as it may impact next region in file.
                                preprocessor.defines.retain(|define| {
                                    let range = define.get_range();
                                    is_active_region || !region_range.contain_bounds(&range)
                                });
                                preprocessor.includes.retain(|include| {
                                    is_active_region
                                        || !region_range.contain_bounds(&include.get_range())
                                });

                                let mut next_region = parse_region(
                                    proxy_tree,
                                    shader_module,
                                    symbol_provider,
                                    shader_params,
                                    preprocessor,
                                    cursor,
                                    is_active_region || found_active_region,
                                    branch + 1,
                                    context,
                                    include_callback,
                                    old_symbols,
                                    last_processed_position,
                                    shading_language,
                                )?;
                                regions.append(&mut next_region);
                                return Ok(regions);
                            } else {
                                previous_node = cursor.node();
                            }
                        }
                        None => {
                            match cursor.node().kind() {
                                // Don't store endif because we already reached the end.
                                "#endif" => {}
                                // Some node end their line too late vs their content bcs of new line node.
                                // Read their content last node instead and skip new line.
                                "preproc_call" | "preproc_def" => {
                                    let mut internal_cursor = cursor.clone();
                                    internal_cursor.goto_first_child();
                                    previous_node = internal_cursor.node();
                                    while internal_cursor.goto_next_sibling() {
                                        if internal_cursor.node().kind() != "\n" {
                                            previous_node = internal_cursor.node();
                                        }
                                    }
                                }
                                _ => previous_node = cursor.node(),
                            }
                        }
                    }
                }
                let end_position = ShaderPosition::from(previous_node.range().end_point);
                let region_range = ShaderRange::new(region_start, end_position);
                regions.push(ShaderRegion::new_branch(
                    region_range.clone(),
                    is_active_region,
                    condition,
                    branch,
                ));
                // Filter out local define & include in region as it may impact next region in file.
                preprocessor.defines.retain(|define| {
                    let range = define.get_range();
                    is_active_region || !region_range.contain_bounds(&range)
                });
                preprocessor.includes.retain(|include| {
                    is_active_region || !region_range.contain_bounds(&include.get_range())
                });
                Ok(regions)
            }
            let node = region_match.captures[0].node;
            let mut cursor = node.walk();
            let mut proxy_tree = if shader_params.experimental_macro_expansion {
                Some(ProxyTree::new(&get_tree_sitter_language(
                    self.shading_language,
                )))
            } else {
                None
            };
            let mut chain_regions = parse_region(
                &mut proxy_tree.as_mut(),
                shader_module,
                symbol_provider,
                shader_params,
                preprocessor,
                &mut cursor,
                false,
                0,
                context,
                include_callback,
                &mut old_symbols,
                &mut last_processed_position,
                self.shading_language,
            )?;
            // Index of first region of the chain is unique in the file.
            let chain = regions.len();
            for region in &mut chain_regions {
                region.chain = chain;
            }
            regions.append(&mut chain_regions);
        }
        // Handle includes that were not dealt by regions.
        let include_lefts = preprocessor
            .includes
            .iter_mut()
            .filter(|include| include.get_range().start > last_processed_position)
            .collect::<Vec<&mut ShaderPreprocessorInclude>>();
        for include_left in include_lefts {
            context.push_directory_stack(&include_left.get_absolute_path());
            context.append_defines(get_defined_macros_for_position(
                &last_processed_position,
                &include_left.get_range().start,
                &preprocessor.defines,
            ));
            // Find include and take its data.
            let include_old_symbol = match &mut old_symbols {
                Some(old_symbols) => {
                    match old_symbols
                        .preprocessor
                        .includes
                        .iter_mut()
                        .find(|i| i.get_absolute_path() == include_left.get_absolute_path())
                    {
                        Some(include) => include.cache.take(),
                        None => None,
                    }
                }
                None => None,
            };
            match symbol_provider.process_include(
                context,
                include_left,
                shader_params,
                include_callback,
                include_old_symbol,
            ) {
                Ok(_) => {}
                Err(err) => match err {
                    ShaderError::SymbolQueryError(message, shader_range) => {
                        // Include not found or limit reached.
                        preprocessor.diagnostics.push(ShaderDiagnostic {
                            severity: ShaderDiagnosticSeverity::Warning,
                            error: message,
                            range: shader_range,
                        });
                    }
                    err => Err(err)?, // Propagate the error.
                },
            }
            last_processed_position = include_left.get_range().end.clone();
        }
        let define_after_last_include = preprocessor
            .defines
            .iter()
            .filter(|define| {
                let range = define.get_range();
                range.start > last_processed_position
            })
            .cloned()
            .collect::<Vec<ShaderPreprocessorDefine>>();
        context.append_defines(define_after_last_include);

        Ok(regions)
    }
}
