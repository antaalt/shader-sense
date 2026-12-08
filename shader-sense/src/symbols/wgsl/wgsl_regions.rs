use std::collections::{HashMap, HashSet};

use tree_sitter::Node;

use crate::{
    position::{ShaderFileRange, ShaderPosition, ShaderRange},
    shader::{is_wesl_feature_enabled, ShaderCompilationParams},
    shader_error::{ShaderDiagnostic, ShaderDiagnosticSeverity, ShaderError},
    symbols::{
        condition::{ShaderCondition, ShaderConditionResolver},
        prepocessor::{
            ShaderPreprocessor, ShaderPreprocessorContext, ShaderPreprocessorInclude, ShaderRegion,
            ShaderRegionCondition,
        },
        shader_module::{ShaderModule, ShaderSymbols},
        symbol_parser::{get_name, SymbolRegionFinder},
        symbol_provider::{SymbolIncludeCallback, SymbolProvider},
        wgsl::wgsl_import::query_imports,
    },
};

/// Find regions from WESL conditional compilation attributes (@if, @elif & @else).
/// Feature flags are read from defines, and are disabled if not defined.
/// Imported modules are processed as includes, so that their symbols are available.
pub struct WgslRegionFinder {}

/// Resolve feature flags of a condition from the preprocessor context.
struct WgslConditionResolver<'a> {
    context: &'a ShaderPreprocessorContext,
}

impl<'a> ShaderConditionResolver for WgslConditionResolver<'a> {
    fn is_defined(&mut self, name: &str) -> bool {
        self.context.get_define_value(name).is_some()
    }
    fn get_macro_value(&mut self, name: &str) -> Result<i64, String> {
        Ok(self.is_feature_enabled(name) as i64)
    }
    fn is_feature_enabled(&mut self, name: &str) -> bool {
        is_wesl_feature_enabled(self.context.get_define_value(name).as_deref())
    }
}

impl WgslRegionFinder {
    fn is_skipped_sibling(node: &Node) -> bool {
        node.kind() == "attribute" || node.is_extra()
    }
    /// Get the node an attribute applies to.
    fn get_decorated_node(attribute: Node) -> Option<Node> {
        let parent = attribute.parent()?;
        // Statement attributes are siblings of their statement in the compound statement, after its opening bracket.
        // Attributes before the bracket apply to the compound statement itself.
        let is_statement_attribute = parent.kind() == "compound_statement" && {
            let mut cursor = parent.walk();
            let bracket = parent
                .children(&mut cursor)
                .find(|child| child.kind() == "{");
            bracket
                .map(|bracket| attribute.start_byte() > bracket.start_byte())
                .unwrap_or(false)
        };
        if is_statement_attribute {
            let mut sibling = attribute.next_named_sibling();
            while let Some(node) = sibling {
                if !Self::is_skipped_sibling(&node) {
                    return Some(node);
                }
                sibling = node.next_named_sibling();
            }
            None
        } else {
            Some(parent)
        }
    }
    /// Get the node preceding a decorated node, that might hold the @if of an @elif or @else.
    fn get_previous_node(node: Node) -> Option<Node> {
        let mut sibling = node.prev_named_sibling();
        while let Some(previous) = sibling {
            if !Self::is_skipped_sibling(&previous) {
                return Some(previous);
            }
            sibling = previous.prev_named_sibling();
        }
        None
    }
    fn collect_conditional_attributes<'a>(
        content: &str,
        node: Node<'a>,
        attributes: &mut Vec<(Node<'a>, String)>,
    ) {
        if node.kind() == "attribute" {
            if let Some(name) = node.child_by_field_name("name") {
                let name = get_name(content, name);
                if matches!(name, "if" | "elif" | "else") {
                    attributes.push((node, name.into()));
                }
            }
            return;
        }
        let mut cursor = node.walk();
        for child in node.named_children(&mut cursor) {
            Self::collect_conditional_attributes(content, child, attributes);
        }
    }
}

impl SymbolRegionFinder for WgslRegionFinder {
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
        let content = &shader_module.content;
        // Attributes are collected in document order, so an @if is always processed before its @elif & @else.
        let mut attributes = Vec::new();
        Self::collect_conditional_attributes(content, node, &mut attributes);
        // For each decorated node, whether a branch of its @if / @elif / @else chain was taken,
        // with the chain identifier & the branch index.
        let mut chains: HashMap<usize, (bool, usize, usize)> = HashMap::new();
        let mut regions: Vec<ShaderRegion> = Vec::new();
        for (attribute, name) in attributes {
            let Some(decorated_node) = Self::get_decorated_node(attribute) else {
                continue;
            };
            let condition = if name == "else" {
                None
            } else {
                let mut cursor = attribute.walk();
                let expression = attribute
                    .named_children(&mut cursor)
                    .find(|child| child.kind() == "argument_list")
                    .and_then(|arguments| arguments.named_child(0));
                expression.map(|expression| ShaderRegionCondition {
                    directive: format!("@{}", name),
                    text: get_name(content, expression).trim().into(),
                    range: ShaderRange::from(expression.range()),
                    condition: ShaderCondition::from_wgsl_node(content, expression),
                })
            };
            let is_condition_true = || {
                let mut resolver = WgslConditionResolver { context };
                condition
                    .as_ref()
                    .map(|condition| {
                        // Errors are not expected from feature expressions, consider them false.
                        condition.condition.evaluate(&mut resolver).unwrap_or(0) != 0
                    })
                    .unwrap_or(false)
            };
            // An @elif or @else without preceding @if is invalid, consider it as not taken, in a new chain.
            let previous = if name == "if" {
                None
            } else {
                Self::get_previous_node(decorated_node)
                    .and_then(|previous| chains.get(&previous.id()).copied())
            };
            let (is_previous_taken, chain, branch) = match previous {
                Some((is_taken, chain, branch)) => (is_taken, chain, branch + 1),
                None => (false, regions.len(), 0),
            };
            let (is_active, is_taken) = match name.as_str() {
                "if" => {
                    let is_active = is_condition_true();
                    (is_active, is_active)
                }
                "elif" => {
                    let is_active = !is_previous_taken && is_condition_true();
                    (is_active, is_previous_taken || is_active)
                }
                _ => (!is_previous_taken, true),
            };
            chains.insert(decorated_node.id(), (is_taken, chain, branch));
            // Region start after the conditional attribute, as #if regions start after the directive.
            let mut region = ShaderRegion::new_branch(
                ShaderRange::new(
                    ShaderPosition::from(attribute.end_position()),
                    ShaderPosition::from(decorated_node.end_position()),
                ),
                is_active,
                condition,
                branch,
            );
            region.chain = chain;
            regions.push(region);
        }
        // Regions nested in an inactive region are inactive as well.
        let inactive_ranges: Vec<ShaderRange> = regions
            .iter()
            .filter(|region| !region.is_active)
            .map(|region| region.range.clone())
            .collect();
        for region in &mut regions {
            if region.is_active
                && inactive_ranges
                    .iter()
                    .any(|range| range.contain_bounds(&region.range))
            {
                region.is_active = false;
            }
        }
        // Imports, except the ones disabled by a region.
        let mut imported_files = HashSet::new();
        for import in query_imports(content, node) {
            let is_inactive = regions
                .iter()
                .any(|region| !region.is_active && region.range.contain(&import.range.end));
            if is_inactive {
                continue;
            }
            let range =
                ShaderFileRange::from(shader_module.file_path.clone(), import.range.clone());
            match import.resolve(&shader_module.file_path, &shader_params.wgsl) {
                Some(absolute_path) => {
                    // Several items can be imported from the same module.
                    if imported_files.insert(absolute_path.clone()) {
                        preprocessor.includes.push(ShaderPreprocessorInclude::new(
                            import.get_path(),
                            absolute_path,
                            range,
                        ));
                    }
                }
                None => preprocessor.diagnostics.push(ShaderDiagnostic {
                    severity: ShaderDiagnosticSeverity::Warning,
                    error: format!(
                        "Failed to find module of import {}. Symbol provider might be impacted.",
                        import.get_path()
                    ),
                    range,
                }),
            }
        }
        for include in preprocessor.includes.iter_mut() {
            context.push_directory_stack(&include.get_absolute_path());
            // Reuse old cache of the module if any.
            let include_old_symbol = old_symbols.as_mut().and_then(|old_symbols| {
                old_symbols
                    .preprocessor
                    .includes
                    .iter_mut()
                    .find(|old_include| {
                        old_include.get_absolute_path() == include.get_absolute_path()
                    })
                    .and_then(|old_include| old_include.cache.take())
            });
            match symbol_provider.process_include(
                context,
                include,
                shader_params,
                include_callback,
                include_old_symbol,
            ) {
                Ok(_) => {}
                // Module not found or limit reached.
                Err(ShaderError::SymbolQueryError(message, shader_range)) => {
                    preprocessor.diagnostics.push(ShaderDiagnostic {
                        severity: ShaderDiagnosticSeverity::Warning,
                        error: message,
                        range: shader_range,
                    });
                }
                Err(err) => return Err(err),
            }
        }
        Ok(regions)
    }
}
