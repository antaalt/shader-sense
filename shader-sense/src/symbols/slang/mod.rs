//! Parser specific for Slang

use crate::{
    position::ShaderPosition,
    shader::ShadingLanguage,
    shader_error::ShaderError,
    symbols::{
        shader_module::ShaderModule,
        slang::{slang_parser::get_slang_parsers, slang_region::SlangRegionFinder},
        symbol_parser::{ShaderWordRange, SymbolWordProvider},
        symbol_provider::SymbolProvider,
    },
};

mod slang_parser;
mod slang_region;

struct SlangSymbolWordProvider {}

impl SymbolWordProvider for SlangSymbolWordProvider {
    fn find_word_at_position_in_node(
        &self,
        _shader_module: &ShaderModule,
        _node: tree_sitter::Node,
        _position: &ShaderPosition,
    ) -> Result<ShaderWordRange, ShaderError> {
        return Err(ShaderError::NoSymbol);
    }
}

pub(super) fn create_slang_symbol_provider() -> SymbolProvider {
    SymbolProvider::new(
        ShadingLanguage::Slang,
        get_slang_parsers(),
        vec![],
        Box::new(SlangRegionFinder::new()),
        Box::new(SlangSymbolWordProvider {}),
    )
}

#[cfg(test)]
mod tests {
    use std::path::Path;

    use crate::{
        include::canonicalize,
        shader::{ShaderParams, ShadingLanguage, SlangShadingLanguageTag},
        symbols::{
            shader_module_parser::ShaderModuleParser,
            symbol_list::ShaderSymbolList,
            symbol_provider::{default_include_callback, SymbolProvider},
        },
    };

    #[test]
    fn test_slang_symbols() {
        let file_path = canonicalize(Path::new("./test/slang/shader.slang")).unwrap();
        let shader_content = std::fs::read_to_string(&file_path).unwrap();
        let mut shader_module_parser =
            ShaderModuleParser::from_shading_language(ShadingLanguage::Slang);
        let symbol_provider = SymbolProvider::from_shading_language(ShadingLanguage::Slang);
        let shader_module = shader_module_parser
            .create_module(&file_path, &shader_content)
            .unwrap();
        let symbols = symbol_provider
            .query_symbols(
                &shader_module,
                ShaderParams::default(),
                &mut default_include_callback::<SlangShadingLanguageTag>,
                None,
            )
            .unwrap();
        let symbols: ShaderSymbolList = symbols.get_all_symbols().into();
        let functions: Vec<&str> = symbols.functions.iter().map(|f| f.label.as_str()).collect();
        assert_eq!(functions, vec!["imageMain", "main"]);
        let variables: Vec<&str> = symbols.variables.iter().map(|v| v.label.as_str()).collect();
        // time & frame are missing: tree-sitter-slang 0.3.1 fails to parse attributes
        // before a global declaration (`[playground::TIME] uniform float time;`).
        for expected in ["dispatchThreadID", "screenSize", "p", "tau", "color"] {
            assert!(
                variables.contains(&expected),
                "Missing variable {}: {:?}",
                expected,
                variables
            );
        }
    }
}
