//! Parser specific for Slang

use crate::{
    position::ShaderPosition,
    shader::ShadingLanguage,
    shader_error::ShaderError,
    symbols::{
        hlsl::HlslSymbolWordProvider,
        shader_module::ShaderModule,
        slang::{slang_parser::get_slang_parsers, slang_region::SlangRegionFinder},
        symbol_parser::{ShaderWordRange, SymbolWordProvider},
        symbol_provider::SymbolProvider,
    },
};

mod slang_parser;
mod slang_region;

/// Slang grammar is derived from HLSL, so words are found the same way.
struct SlangSymbolWordProvider {
    word_provider: HlslSymbolWordProvider,
}

impl SlangSymbolWordProvider {
    fn new() -> Self {
        Self {
            word_provider: HlslSymbolWordProvider {},
        }
    }
}

impl SymbolWordProvider for SlangSymbolWordProvider {
    fn find_word_at_position_in_node(
        &self,
        shader_module: &ShaderModule,
        node: tree_sitter::Node,
        position: &ShaderPosition,
    ) -> Result<ShaderWordRange, ShaderError> {
        self.word_provider
            .find_word_at_position_in_node(shader_module, node, position)
    }
}

pub(super) fn create_slang_symbol_provider() -> SymbolProvider {
    SymbolProvider::new(
        ShadingLanguage::Slang,
        get_slang_parsers(),
        vec![],
        Box::new(SlangRegionFinder::new()),
        Box::new(SlangSymbolWordProvider::new()),
    )
}

#[cfg(test)]
mod tests {
    use std::path::Path;

    use crate::{
        include::canonicalize,
        position::ShaderPosition,
        shader::{ShaderParams, ShadingLanguage, SlangShadingLanguageTag},
        symbols::{
            shader_module_parser::ShaderModuleParser,
            symbol_list::ShaderSymbolList,
            symbol_provider::{default_include_callback, SymbolProvider},
        },
    };

    fn get_word_stack(content: &str, line: u32, pos: u32) -> Vec<String> {
        let mut shader_module_parser =
            ShaderModuleParser::from_shading_language(ShadingLanguage::Slang);
        let shader_module = shader_module_parser
            .create_module(Path::new("words.slang"), content)
            .unwrap();
        SymbolProvider::from_shading_language(ShadingLanguage::Slang)
            .get_word_range_at_position(&shader_module, &ShaderPosition::new(line, pos))
            .unwrap_or_else(|err| panic!("No word at {}:{}: {:?}", line, pos, err))
            .get_word_stack()
            .iter()
            .map(|w| w.get_word().to_string())
            .collect()
    }

    #[test]
    fn test_slang_words() {
        let content = "struct S { float a; float get() { return a; } }
T gen<T>(T x) { return x; }
void main() {
    S s;
    float v = s.get();
    float w = gen<S>(s).get();
    float z = buf[0].a;
    let k = s.a;
    var j : float = gen<S>(s).a;
}";
        // Identifier
        assert_eq!(get_word_stack(content, 3, 6), vec!["s"]);
        // Type
        assert_eq!(get_word_stack(content, 3, 4), vec!["S"]);
        // Method call
        assert_eq!(get_word_stack(content, 4, 16), vec!["get", "s"]);
        // Generic function call
        assert_eq!(get_word_stack(content, 5, 15), vec!["gen"]);
        // Method on generic function result
        assert_eq!(get_word_stack(content, 5, 25), vec!["get", "gen"]);
        // Subscript
        assert_eq!(get_word_stack(content, 6, 21), vec!["a", "buf"]);
        // let / var declarations
        assert_eq!(get_word_stack(content, 7, 14), vec!["a", "s"]);
        assert_eq!(get_word_stack(content, 8, 8), vec!["j"]);
        assert_eq!(get_word_stack(content, 8, 30), vec!["a", "gen"]);
    }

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
