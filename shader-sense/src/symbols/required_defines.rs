//! Find the defines required to reach a position in a shader file.
//!
//! For a given position, this collects every region enclosing it (`#if` / `#ifdef` / `#elif` /
//! `#else` for HLSL & GLSL, `@if` / `@elif` / `@else` for WESL), along with the previous branches
//! of their chain, then solves their [`ShaderCondition`] to deduce a set of defines that makes all
//! of these branches active.
//!
//! Regions only hold conditions of the module itself: defines coming from includes or from the
//! current variant are not taken into account. Conditions that are too complex to be solved
//! (macro calls, arithmetic...) are ignored.
//!
//! [`ShaderCondition`]: crate::symbols::condition::ShaderCondition

use crate::{
    position::ShaderPosition,
    symbols::{
        condition::{ShaderDefineRequirement, ShaderDefineRequirements},
        prepocessor::ShaderRegion,
    },
};

/// Get the defines required for the position to be in active regions, in order of appearance.
/// A requirement without value means the define must not be set.
/// If several conditions require different values for a define, the outermost one wins.
pub fn get_required_defines(
    regions: &[ShaderRegion],
    position: &ShaderPosition,
) -> Vec<ShaderDefineRequirement> {
    // Regions enclosing the position, from outermost to innermost.
    let mut enclosing_regions: Vec<&ShaderRegion> = regions
        .iter()
        .filter(|region| region.range.contain(position))
        .collect();
    enclosing_regions.sort_by(|a, b| a.range.start.cmp(&b.range.start));

    let mut requirements = ShaderDefineRequirements::default();
    for region in enclosing_regions {
        // Previous branches of the chain must not be taken.
        let mut previous_branches: Vec<&ShaderRegion> = regions
            .iter()
            .filter(|other| other.chain == region.chain && other.branch < region.branch)
            .collect();
        previous_branches.sort_by_key(|other| other.branch);
        for previous_branch in previous_branches {
            if let Some(condition) = &previous_branch.condition {
                // Ignore unsolvable conditions.
                condition.condition.solve(false, &mut requirements);
            }
        }
        if let Some(condition) = &region.condition {
            condition.condition.solve(true, &mut requirements);
        }
    }
    requirements.defines
}

#[cfg(test)]
mod tests {
    use std::path::Path;

    use crate::{
        position::ShaderPosition,
        shader::{
            GlslShadingLanguageTag, HlslShadingLanguageTag, ShaderParams, ShadingLanguage,
            ShadingLanguageTag, WgslShadingLanguageTag,
        },
        symbols::{
            condition::ShaderDefineRequirement,
            shader_module_parser::ShaderModuleParser,
            symbol_provider::{default_include_callback, SymbolProvider},
        },
    };

    use super::get_required_defines;

    fn required_defines_at<T: ShadingLanguageTag>(
        shading_language: ShadingLanguage,
        content: &str,
        marker: &str,
    ) -> Vec<ShaderDefineRequirement> {
        let mut parser = ShaderModuleParser::from_shading_language(shading_language);
        let symbol_provider = SymbolProvider::from_shading_language(shading_language);
        let file_path = Path::new("./test/hlsl/ok.hlsl");
        let module = parser.create_module(file_path, content).unwrap();
        let symbols = symbol_provider
            .query_symbols(
                &module,
                ShaderParams::default(),
                &mut default_include_callback::<T>,
                None,
            )
            .unwrap();
        let (line, text) = content
            .lines()
            .enumerate()
            .find(|(_, l)| l.contains(marker))
            .expect("marker not found");
        let pos = text.find(marker).unwrap() as u32;
        get_required_defines(
            &symbols.get_preprocessor().regions,
            &ShaderPosition::new(line as u32, pos),
        )
    }
    fn define(name: &str, value: Option<&str>) -> ShaderDefineRequirement {
        ShaderDefineRequirement {
            name: name.into(),
            value: value.map(|v| v.into()),
        }
    }

    #[test]
    fn test_required_defines_nested() {
        let content = r#"
#ifdef USE_A
#if QUALITY > 2 && !defined(LOW_END)
float4 main(float4 pos : SV_Position) : SV_Target {
    float value = 0.0;
#ifndef DISABLE_FOG
    return pos * targetWord;
#endif
}
#endif
#endif
"#;
        let defines = required_defines_at::<HlslShadingLanguageTag>(
            ShadingLanguage::Hlsl,
            content,
            "targetWord",
        );
        assert_eq!(
            defines,
            vec![
                define("USE_A", Some("1")),
                define("QUALITY", Some("3")),
                define("LOW_END", None),
                define("DISABLE_FOG", None),
            ]
        );
    }

    #[test]
    fn test_required_defines_alternatives() {
        let content = r#"
#if MODE == 1
void modeOne() {}
#elif MODE == 2 || FORCE_TWO
void modeTwo() {}
#else
void fallback() { int targetWord = 0; }
#endif
"#;
        let defines = required_defines_at::<HlslShadingLanguageTag>(
            ShadingLanguage::Hlsl,
            content,
            "targetWord",
        );
        assert_eq!(
            defines,
            vec![define("MODE", Some("2")), define("FORCE_TWO", Some("0"))]
        );
        // MODE == 2 conflicts with MODE != 1. First requirement wins.
        let defines = required_defines_at::<HlslShadingLanguageTag>(
            ShadingLanguage::Hlsl,
            content,
            "modeTwo",
        );
        assert_eq!(defines, vec![define("MODE", Some("2"))]);
    }

    #[test]
    fn test_required_defines_unresolved() {
        let content = r#"
#ifdef USE_A
#if CHECK(1)
void main() { int targetWord = 0; }
#endif
#endif
"#;
        // Unsolvable condition is ignored.
        let defines = required_defines_at::<HlslShadingLanguageTag>(
            ShadingLanguage::Hlsl,
            content,
            "targetWord",
        );
        assert_eq!(defines, vec![define("USE_A", Some("1"))]);
    }

    #[test]
    fn test_required_defines_glsl() {
        let content = r#"#version 450
#ifdef VERTEX
void main() { gl_Position = vec4(targetWord); }
#endif
"#;
        let defines = required_defines_at::<GlslShadingLanguageTag>(
            ShadingLanguage::Glsl,
            content,
            "targetWord",
        );
        assert_eq!(defines, vec![define("VERTEX", Some("1"))]);
    }

    #[test]
    fn test_required_defines_wgsl() {
        let content = r#"
@if(legacy)
fn legacy_main() -> f32 { return 0.0; }
@elif(debug && !web)
fn fs_main() -> @location(0) vec4f { let targetWord = 1.0; return vec4f(targetWord); }
"#;
        let defines = required_defines_at::<WgslShadingLanguageTag>(
            ShadingLanguage::Wgsl,
            content,
            "targetWord",
        );
        assert_eq!(
            defines,
            vec![
                define("legacy", None),
                define("debug", Some("1")),
                define("web", None),
            ]
        );
    }
}
