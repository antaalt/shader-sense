//! Model Context Protocol server exposing [`shader-sense`] to AI agents.
//!
//! Tools:
//! - `validate_shader`: validate a GLSL, HLSL or WGSL file and return its diagnostics.
//! - `lookup_intrinsic`: look up built-in functions, types and keywords with their documentation.
//!
//! The server speaks MCP over stdio. Register it with Claude Code using:
//! `claude mcp add shader-sense -- shader-sense-mcp`

use std::{
    collections::HashMap,
    path::{Path, PathBuf},
};

use rmcp::{
    handler::server::wrapper::{Json, Parameters},
    schemars::{self, JsonSchema},
    tool, tool_handler, tool_router,
    transport::stdio,
    ServerHandler, ServiceExt,
};
use serde::{Deserialize, Serialize};
use shader_sense::{
    shader::{
        ShaderCompilationParams, ShaderContextParams, ShaderParams, ShaderStage, ShadingLanguage,
    },
    symbols::{
        intrinsics::ShaderIntrinsics,
        symbols::{ShaderSymbol, ShaderSymbolData, ShaderSymbolType},
    },
    validator::validator::Validator,
};

/// Shading language as exposed in tool schemas.
#[derive(Debug, Clone, Copy, Deserialize, JsonSchema)]
#[serde(rename_all = "lowercase")]
enum Language {
    Hlsl,
    Glsl,
    Wgsl,
}

impl Language {
    fn from_path(path: &Path) -> Option<Self> {
        match path.extension()?.to_str()?.to_lowercase().as_str() {
            "hlsl" | "hlsli" | "fx" | "fxh" => Some(Self::Hlsl),
            "wgsl" | "wesl" => Some(Self::Wgsl),
            "glsl" | "vert" | "frag" | "comp" | "geom" | "tesc" | "tese" | "mesh" | "task"
            | "rgen" | "rchit" | "rahit" | "rcall" | "rmiss" | "rint" => Some(Self::Glsl),
            _ => None,
        }
    }
}

impl From<Language> for ShadingLanguage {
    fn from(language: Language) -> Self {
        match language {
            Language::Hlsl => ShadingLanguage::Hlsl,
            Language::Glsl => ShadingLanguage::Glsl,
            Language::Wgsl => ShadingLanguage::Wgsl,
        }
    }
}

#[derive(Debug, Deserialize, JsonSchema)]
struct ValidateShaderParams {
    /// Path of the shader file. Includes are resolved relative to it.
    path: String,
    /// Shader source to validate instead of the file content on disk, for unsaved edits.
    source: Option<String>,
    /// Shading language. Inferred from the file extension when omitted.
    language: Option<Language>,
    /// Entry point function name, such as `main` or `vs_main`.
    entry_point: Option<String>,
    /// Shader stage: vertex, fragment (or pixel), compute, hull, domain, geometry, mesh, task,
    /// or a ray tracing stage. Inferred from the file name for GLSL when omitted.
    stage: Option<String>,
    /// Preprocessor defines, or WESL features for WGSL. Use "1" as value for a plain define.
    #[serde(default)]
    defines: HashMap<String, String>,
    /// Additional include directories.
    #[serde(default)]
    includes: Vec<String>,
}

#[derive(Debug, Serialize, JsonSchema)]
struct Diagnostic {
    /// error, warning, information or hint.
    severity: String,
    message: String,
    /// File where the diagnostic is located. It might be an include of the validated file.
    file: String,
    /// 1-based line.
    line: u32,
    /// 1-based column.
    column: u32,
    end_line: u32,
    end_column: u32,
}

#[derive(Debug, Serialize, JsonSchema)]
struct ValidateShaderResult {
    /// True when no error was found. Warnings do not make validation fail.
    valid: bool,
    diagnostics: Vec<Diagnostic>,
}

#[derive(Debug, Deserialize, JsonSchema)]
struct LookupIntrinsicParams {
    language: Language,
    /// Name to look up, such as `lerp`, `textureSample` or `float4x4`.
    name: String,
    /// Also return intrinsics whose name contains `name`, instead of exact matches only.
    #[serde(default)]
    partial: bool,
}

#[derive(Debug, Serialize, JsonSchema)]
struct Intrinsic {
    name: String,
    /// function, type, constant, variable, keyword or macro.
    kind: String,
    /// Declarations, one per overload for functions.
    signatures: Vec<String>,
    description: String,
    link: Option<String>,
}

#[derive(Debug, Serialize, JsonSchema)]
struct LookupIntrinsicResult {
    intrinsics: Vec<Intrinsic>,
    /// True when more matches exist than were returned.
    truncated: bool,
}

const MAX_INTRINSIC_RESULTS: usize = 50;

#[derive(Debug, Clone, Default)]
struct ShaderSenseMcp;

#[tool_handler(
    name = "shader-sense",
    instructions = "Validate GLSL, HLSL and WGSL/WESL shaders with their real compilers, and look up built-in shader functions. Validate after editing a shader, and look up an intrinsic before using one you are unsure of."
)]
impl ServerHandler for ShaderSenseMcp {}

#[tool_router]
impl ShaderSenseMcp {
    #[tool(
        description = "Validate a GLSL, HLSL or WGSL/WESL shader with its real compiler (glslang, DXC, naga) and return diagnostics with 1-based positions. Pass `source` to validate unsaved content.",
        annotations(read_only_hint = true)
    )]
    async fn validate_shader(
        &self,
        Parameters(params): Parameters<ValidateShaderParams>,
    ) -> Result<Json<ValidateShaderResult>, String> {
        // Compilers are blocking, not Send, and may panic on unexpected input.
        // Running each validation on its own blocking task keeps the server alive if one does.
        tokio::task::spawn_blocking(move || validate(params))
            .await
            .map_err(|err| format!("Validation crashed: {err}"))?
            .map(Json)
    }

    #[tool(
        description = "Look up built-in shader functions, types, keywords and constants for a language, with their signatures and documentation.",
        annotations(read_only_hint = true)
    )]
    async fn lookup_intrinsic(
        &self,
        Parameters(params): Parameters<LookupIntrinsicParams>,
    ) -> Json<LookupIntrinsicResult> {
        Json(lookup(params))
    }
}

fn validate(params: ValidateShaderParams) -> Result<ValidateShaderResult, String> {
    let path = PathBuf::from(&params.path);
    let path = std::fs::canonicalize(&path)
        .map(strip_verbatim_prefix)
        .unwrap_or(path);
    let language = params
        .language
        .or_else(|| Language::from_path(&path))
        .ok_or("Could not infer the shading language from the file extension. Pass `language`.")?;
    let shading_language = ShadingLanguage::from(language);
    let content = match params.source {
        Some(source) => source,
        None => std::fs::read_to_string(&path)
            .map_err(|err| format!("Failed to read {}: {err}", path.display()))?,
    };
    let shader_stage = match &params.stage {
        Some(stage) => Some(
            stage
                .parse::<ShaderStage>()
                .map_err(|_| format!("Unknown shader stage `{stage}`."))?,
        ),
        None => path
            .file_name()
            .and_then(|name| ShaderStage::from_file_name(&name.to_string_lossy().into_owned())),
    };
    let shader_params = ShaderParams {
        context: ShaderContextParams {
            defines: params.defines,
            includes: params.includes.into_iter().map(PathBuf::from).collect(),
            path_remapping: HashMap::new(),
        },
        compilation: ShaderCompilationParams {
            entry_point: params.entry_point,
            shader_stage,
            ..Default::default()
        },
    };

    let validator = Validator::from_shading_language(shading_language);
    let (_, diagnostic_list) = validator
        .validate_shader(&content, &path, &shader_params, &mut |include: &Path| {
            std::fs::read_to_string(include).ok()
        })
        .map_err(|err| format!("Validation failed: {err}"))?;

    let diagnostics: Vec<Diagnostic> = diagnostic_list
        .diagnostics
        .into_iter()
        .map(|diagnostic| {
            let start = diagnostic.range.start();
            let end = diagnostic.range.end();
            Diagnostic {
                severity: diagnostic.severity.to_string().to_lowercase(),
                message: diagnostic
                    .error
                    .trim_matches(|c: char| c.is_whitespace() || c == '\0')
                    .to_string(),
                file: strip_verbatim_prefix(diagnostic.range.file_path.clone())
                    .display()
                    .to_string(),
                line: start.line + 1,
                column: start.pos + 1,
                end_line: end.line + 1,
                end_column: end.pos + 1,
            }
        })
        .collect();
    Ok(ValidateShaderResult {
        valid: !diagnostics.iter().any(|d| d.severity == "error"),
        diagnostics,
    })
}

/// Remove the `\\?\` prefix Windows adds to canonicalized paths, so agents get paths they can reuse.
/// UNC paths (`\\?\UNC\...`) are left untouched.
fn strip_verbatim_prefix(path: PathBuf) -> PathBuf {
    match path.to_str().and_then(|s| s.strip_prefix(r"\\?\")) {
        Some(stripped) if !stripped.starts_with("UNC") => PathBuf::from(stripped),
        _ => path,
    }
}

fn lookup(params: LookupIntrinsicParams) -> LookupIntrinsicResult {
    let shading_language = ShadingLanguage::from(params.language);
    let needle = params.name.to_lowercase();
    // Default compilation params filter out intrinsics with unmet requirements, such as
    // stage specific ones. Good enough for documentation lookup.
    let compilation_params = ShaderCompilationParams::default();
    let symbols =
        ShaderIntrinsics::get(shading_language).get_intrinsics_symbol(&compilation_params);
    let mut matches: Vec<&ShaderSymbol> = symbols
        .iter()
        .filter(|symbol| match params.partial {
            true => symbol.label.to_lowercase().contains(&needle),
            false => symbol.label.to_lowercase() == needle,
        })
        .collect();
    // Exact matches first, then shortest names.
    matches.sort_by_key(|symbol| (symbol.label.to_lowercase() != needle, symbol.label.len()));
    let truncated = matches.len() > MAX_INTRINSIC_RESULTS;
    let intrinsics = matches
        .into_iter()
        .take(MAX_INTRINSIC_RESULTS)
        .map(|symbol| to_intrinsic(symbol, shading_language))
        .collect();
    LookupIntrinsicResult {
        intrinsics,
        truncated,
    }
}

fn to_intrinsic(symbol: &ShaderSymbol, shading_language: ShadingLanguage) -> Intrinsic {
    let signatures = match &symbol.data {
        ShaderSymbolData::Functions { signatures } => signatures
            .iter()
            .map(|signature| signature.format(&symbol.label, shading_language))
            .collect(),
        _ => vec![symbol.format(shading_language)],
    };
    let (description, link) = match symbol.mode.map_intrinsic() {
        Some(intrinsic) => (intrinsic.description.clone(), intrinsic.link.clone()),
        None => (String::new(), None),
    };
    let kind = match symbol.get_type() {
        ShaderSymbolType::Functions => "function",
        ShaderSymbolType::Types => "type",
        ShaderSymbolType::Constants => "constant",
        ShaderSymbolType::Variables => "variable",
        ShaderSymbolType::Keyword => "keyword",
        ShaderSymbolType::Macros => "macro",
        ShaderSymbolType::Include => "include",
        ShaderSymbolType::CallExpression => "call",
    };
    Intrinsic {
        name: symbol.label.clone(),
        kind: kind.into(),
        signatures,
        description,
        link,
    }
}

#[tokio::main]
async fn main() -> Result<(), Box<dyn std::error::Error>> {
    // stdout carries the protocol, so nothing else may be printed there.
    let service = ShaderSenseMcp.serve(stdio()).await?;
    service.waiting().await?;
    Ok(())
}
