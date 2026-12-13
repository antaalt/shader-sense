use std::{
    cell::RefCell,
    collections::{HashMap, HashSet},
    path::{Path, PathBuf},
};

use rspirv::binary::Disassemble;
use shader_slang::Blob;

use crate::{
    include::{canonicalize, IncludeHandler},
    position::{ShaderFileRange, ShaderPosition},
    shader::{ShaderParams, ShaderStage},
    shader_error::{ShaderDiagnostic, ShaderDiagnosticList, ShaderDiagnosticSeverity, ShaderError},
    validator::validator::{CompilationResult, ValidatorImpl},
};

type IncludeCallback<'a> = &'a mut dyn FnMut(&Path) -> Option<String>;

struct SlangIncludeHandler {
    // Slang calls load_file through &self, so use interior mutability.
    include_handler: RefCell<IncludeHandler>,
    // Lifetime is erased to 'static as required by shader_slang. See SAFETY in new.
    include_callback: RefCell<IncludeCallback<'static>>,
}

impl SlangIncludeHandler {
    /// SAFETY: The returned handler borrows `include_callback` with an erased lifetime.
    /// The caller must ensure the handler (and the slang session owning it) is dropped
    /// before `include_callback` goes out of scope.
    pub unsafe fn new<'a>(
        file: &Path,
        includes: Vec<PathBuf>,
        path_remapping: HashMap<PathBuf, PathBuf>,
        include_callback: IncludeCallback<'a>,
    ) -> Self {
        let include_callback: IncludeCallback<'static> =
            unsafe { std::mem::transmute(include_callback) };
        Self {
            include_handler: RefCell::new(IncludeHandler::main(file, includes, path_remapping)),
            include_callback: RefCell::new(include_callback),
        }
    }
}

// SAFETY: FileSystemTrait requires Send + Sync, but the handler is only used by slang
// synchronously from the thread that created the session, during validate_shader.
// It is never shared or sent across threads.
unsafe impl Sync for SlangIncludeHandler {}
unsafe impl Send for SlangIncludeHandler {}

impl shader_slang::FileSystemTrait for SlangIncludeHandler {
    fn load_file(&self, path: &str) -> Option<Blob> {
        let mut include_handler = self.include_handler.borrow_mut();
        let mut include_callback = self.include_callback.borrow_mut();
        match include_handler.search_in_includes(Path::new(path), &mut **include_callback) {
            Some((content, include)) => {
                include_handler.push_directory_stack(&include);
                Some(shader_slang::Blob::new(content.as_bytes()))
            }
            None => None,
        }
    }
}

pub struct Slang {
    // Cache regex for parsing slang rich diagnostic format:
    //
    // error[E30015]: undefined identifier
    //   --> ./path/to/shader.slang:63:12
    //    |
    // 63 | void g() { undefinedThing = 1; }
    //    |            ^^^^^^^^^^^^^^ undefined identifier 'undefinedThing'.
    // ---'
    header_regex: regex::Regex,
    location_regex: regex::Regex,
    label_regex: regex::Regex,
}

/// Diagnostic being parsed.
struct SlangDiagnostic {
    severity: ShaderDiagnosticSeverity,
    code: Option<String>,
    message: String,
    location: Option<(String, u32, u32)>, // path, line, column (1-based)
    label: Option<(u32, String)>,         // caret width, label message
}

impl Slang {
    pub fn new() -> Self {
        Self {
            header_regex: regex::Regex::new(
                r"^(?:abort compilation:\s*)?(?:fatal\s+)?(error|warning|note|hint|info|information)(?:\[(E\d+)\])?\s*:\s*(.*)$",
            )
            .unwrap(),
            // Path might contain ':' on Windows, so match line & column from the end.
            location_regex: regex::Regex::new(r"^\s*-->\s*(.+):(\d+):(\d+)\s*$").unwrap(),
            label_regex: regex::Regex::new(r"^\s*\|\s*([\^~]+)\s*(.*)$").unwrap(),
        }
    }
    fn parse_severity(level: &str) -> ShaderDiagnosticSeverity {
        match level {
            "error" => ShaderDiagnosticSeverity::Error,
            "warning" => ShaderDiagnosticSeverity::Warning,
            "note" | "info" | "information" => ShaderDiagnosticSeverity::Information,
            "hint" => ShaderDiagnosticSeverity::Hint,
            _ => ShaderDiagnosticSeverity::Error,
        }
    }
    fn resolve_path(reported_path: &str, file_path: &Path) -> PathBuf {
        let reported_path = Path::new(reported_path.trim());
        if reported_path == file_path {
            return file_path.into();
        }
        // Includes are reported with the path given to the file system.
        match (canonicalize(reported_path), canonicalize(file_path)) {
            (Ok(reported), Ok(main)) if reported == main => file_path.into(),
            (Ok(reported), _) => reported,
            (Err(_), _) => file_path.into(),
        }
    }
    fn parse_errors(
        &self,
        errors: &str,
        file_path: &Path,
        _params: &ShaderParams,
    ) -> Result<ShaderDiagnosticList, ShaderError> {
        // First pass: group lines into diagnostics.
        let mut diagnostics: Vec<SlangDiagnostic> = Vec::new();
        for line in errors.lines() {
            if let Some(capture) = self.header_regex.captures(line) {
                diagnostics.push(SlangDiagnostic {
                    severity: Self::parse_severity(capture.get(1).map_or("", |m| m.as_str())),
                    code: capture.get(2).map(|m| m.as_str().to_string()),
                    message: capture.get(3).map_or("", |m| m.as_str()).trim().to_string(),
                    location: None,
                    label: None,
                });
            } else if let Some(diagnostic) = diagnostics.last_mut() {
                if let Some(capture) = self.location_regex.captures(line) {
                    if diagnostic.location.is_none() {
                        let path = capture.get(1).map_or("", |m| m.as_str()).to_string();
                        let line = capture
                            .get(2)
                            .map_or(0, |m| m.as_str().parse().unwrap_or(0));
                        let column = capture
                            .get(3)
                            .map_or(0, |m| m.as_str().parse().unwrap_or(0));
                        diagnostic.location = Some((path, line, column));
                    }
                } else if let Some(capture) = self.label_regex.captures(line) {
                    // Only keep first label, which is the primary one.
                    if diagnostic.label.is_none() {
                        let width = capture.get(1).map_or(0, |m| m.as_str().chars().count());
                        let label = capture.get(2).map_or("", |m| m.as_str()).trim().to_string();
                        diagnostic.label = Some((width as u32, label));
                    }
                }
            }
        }
        // Diagnostics without location are summary of others (import failed, compilation ceased...).
        // Only keep them if there is nothing else to report.
        let has_located = diagnostics.iter().any(|d| d.location.is_some());
        let mut shader_error_list = ShaderDiagnosticList::empty();
        let mut seen = HashSet::new();
        for diagnostic in diagnostics {
            if has_located && diagnostic.location.is_none() {
                continue;
            }
            let (path, line, column) = match &diagnostic.location {
                Some((path, line, column)) => (Self::resolve_path(path, file_path), *line, *column),
                None => (file_path.into(), 0, 0),
            };
            // Label is usually more precise than the header (ie: "undefined identifier 'foo'.").
            let message = match &diagnostic.label {
                Some((_, label)) if !label.is_empty() => {
                    if label.starts_with(&diagnostic.message) {
                        label.clone()
                    } else {
                        format!("{}: {}", diagnostic.message, label)
                    }
                }
                _ => diagnostic.message.clone(),
            };
            let message = match &diagnostic.code {
                Some(code) => format!("{} ({})", message, code),
                None => message,
            };
            let width = diagnostic.label.as_ref().map_or(0, |(width, _)| *width);
            // Slang lines & columns are 1-based.
            let start = ShaderPosition::new(line.saturating_sub(1), column.saturating_sub(1));
            let end = ShaderPosition::new(start.line, start.pos + width);
            // Slang might output the same diagnostic multiple times.
            if !seen.insert((path.clone(), start.line, start.pos, message.clone())) {
                continue;
            }
            shader_error_list.push(ShaderDiagnostic {
                severity: diagnostic.severity,
                error: message,
                range: ShaderFileRange::new(path, start, end),
            });
        }

        if shader_error_list.is_empty() {
            return Err(ShaderError::InternalErr(format!(
                "Failed to parse errors: {}",
                errors
            )));
        }
        Ok(shader_error_list)
    }
}

impl From<shader_slang::Error> for ShaderError {
    fn from(value: shader_slang::Error) -> Self {
        match value {
            shader_slang::Error::Code(err) => {
                ShaderError::InternalErr(format!("Failed slang operation with error {}", err))
            }
            shader_slang::Error::Blob(blob) => ShaderError::InternalErr(format!(
                "Failed slang operation with blob {:?}",
                blob.as_slice()
            )),
        }
    }
}

impl ValidatorImpl for Slang {
    fn validate_shader(
        &self,
        shader_content: &str,
        file_path: &Path,
        params: &ShaderParams,
        include_callback: &mut dyn FnMut(&Path) -> Option<String>,
    ) -> Result<(CompilationResult, ShaderDiagnosticList), ShaderError> {
        // TODO:SLANG: this should not be recreated. But defines are part of global options...
        let global_session = shader_slang::GlobalSession::new().unwrap();
        let directory_path = file_path.parent().unwrap();
        let directory_path = directory_path.as_os_str().to_str().unwrap();
        let search_path = std::ffi::CString::new(directory_path).unwrap();

        // All compiler options are available through this builder.
        // New defines means new session required

        let session_options = shader_slang::CompilerOptions::default()
            .optimization(shader_slang::OptimizationLevel::High)
            .matrix_layout_row(true)
            .macro_define("key", "value");

        // TODO:SLANG: allow multiple target with settings for it
        let target_desc = shader_slang::TargetDesc::default()
            .format(shader_slang::CompileTarget::Spirv)
            .profile(global_session.find_profile("spirv_1_5"));

        let targets = [target_desc];
        let search_paths = [search_path.as_ptr()];
        // SAFETY: the handler is owned by the session, which is dropped at the end of this
        // function, before include_callback borrow ends.
        let include_handler = unsafe {
            SlangIncludeHandler::new(
                file_path,
                params.context.includes.clone(),
                params.context.path_remapping.clone(),
                include_callback,
            )
        };
        let session_desc = shader_slang::SessionDesc::default()
            .targets(&targets)
            .search_paths(&search_paths)
            .options(&session_options)
            .file_system(include_handler);

        let session =
            global_session
                .create_session(&session_desc)
                .ok_or(ShaderError::InternalErr(
                    "Failed to create slang session".into(),
                ))?;
        let file_path_str = file_path.to_string_lossy();
        match session.load_module_from_source_string("shader.slang", &file_path_str, shader_content)
        {
            Ok(module) => {
                let entry_point = if let Some(user_entry_point) = &params.compilation.entry_point {
                    let mut out_entry_point = None;
                    for entry_point in module.entry_points() {
                        if let Some(name) = entry_point.function_reflection().name() {
                            if name == user_entry_point {
                                out_entry_point = Some(entry_point);
                            }
                        }
                    }
                    out_entry_point
                } else {
                    None
                };
                if let Some(entry_point) = entry_point {
                    let component_type = session.create_composite_component_type(&[
                        module.clone().into(),
                        entry_point.into(),
                    ])?;
                    let linked = component_type.link()?;
                    let spirv_blob = linked.entry_point_code(0, 0)?;
                    Ok((
                        CompilationResult::Spirv(spirv_blob.as_slice().into()),
                        ShaderDiagnosticList::empty(),
                    ))
                } else {
                    Ok((CompilationResult::None, ShaderDiagnosticList::empty()))
                }
            }
            Err(errors) => Ok((
                CompilationResult::None,
                self.parse_errors(&errors.to_string(), file_path, params)?,
            )),
        }
    }

    fn support(&self, _shader_stage: ShaderStage) -> bool {
        // TODO:SLANG: should depend on target (SPIRV, DXIL...)
        true
    }

    fn disassemble(
        &self,
        compilation_result: &super::validator::CompilationResult,
    ) -> Result<String, ShaderError> {
        match compilation_result {
            CompilationResult::Spirv(spirv_bytes) => {
                // TODO: cache loader, but should be fine as its only called on compile request.
                let mut loader = rspirv::dr::Loader::new();
                rspirv::binary::Parser::new(&spirv_bytes, &mut loader)
                    .parse()
                    .map_err(|err| {
                        ShaderError::InternalErr(format!("Failed to disassemble SPIRV: {err}"))
                    })?;
                let module = loader.module();
                Ok(module.disassemble())
            }
            CompilationResult::None | CompilationResult::Dxil(_) | CompilationResult::Wgsl(_) => {
                Err(ShaderError::InternalErr(format!(
                    "Glslang cannot disassemble {compilation_result:?}."
                )))
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parse_slang_rich_diagnostics() {
        // Real slang output, with its duplicated lines.
        let output = r#"error[E20001]: unexpected token
  --> ./test/slang/shader.slang:23:5
   |
23 | vec2 uv = vec2(a / tau, r);
   | ^^^^ unexpected identifier, expected ';'
---'
error[E30015]: undefined identifier
error[E30015]: undefined identifier
  --> ./test/slang/shader.slang:63:12
  --> ./test/slang/shader.slang:63:12
   |
   |
63 | void g() { undefinedThing = 1; float x = 1; }
63 | void g() { undefinedThing = 1; float x = 1; }
   |            ^^^^^^^^^^^^^^ undefined identifier 'undefinedThing'.
   |            ^^^^^^^^^^^^^^ undefined identifier 'undefinedThing'.
---'
---'
error[E39999]: import failed due to compilation error
error[E39999]: import failed due to compilation error
fatal error[E40003]: compilation ceased
fatal error[E40003]: compilation ceased
abort compilation: fatal error[E40003]: compilation ceased
abort compilation: fatal error[E40003]: compilation ceased
"#;
        let file_path = canonicalize(Path::new("./test/slang/shader.slang")).unwrap();
        let diagnostics = Slang::new()
            .parse_errors(output, &file_path, &ShaderParams::default())
            .unwrap();
        assert_eq!(diagnostics.diagnostics.len(), 2, "{:#?}", diagnostics);
        let first = &diagnostics.diagnostics[0];
        assert!(matches!(first.severity, ShaderDiagnosticSeverity::Error));
        assert_eq!(
            first.error,
            "unexpected token: unexpected identifier, expected ';' (E20001)"
        );
        assert_eq!(first.range.range.start, ShaderPosition::new(22, 4));
        assert_eq!(first.range.range.end, ShaderPosition::new(22, 8));
        let second = &diagnostics.diagnostics[1];
        assert_eq!(
            second.error,
            "undefined identifier 'undefinedThing'. (E30015)"
        );
        assert_eq!(second.range.range.start, ShaderPosition::new(62, 11));
        assert_eq!(second.range.range.end, ShaderPosition::new(62, 25));
    }

    #[test]
    fn parse_slang_diagnostics_without_location() {
        let output = "fatal error[E40003]: compilation ceased\n";
        let diagnostics = Slang::new()
            .parse_errors(
                output,
                &canonicalize(Path::new("./test/slang/shader.slang")).unwrap(),
                &ShaderParams::default(),
            )
            .unwrap();
        assert_eq!(diagnostics.diagnostics.len(), 1);
    }
}

