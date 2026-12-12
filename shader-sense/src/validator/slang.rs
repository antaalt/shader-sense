use std::{
    cell::RefCell,
    collections::HashMap,
    path::{Path, PathBuf},
};

use shader_slang::Blob;

use crate::{
    include::IncludeHandler,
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
    // Cache regex for parsing.
    diagnostic_regex: regex::Regex,
}

impl Slang {
    pub fn new() -> Self {
        Self {
            diagnostic_regex: regex::Regex::new(
                r"(?m)^(.+?)\((\d+)\)\: (warning|error|note|hint) (\d+)\:(.*?)",
            )
            .unwrap(),
        }
    }
    fn parse_errors(
        &self,
        errors: &String,
        file_path: &Path,
        _params: &ShaderParams,
    ) -> Result<ShaderDiagnosticList, ShaderError> {
        let mut shader_error_list = ShaderDiagnosticList::empty();

        for capture in self.diagnostic_regex.captures_iter(errors.as_str()) {
            let _relative_path = capture.get(1).map_or("", |m| m.as_str());
            let line = capture.get(2).map_or("", |m| m.as_str());
            let level = capture.get(3).map_or("", |m| m.as_str());
            let _code = capture.get(4).map_or("", |m| m.as_str());
            let msg = capture.get(5).map_or("", |m| m.as_str());
            let file_path: PathBuf = file_path.into(); // TODO: handle includes.
            let line = line.parse::<u32>().unwrap_or(0);
            //let pos = pos.parse::<u32>().unwrap_or(0);
            shader_error_list.push(ShaderDiagnostic {
                severity: match level {
                    "error" => ShaderDiagnosticSeverity::Error,
                    "warning" => ShaderDiagnosticSeverity::Warning,
                    "note" => ShaderDiagnosticSeverity::Information,
                    "hint" => ShaderDiagnosticSeverity::Hint,
                    _ => ShaderDiagnosticSeverity::Error,
                },
                error: String::from(msg),
                range: ShaderFileRange::new(
                    file_path.clone(),
                    ShaderPosition::new(line, 0),
                    ShaderPosition::new(line, 0),
                ),
            });
        }

        if shader_error_list.is_empty() {
            return Err(ShaderError::InternalErr(format!(
                "Failed to parse errors: {}",
                errors
            )));
        }
        return Ok(shader_error_list);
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
        // TODO: this should not be recreated.
        let global_session = shader_slang::GlobalSession::new().unwrap();
        // TODO: how to get memory ?
        let directory_path = file_path.parent().unwrap();
        let directory_path = directory_path.as_os_str().to_str().unwrap();
        let search_path = std::ffi::CString::new(directory_path).unwrap();

        // All compiler options are available through this builder.
        // New defines means new session required

        let session_options = shader_slang::CompilerOptions::default()
            .optimization(shader_slang::OptimizationLevel::High)
            .matrix_layout_row(true)
            .macro_define("key", "value");

        let target_desc = shader_slang::TargetDesc::default()
            .format(shader_slang::CompileTarget::Dxil)
            .profile(global_session.find_profile("sm_6_5"));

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

        let session = global_session.create_session(&session_desc).unwrap();
        //session.load_module(name);
        let file_path_str = file_path.to_string_lossy();
        match session.load_module_from_source_string("shader.slang", &file_path_str, shader_content)
        {
            Ok(_module) => Ok((CompilationResult::None, ShaderDiagnosticList::empty())),
            Err(errors) => Ok((
                CompilationResult::None,
                self.parse_errors(&errors.to_string(), file_path, params)?,
            )),
        }
    }

    fn support(&self, _shader_stage: ShaderStage) -> bool {
        true // TODO:SLANG: check support
    }

    fn disassemble(
        &self,
        _compilation_result: &super::validator::CompilationResult,
    ) -> Result<String, ShaderError> {
        todo!()// TODO:SLANG:
    }
}
