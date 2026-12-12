use lsp_types::{request::Request, Position, TextDocumentPositionParams, Url};
use serde::{Deserialize, Serialize};
use shader_sense::{position::ShaderPosition, symbols::required_defines::get_required_defines};

use crate::server::{common::ServerLanguageError, ServerLanguage};

/// Custom LSP request (client -> server), method `textDocument/requiredDefines`.
///
/// Given a position in a document, return the defines that must be set, with their value, for
/// the position to be in active preprocessor regions. This is computed from the regions of the
/// document only, so defines coming from includes are not taken into account, and conditions
/// that cannot be solved are ignored. A client can use it to create a shader variant that
/// targets the code at this position.
#[derive(Debug)]
pub enum RequiredDefinesRequest {}

#[derive(Debug, Eq, PartialEq, Clone, Deserialize, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct RequiredDefinesParams {
    #[serde(flatten)]
    pub text_document_position: TextDocumentPositionParams,
}

#[derive(Debug, Eq, PartialEq, Clone, Deserialize, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct RequiredDefine {
    pub name: String,
    pub value: String,
}

impl Request for RequiredDefinesRequest {
    type Params = RequiredDefinesParams;
    type Result = Vec<RequiredDefine>;
    const METHOD: &'static str = "textDocument/requiredDefines";
}

impl ServerLanguage {
    pub fn recolt_required_defines(
        &mut self,
        uri: &Url,
        position: Position,
    ) -> Result<Vec<RequiredDefine>, ServerLanguageError> {
        let cached_file = self.get_cachable_file(uri)?;
        // Regions are computed with the cache, and hold the parsed conditions.
        let regions = &cached_file
            .get_data()
            .symbol_cache
            .get_preprocessor()
            .regions;
        let defines = get_required_defines(
            regions,
            &ShaderPosition::new(position.line, position.character),
        );
        // Defines that must not be set are simply not returned.
        Ok(defines
            .into_iter()
            .filter_map(|define| {
                define.value.map(|value| RequiredDefine {
                    name: define.name,
                    value,
                })
            })
            .collect())
    }
}
