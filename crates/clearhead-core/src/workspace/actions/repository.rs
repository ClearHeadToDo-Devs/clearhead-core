use super::source::SourceMetadata;
use crate::domain::Action;

/// An action paired with its file-layer source metadata.
///
/// `source_metadata` carries line/column positions for LSP diagnostics;
/// absent when loaded from disk rather than from a live parse. File
/// provenance is *not* stored per action — it derives from the enclosing
/// file/charter group (see [`ActionsFile.path`] / [`MarkdownCharter.actions_file`]),
/// which every consumer already iterates.
#[derive(Debug, Clone)]
pub struct SourcedAction {
    pub action: Action,
    pub source_metadata: Option<SourceMetadata>,
}

impl SourcedAction {
    /// The Action as its line wrote it: without the charter hint the loader
    /// gives a line that names no charter, so writing it back adds no
    /// `*<charter>`.
    pub fn as_written(&self) -> Action {
        let mut action = self.action.clone();
        if self
            .source_metadata
            .as_ref()
            .is_some_and(|metadata| metadata.charter.is_none())
        {
            action.charter = None;
        }
        action
    }
}
