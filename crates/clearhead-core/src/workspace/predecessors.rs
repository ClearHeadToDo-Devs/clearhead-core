//! Resolve predecessor references against a workspace, then check ancestry at the source.

use std::collections::{HashMap, HashSet};

use uuid::Uuid;

use crate::domain::{Action, Charter, DomainModel};
use crate::reference::{
    LocalActions, ReferenceError, ReferenceErrorKind, ReferenceOptions, ReferenceTarget,
    resolve_reference_with_local_actions,
};

use super::actions::{LintDiagnostic, ParsedDocument, SourceMetadata, SourceRange, SourcedAction};
use super::charter::MarkdownCharter;

/// The active Action and Charter candidates for `<`, without calendar Plans.
/// Unstamped template steps are visible only while checking their own source.
#[derive(Default)]
pub struct PredecessorScope {
    model: DomainModel,
}

/// The codes this scope reports, as workspace findings and as file diagnostics.
pub const REFERENCE_CODES: [&str; 3] = ["E009", "W011", "W018"];

impl PredecessorScope {
    pub fn new(charters: &[MarkdownCharter]) -> Self {
        Self {
            model: DomainModel {
                charters: charters
                    .iter()
                    .map(|charter| Charter {
                        id: charter.id,
                        alias: charter.alias.clone(),
                        title: charter.title.clone(),
                        parent: charter.parent.clone(),
                        actions: charter
                            .actions
                            .iter()
                            .map(|source| source.action.clone())
                            .collect(),
                        ..Default::default()
                    })
                    .collect(),
                objectives: Vec::new(),
            },
        }
    }

    pub(super) fn resolve(&self, reference: &str) -> Result<ReferenceTarget, ReferenceError> {
        self.resolve_with_local(reference, LocalActions::default())
    }

    pub(super) fn resolve_with_local(
        &self,
        reference: &str,
        local: LocalActions<'_>,
    ) -> Result<ReferenceTarget, ReferenceError> {
        resolve_reference_with_local_actions(
            &self.model,
            reference,
            &ReferenceOptions::default(),
            local,
        )
    }

    /// Check a template or standalone file, which is not among the active candidates.
    pub fn lint_document(&self, doc: &ParsedDocument) -> Vec<LintDiagnostic> {
        if !doc.syntax_errors.is_empty() {
            return Vec::new();
        }
        self.lint_local(&doc.actions, None, |id| {
            doc.source_map.get(&id).map(Source::from)
        })
    }

    pub(super) fn lint_local<'s>(
        &self,
        actions: &[Action],
        charter_id: Option<Uuid>,
        source: impl Fn(Uuid) -> Option<Source<'s>>,
    ) -> Vec<LintDiagnostic> {
        self.lint(
            actions.iter().map(|action| (action, source(action.id))),
            LocalActions {
                actions,
                charter_id,
            },
        )
    }

    pub(super) fn lint_active(&self, actions: &[SourcedAction]) -> Vec<LintDiagnostic> {
        self.lint(
            actions
                .iter()
                .map(|s| (&s.action, s.source_metadata.as_ref().map(Source::from))),
            LocalActions::default(),
        )
    }

    /// W011 for a `#` prefix shared by several actions, W018 for a bare
    /// reference that matches no alias but exactly one UUID.
    fn check_uuid_reference(
        &self,
        reference: &str,
        range: SourceRange,
        local: LocalActions<'_>,
    ) -> Option<LintDiagnostic> {
        if reference.starts_with('#') {
            let ambiguous = self
                .resolve_with_local(reference, local)
                .is_err_and(|error| error.is_ambiguous());
            return ambiguous.then(|| {
                LintDiagnostic::warning(
                    "W011",
                    format!(
                        "'{reference}' matches more than one UUID; add characters until it is unique, or use an alias (W011)"
                    ),
                    range,
                )
            });
        }
        self.bare_uuid_reference(reference, local).then(|| {
            LintDiagnostic::warning(
                "W018",
                format!(
                    "'{reference}' reads as an alias but names a UUID; write '#{reference}' (W018)"
                ),
                range,
            )
        })
    }

    /// A bare reference that matches no alias, not even ambiguously, yet names
    /// exactly one Action or Charter UUID as written.
    fn bare_uuid_reference(&self, reference: &str, local: LocalActions<'_>) -> bool {
        self.resolve_with_local(reference, local)
            .is_err_and(|error| error.kind() == ReferenceErrorKind::NotFound)
            && matches!(
                self.resolve_with_local(&format!("#{reference}"), local),
                Ok(ReferenceTarget::Action(_) | ReferenceTarget::Charter(_))
            )
    }

    fn lint<'a>(
        &self,
        actions: impl Iterator<Item = (&'a Action, Option<Source<'a>>)>,
        local: LocalActions<'_>,
    ) -> Vec<LintDiagnostic> {
        let actions: Vec<_> = actions.collect();
        let by_id: HashMap<_, _> = actions
            .iter()
            .map(|(action, _)| (action.id, *action))
            .collect();
        let mut diagnostics = Vec::new();
        for (action, source) in actions {
            let (Some(predecessors), Some(source)) = (&action.predecessors, source) else {
                continue;
            };
            let range = source.root;
            for (index, predecessor) in predecessors.iter().enumerate() {
                let reference = source.predecessors.get(index).copied().unwrap_or(range);
                if let Some(diagnostic) =
                    self.check_uuid_reference(&predecessor.raw_ref, reference, local)
                {
                    diagnostics.push(diagnostic);
                }
            }
            let Some(mut parent) = action.parent_id else {
                continue;
            };
            let mut ancestors = HashSet::new();
            while let Some(ancestor) = by_id.get(&parent) {
                if ancestor.id == action.id || !ancestors.insert(parent) {
                    break;
                }
                let Some(next) = ancestor.parent_id else {
                    break;
                };
                parent = next;
            }
            for predecessor in predecessors {
                let Ok(ReferenceTarget::Action(id)) =
                    self.resolve_with_local(&predecessor.raw_ref, local)
                else {
                    continue;
                };
                if ancestors.contains(&id) {
                    diagnostics.push(LintDiagnostic::error(
                        "E009",
                        format!(
                            "predecessor '{}' resolves to ancestor '{}'",
                            predecessor.raw_ref, by_id[&id].name
                        ),
                        range,
                    ));
                }
            }
        }
        diagnostics
    }
}

/// Where an action and each of its predecessor references were written.
#[derive(Clone, Copy)]
pub(super) struct Source<'a> {
    pub root: SourceRange,
    /// Parallel to the action's predecessors; a missing span falls back to `root`.
    pub predecessors: &'a [SourceRange],
}

impl<'a> From<&'a SourceMetadata> for Source<'a> {
    fn from(metadata: &'a SourceMetadata) -> Self {
        Self {
            root: metadata.root,
            predecessors: &metadata.predecessors,
        }
    }
}

/// Apply the W018 fix to `source`: write `#` before each reference the lint
/// reported as W018, keeping its characters as written. `diagnostics` must be
/// the lint of `source` (in the scope it is checked in), so the fix decides
/// exactly as the lint does; other codes are ignored.
pub fn fix_bare_uuid_references(source: &str, diagnostics: &[LintDiagnostic]) -> String {
    let line_starts: Vec<usize> = std::iter::once(0)
        .chain(source.match_indices('\n').map(|(at, _)| at + 1))
        .collect();
    let mut offsets: Vec<usize> = diagnostics
        .iter()
        .filter(|diagnostic| diagnostic.code == "W018")
        .filter_map(|diagnostic| {
            let offset = line_starts.get(diagnostic.range.start_row)? + diagnostic.range.start_col;
            source.is_char_boundary(offset).then_some(offset)
        })
        .collect();
    // Insert from the end so earlier offsets stay valid.
    offsets.sort_unstable_by(|a, b| b.cmp(a));
    offsets.dedup();
    let mut fixed = source.to_owned();
    for offset in offsets {
        fixed.insert(offset, '#');
    }
    fixed
}
