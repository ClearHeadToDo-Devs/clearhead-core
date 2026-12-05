//! Resolve predecessor references against a workspace, then check ancestry at the source.

use std::collections::{HashMap, HashSet};

use uuid::Uuid;

use crate::domain::{Action, Charter, DomainModel};
use crate::reference::{
    LocalActions, ReferenceError, ReferenceErrorKind, ReferenceOptions, ReferenceTarget,
    resolve_reference_with_local_actions,
};

use super::actions::{LintDiagnostic, ParsedDocument, SourceRange, SourcedAction};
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
            doc.source_map.get(&id).map(|s| s.root)
        })
    }

    pub(super) fn lint_local(
        &self,
        actions: &[Action],
        charter_id: Option<Uuid>,
        source_range: impl Fn(Uuid) -> Option<SourceRange>,
    ) -> Vec<LintDiagnostic> {
        self.lint(
            actions
                .iter()
                .map(|action| (action, source_range(action.id))),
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
                .map(|s| (&s.action, s.source_metadata.as_ref().map(|m| m.root))),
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

    /// Apply the W018 fix: write `#` before each bare UUID reference in `source`,
    /// keeping the characters as written. `doc` must be the parse of `source`.
    pub fn fix_bare_uuid_references(&self, source: &str, doc: &ParsedDocument) -> String {
        let local = LocalActions {
            actions: &doc.actions,
            charter_id: None,
        };
        let mut lines: Vec<String> = source.split('\n').map(str::to_owned).collect();
        for action in &doc.actions {
            let (Some(predecessors), Some(metadata)) =
                (&action.predecessors, doc.source_map.get(&action.id))
            else {
                continue;
            };
            for (predecessor, range) in predecessors.iter().zip(&metadata.predecessors) {
                if !self.bare_uuid_reference(&predecessor.raw_ref, local) {
                    continue;
                }
                let Some(line) = lines.get_mut(range.start_row) else {
                    continue;
                };
                // The reference follows its `<`, possibly after a space.
                if let Some(offset) = line[range.start_col..].find(&predecessor.raw_ref) {
                    line.insert(range.start_col + offset, '#');
                }
            }
        }
        lines.join("\n")
    }

    fn lint<'a>(
        &self,
        actions: impl Iterator<Item = (&'a Action, Option<SourceRange>)>,
        local: LocalActions<'_>,
    ) -> Vec<LintDiagnostic> {
        let actions: Vec<_> = actions.collect();
        let by_id: HashMap<_, _> = actions
            .iter()
            .map(|(action, _)| (action.id, *action))
            .collect();
        let mut diagnostics = Vec::new();
        for (action, range) in actions {
            let (Some(predecessors), Some(range)) = (&action.predecessors, range) else {
                continue;
            };
            for predecessor in predecessors {
                if let Some(diagnostic) =
                    self.check_uuid_reference(&predecessor.raw_ref, range, local)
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
