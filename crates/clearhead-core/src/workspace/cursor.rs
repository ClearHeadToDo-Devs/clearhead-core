//! The entity a position in an `.actions` document names, for editor features.

use std::collections::HashSet;

use uuid::Uuid;

use super::actions::{ParsedDocument, SourceRange};
use super::charter::MarkdownCharter;
use super::predecessors::PredecessorScope;
use crate::domain::Action;
use crate::reference::{LocalActions, ReferenceTarget};

/// The entity named at `row` and byte `column`: the target of a predecessor
/// reference or `*charter`, else the action written there. A reference that
/// does not resolve names nothing, so it is never mistaken for its own action.
pub fn entity_at(
    document: &ParsedDocument,
    charters: &[MarkdownCharter],
    row: usize,
    column: usize,
) -> Option<Uuid> {
    let (action, source) = document
        .actions
        .iter()
        .filter_map(|action| Some((action, document.source_map.get(&action.id)?)))
        .find(|(_, source)| {
            (source.line_range.start_row..=source.line_range.end_row).contains(&row)
        })?;

    let predecessor = source
        .predecessors
        .iter()
        .zip(action.predecessors.iter().flatten())
        .find(|(range, _)| contains(&with_sigil(range), row, column))
        .map(|(_, predecessor)| predecessor.raw_ref.clone());
    let charter = || {
        source
            .charter
            .filter(|range| contains(range, row, column))
            .and(action.charter.as_ref())
            .map(|name| format!("c:{name}"))
    };

    let Some(reference) = predecessor.or_else(charter) else {
        return Some(action.id);
    };
    // Template steps and unsaved lines are candidates only from their own file.
    let active: HashSet<Uuid> = charters
        .iter()
        .flat_map(|charter| &charter.actions)
        .map(|sourced| sourced.action.id)
        .collect();
    let unlisted: Vec<Action> = document
        .actions
        .iter()
        .filter(|action| !active.contains(&action.id))
        .cloned()
        .collect();
    let local = LocalActions {
        actions: &unlisted,
        charter_id: None,
    };
    match PredecessorScope::new(charters)
        .resolve_with_local(&reference, local)
        .ok()?
    {
        ReferenceTarget::Action(id) | ReferenceTarget::Charter(id) | ReferenceTarget::Plan(id) => {
            Some(id)
        }
    }
}

/// A predecessor's span starts after its `<`; the cursor may sit on it.
fn with_sigil(range: &SourceRange) -> SourceRange {
    SourceRange {
        start_col: range.start_col.saturating_sub(1),
        ..*range
    }
}

fn contains(range: &SourceRange, row: usize, column: usize) -> bool {
    (range.start_row, range.start_col) <= (row, column)
        && (row, column) < (range.end_row, range.end_col)
}
