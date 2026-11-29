//! Compatibility for command arguments not yet migrated to UUID sigils.
//!
//! Do not use this for authored domain references or predecessors. Decision 65
//! step 2 changes those references; CLI argument syntax is deferred to step 4.

use super::{ReferenceEntity, ReferenceMatch, ReferenceSelection};
use uuid::Uuid;

fn uuid_input(input: &str) -> Option<String> {
    let input = input.trim();
    if input.starts_with('#') {
        return Some(input.to_string());
    }
    if let Ok(id) = Uuid::parse_str(input) {
        // CLI compatibility accepts exported URNs; normalize them before
        // passing through the stricter authored-reference grammar.
        return Some(format!("#{id}"));
    }
    if !input.bytes().all(|c| c.is_ascii_hexdigit() || c == b'-') {
        return None;
    }
    let compact = input.replace('-', "");
    (compact.len() >= 4).then(|| format!("#{compact}"))
}

/// Preserve the pre-sigil UUID matching contract for argument filters.
pub fn match_uuid_reference(id: Uuid, input: &str) -> Option<ReferenceMatch> {
    super::match_uuid_reference(id, &uuid_input(input)?)
}

/// Preserve UUID-before-alias argument selection until CLI adoption.
pub fn select_reference<T: ReferenceEntity>(items: &[T], input: &str) -> ReferenceSelection {
    select_reference_where(items, input, |_| true)
}

/// Preserve argument selection among candidates accepted by `predicate`.
pub fn select_reference_where<T: ReferenceEntity>(
    items: &[T],
    input: &str,
    predicate: impl Fn(&T) -> bool,
) -> ReferenceSelection {
    if let Some(uuid_input) = uuid_input(input) {
        let selected = super::select_reference_where(items, &uuid_input, &predicate);
        if selected != ReferenceSelection::NotFound || Uuid::parse_str(input.trim()).is_ok() {
            return selected;
        }
    }
    super::select_reference_where(items, input, predicate)
}
