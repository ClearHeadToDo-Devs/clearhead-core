//! Cross-domain reference resolution.
//!
//! Resolves aliases, `#`-marked UUIDs, and alias paths to typed [`ReferenceTarget`]s.
//!
//! # Reference Syntax
//!
//! | Form | Example | Resolves to |
//! |------|---------|-------------|
//! | Full UUID | `#019de698-0eb4-7ed1-b763-999f7a22282a` | Any target type |
//! | Short prefix (≥4 hex chars) | `#019de698` | Any target type |
//! | Alias | `staging-deploy`, `deadbeef` | Charter or Action |
//! | Path | `work/feature` | Aliases of nested entities |
//! | Prefixed | `c:work`, `p:#11223344`, `a:#019de698` | Scoped to type |
//!
//! Syntax chooses the identity namespace: `#` references match UUIDs only;
//! bare references match aliases only. Neither falls back to the other. UUID
//! references stand alone, never as path segments. Multiple matches are
//! ambiguous, regardless of entity type or collection order. Plans have no alias.
//! Frontmatter fields have a separate rule: charter parents and objective
//! references also accept a complete bare UUID, not a bare UUID prefix.

use crate::domain::{Action, Charter, DomainModel, Objective, Plan};
use crate::workspace::MarkdownCharter;
use std::fmt;
use uuid::Uuid;

/// The resolved target of a reference lookup.
///
/// Carries the UUID of the matched entity and its type, so callers can
/// dispatch to the appropriate domain object without a second search.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ReferenceTarget {
    /// A resolved [`Charter`] UUID.
    Charter(Uuid),
    /// A resolved [`Plan`] UUID.
    Plan(Uuid),
    /// A resolved [`Action`] UUID.
    Action(Uuid),
}

/// Controls how alias segments are matched during resolution.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MatchMode {
    /// Case-insensitive exact string match against an alias.
    Exact,
}

/// The canonical way an entity matched a reference string.
///
/// The input syntax selects UUID identity or alias matching, never both.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum ReferenceMatch {
    /// The input parsed as the entity's complete UUID.
    FullUuid,
    /// The input was an unambiguous-capable UUID prefix of at least four hex digits.
    ShortUuid,
    /// The input exactly matched the entity's alias, ignoring ASCII case.
    Alias,
}

/// A domain entity that participates in canonical reference resolution.
pub trait ReferenceEntity {
    /// Stable entity identity.
    fn reference_id(&self) -> Uuid;
    /// Human-readable alias, when this entity type supports aliases.
    fn reference_alias(&self) -> Option<&str>;
}

impl ReferenceEntity for Charter {
    fn reference_id(&self) -> Uuid {
        self.id
    }

    fn reference_alias(&self) -> Option<&str> {
        self.alias.as_deref()
    }
}

impl ReferenceEntity for Objective {
    fn reference_id(&self) -> Uuid {
        self.id
    }

    fn reference_alias(&self) -> Option<&str> {
        self.alias.as_deref()
    }
}

impl ReferenceEntity for MarkdownCharter {
    fn reference_id(&self) -> Uuid {
        self.id
    }

    fn reference_alias(&self) -> Option<&str> {
        self.alias.as_deref()
    }
}

impl ReferenceEntity for Action {
    fn reference_id(&self) -> Uuid {
        self.id
    }

    fn reference_alias(&self) -> Option<&str> {
        self.alias.as_deref()
    }
}

impl ReferenceEntity for Plan {
    fn reference_id(&self) -> Uuid {
        self.id
    }

    fn reference_alias(&self) -> Option<&str> {
        None
    }
}

impl<T: ReferenceEntity + ?Sized> ReferenceEntity for &T {
    fn reference_id(&self) -> Uuid {
        (*self).reference_id()
    }

    fn reference_alias(&self) -> Option<&str> {
        (*self).reference_alias()
    }
}

/// Result of selecting a reference from a candidate collection.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ReferenceSelection {
    /// No candidate matched UUID or alias syntax.
    NotFound,
    /// Exactly one candidate matched the syntax-selected namespace.
    Unique {
        index: usize,
        matched_by: ReferenceMatch,
    },
    /// Multiple candidates matched the syntax-selected namespace.
    Ambiguous {
        indices: Vec<usize>,
        matched_by: ReferenceMatch,
    },
}

/// Select one entity using syntax-selected UUID/alias matching and ambiguity rules.
pub fn select_reference<T: ReferenceEntity>(items: &[T], input: &str) -> ReferenceSelection {
    select_reference_where(items, input, |_| true)
}

/// Select one entity among candidates accepted by `predicate`.
///
/// `#` references match UUIDs only, while bare references match aliases only.
/// Multiple matches are returned as [`ReferenceSelection::Ambiguous`] rather
/// than silently choosing collection order.
pub fn select_reference_where<T: ReferenceEntity>(
    items: &[T],
    input: &str,
    predicate: impl Fn(&T) -> bool,
) -> ReferenceSelection {
    select_reference_by(items, input, predicate, match_entity_reference)
}

/// Select a command argument's target among candidates accepted by `predicate`.
///
/// Arguments follow the reference syntax: `#` references and `urn:uuid:` IRIs
/// match UUIDs, bare arguments match aliases. A malformed UUID reference is an
/// [`ReferenceErrorKind::InvalidSyntax`] error. A bare argument that matches no
/// alias but a UUID is a [`ReferenceErrorKind::NotFound`] error whose message
/// suggests the quoted `#` form. Otherwise nothing found is `Ok(NotFound)`, so
/// a caller may fall back to a search that is not reference resolution.
pub fn select_argument_reference_where<T: ReferenceEntity>(
    items: &[T],
    input: &str,
    predicate: impl Fn(&T) -> bool,
) -> Result<ReferenceSelection, ReferenceError> {
    let input = input.trim();
    check_uuid_reference_syntax(input)?;
    let selection = select_reference_where(items, input, &predicate);
    if selection == ReferenceSelection::NotFound {
        let candidates = items.iter().filter(|item| predicate(item));
        if let Some(hint) = bare_uuid_hint(candidates, input) {
            return Err(ReferenceError::not_found(format!(
                "Nothing matches '{input}'. {hint}"
            )));
        }
    }
    Ok(selection)
}

/// [`select_argument_reference_where`] over every candidate.
pub fn select_argument_reference<T: ReferenceEntity>(
    items: &[T],
    input: &str,
) -> Result<ReferenceSelection, ReferenceError> {
    select_argument_reference_where(items, input, |_| true)
}

/// Require a well-formed UUID reference, for an argument naming an entity
/// that has no alias (a Plan). A bare argument is an error that suggests the
/// quoted `#` form.
pub fn require_uuid_reference(input: &str) -> Result<(), ReferenceError> {
    let input = input.trim();
    check_uuid_reference_syntax(input)?;
    if is_uuid_reference_syntax(input) {
        return Ok(());
    }
    Err(ReferenceError::invalid_syntax(format!(
        "'{input}' is not a UUID reference, and Plans have no alias. Write '#{input}', \
         quoted because # starts a shell comment, or urn:uuid:<full uuid>"
    )))
}

/// Explain that a bare argument matching no alias matches UUIDs instead.
///
/// Returns `None` unless `input` is a bare full UUID or 4–32 hex digits that
/// prefix at least one candidate's UUID.
fn bare_uuid_hint<T: ReferenceEntity>(
    candidates: impl IntoIterator<Item = T>,
    input: &str,
) -> Option<String> {
    if is_uuid_reference_syntax(input) {
        return None;
    }
    let prefix = match Uuid::parse_str(input) {
        Ok(id) => id.simple().to_string(),
        Err(_)
            if (4..=32).contains(&input.len()) && input.bytes().all(|c| c.is_ascii_hexdigit()) =>
        {
            input.to_ascii_lowercase()
        }
        Err(_) => return None,
    };
    let ids: Vec<Uuid> = candidates
        .into_iter()
        .map(|candidate| candidate.reference_id())
        .filter(|id| id.simple().to_string().starts_with(&prefix))
        .collect();
    let urn = match ids.as_slice() {
        [] => return None,
        [id] => format!(", or as urn:uuid:{id}, which needs no quotes"),
        _ => String::new(),
    };
    let listed = ids
        .iter()
        .map(Uuid::to_string)
        .collect::<Vec<_>>()
        .join(", ");
    Some(format!(
        "A bare argument is an alias, and '{input}' matches no alias but the UUID of {listed}. \
         Write a UUID reference with the # sigil, quoted because # starts a shell comment: \
         '#{input}'{urn}"
    ))
}

/// Select a frontmatter field's target, also accepting a complete bare UUID.
pub(crate) fn select_frontmatter_reference<T: ReferenceEntity>(
    items: &[T],
    input: &str,
) -> ReferenceSelection {
    select_reference_by(items, input, |_| true, match_frontmatter_reference)
}

/// Resolve a frontmatter field against its complete candidate collection.
/// Missing and ambiguous references deliberately produce no semantic link.
pub(crate) fn resolve_frontmatter_reference<'a, T: ReferenceEntity>(
    items: &'a [T],
    input: &str,
) -> Option<&'a T> {
    match select_frontmatter_reference(items, input) {
        ReferenceSelection::Unique { index, .. } => Some(&items[index]),
        ReferenceSelection::NotFound | ReferenceSelection::Ambiguous { .. } => None,
    }
}

fn select_reference_by<T: ReferenceEntity>(
    items: &[T],
    input: &str,
    predicate: impl Fn(&T) -> bool,
    matcher: impl Fn(Uuid, Option<&str>, &str) -> Option<ReferenceMatch>,
) -> ReferenceSelection {
    let matches: Vec<(usize, ReferenceMatch)> = items
        .iter()
        .enumerate()
        .filter(|(_, item)| predicate(item))
        .filter_map(|(index, item)| {
            matcher(item.reference_id(), item.reference_alias(), input)
                .map(|matched_by| (index, matched_by))
        })
        .collect();

    let Some(&(_, matched_by)) = matches.first() else {
        return ReferenceSelection::NotFound;
    };

    if matches.len() == 1 {
        ReferenceSelection::Unique {
            index: matches[0].0,
            matched_by,
        }
    } else {
        ReferenceSelection::Ambiguous {
            indices: matches.into_iter().map(|(index, _)| index).collect(),
            matched_by,
        }
    }
}

/// Classify a UUID reference according to the workspace reference syntax.
///
/// A `#` sigil is required for both full UUIDs and prefixes of 4–32 contiguous
/// hex digits. Matching ignores ASCII case; bare UUID-shaped aliases do not match.
pub fn match_uuid_reference(id: Uuid, input: &str) -> Option<ReferenceMatch> {
    let input = input.trim();
    let input = match strip_urn_uuid(input) {
        Some(value) => urn_uuid_value(value)?,
        None => uuid_reference_value(input)?,
    };
    if let Ok(parsed) = Uuid::parse_str(input) {
        return (parsed == id).then_some(ReferenceMatch::FullUuid);
    }

    id.simple()
        .to_string()
        .starts_with(&input.to_ascii_lowercase())
        .then_some(ReferenceMatch::ShortUuid)
}

/// The `urn:uuid:` IRI scheme, matched ignoring ASCII case.
const URN_UUID: &str = "urn:uuid:";

/// Return what follows a `urn:uuid:` scheme, if `input` starts with one.
fn strip_urn_uuid(input: &str) -> Option<&str> {
    input
        .get(..URN_UUID.len())
        .filter(|scheme| scheme.eq_ignore_ascii_case(URN_UUID))
        .map(|_| &input[URN_UUID.len()..])
}

/// A `urn:uuid:` IRI names a full hyphenated UUID; it takes no prefixes.
fn urn_uuid_value(value: &str) -> Option<&str> {
    (value.len() == 36 && Uuid::parse_str(value).is_ok()).then_some(value)
}

/// Whether a command argument names a UUID: a UUID reference (`#`, or
/// `urn:uuid:` in any ASCII case, well-formed or not) or a complete bare UUID.
///
/// A caller that falls back to a name search when
/// [`select_argument_reference_where`] finds nothing must not search for such
/// an argument: a UUID that names nothing is not found, never a near match.
pub fn is_uuid_argument(input: &str) -> bool {
    let input = input.trim();
    is_uuid_reference_syntax(input) || Uuid::parse_str(input).is_ok()
}

/// Whether `input` is written as a UUID reference (`#` or `urn:uuid:`),
/// well-formed or not.
fn is_uuid_reference_syntax(input: &str) -> bool {
    input.starts_with('#') || strip_urn_uuid(input).is_some()
}

/// Reject a malformed `#` reference or a `urn:uuid:` IRI without a full UUID.
fn check_uuid_reference_syntax(input: &str) -> Result<(), ReferenceError> {
    if let Some(value) = strip_urn_uuid(input) {
        if urn_uuid_value(value).is_none() {
            return Err(ReferenceError::invalid_syntax(format!(
                "'{input}': a urn:uuid: reference takes a full UUID, not a prefix; \
                 use the quoted '#' form for a prefix"
            )));
        }
    } else if input.starts_with('#') && uuid_reference_value(input).is_none() {
        return Err(ReferenceError::invalid_syntax(
            "UUID reference requires # followed by a full UUID or at least four hex digits",
        ));
    }
    Ok(())
}

/// Return the value of a syntactically valid, sigil-marked UUID reference.
pub(crate) fn uuid_reference_value(input: &str) -> Option<&str> {
    let value = input.strip_prefix('#')?;
    ((value.len() == 36 && Uuid::parse_str(value).is_ok())
        || ((4..=32).contains(&value.len()) && value.bytes().all(|c| c.is_ascii_hexdigit())))
    .then_some(value)
}

/// Classify a reference against an entity UUID and optional alias.
///
/// The `#` sigil selects UUID matching, with no alias fallback. Bare references
/// match aliases only, even when UUID-shaped. Aliases are exact and ASCII
/// case-insensitive; names and titles are deliberately outside reference syntax.
pub fn match_entity_reference(
    id: Uuid,
    alias: Option<&str>,
    input: &str,
) -> Option<ReferenceMatch> {
    let input = input.trim();
    if is_uuid_reference_syntax(input) {
        return match_uuid_reference(id, input);
    }

    alias
        .filter(|candidate| candidate.eq_ignore_ascii_case(input))
        .map(|_| ReferenceMatch::Alias)
}

/// Match a charter parent or objective field using its frontmatter rules.
///
/// Unlike `.actions`, path and CLI references, these fields may name an entity
/// by its complete bare UUID (hyphenated or compact), as well as by alias or
/// `#` reference. Bare prefixes remain aliases, and titles are never matched.
fn match_frontmatter_reference(
    id: Uuid,
    alias: Option<&str>,
    input: &str,
) -> Option<ReferenceMatch> {
    let input = input.trim();
    if matches!(input.len(), 32 | 36) && Uuid::parse_str(input).ok() == Some(id) {
        return Some(ReferenceMatch::FullUuid);
    }
    match_entity_reference(id, alias, input)
}

/// Options controlling reference resolution behaviour.
#[derive(Debug, Clone, Copy)]
pub struct ReferenceOptions {
    /// When `true`, recognise `c:`, `p:`, and `a:` type prefixes.
    /// Disable if the input is known to be a plain alias or UUID.
    pub allow_prefixes: bool,
    /// How alias segments are compared. Currently only [`MatchMode::Exact`].
    pub match_mode: MatchMode,
}

impl Default for ReferenceOptions {
    fn default() -> Self {
        Self {
            allow_prefixes: true,
            match_mode: MatchMode::Exact,
        }
    }
}

/// Stable semantic classification for reference resolution failures.
#[non_exhaustive]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ReferenceErrorKind {
    /// The supplied reference contained no text.
    Empty,
    /// The supplied reference used malformed prefix or path syntax.
    InvalidSyntax,
    /// No entity matched the syntactically valid reference.
    NotFound,
    /// More than one entity matched the syntax-selected namespace.
    Ambiguous,
    /// A type-prefixed path resolved to a different entity type.
    TypeMismatch,
}

/// A typed reference failure with a stable kind and contextual diagnostic.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ReferenceError {
    kind: ReferenceErrorKind,
    message: String,
}

impl ReferenceError {
    fn with_kind(kind: ReferenceErrorKind, message: impl Into<String>) -> Self {
        Self {
            kind,
            message: message.into(),
        }
    }

    fn empty() -> Self {
        Self::with_kind(ReferenceErrorKind::Empty, "Reference cannot be empty")
    }

    fn invalid_syntax(message: impl Into<String>) -> Self {
        Self::with_kind(ReferenceErrorKind::InvalidSyntax, message)
    }

    fn not_found(message: impl Into<String>) -> Self {
        Self::with_kind(ReferenceErrorKind::NotFound, message)
    }

    fn ambiguous(message: impl Into<String>) -> Self {
        Self::with_kind(ReferenceErrorKind::Ambiguous, message)
    }

    fn type_mismatch(message: impl Into<String>) -> Self {
        Self::with_kind(ReferenceErrorKind::TypeMismatch, message)
    }

    /// Return the stable semantic category of this failure.
    pub const fn kind(&self) -> ReferenceErrorKind {
        self.kind
    }

    /// Whether more than one entity matched the syntax-selected namespace.
    pub const fn is_ambiguous(&self) -> bool {
        matches!(self.kind, ReferenceErrorKind::Ambiguous)
    }
}

impl fmt::Display for ReferenceError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.message)
    }
}

impl std::error::Error for ReferenceError {}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Prefix {
    Charter,
    Plan,
    Action,
}

#[derive(Debug, Clone, Copy)]
enum Scope<'a> {
    Charter(&'a Charter),
    Plan(&'a Charter, &'a Plan),
    Action(&'a Charter, &'a Action),
}

#[derive(Debug, Clone, Copy)]
enum ScopedCandidate<'a> {
    Charter(&'a Charter),
    Plan(&'a Plan),
    Action(&'a Action),
}

impl ReferenceEntity for ScopedCandidate<'_> {
    fn reference_id(&self) -> Uuid {
        match self {
            Self::Charter(charter) => charter.id,
            Self::Plan(plan) => plan.id,
            Self::Action(action) => action.id,
        }
    }

    fn reference_alias(&self) -> Option<&str> {
        match self {
            Self::Charter(charter) => charter.alias.as_deref(),
            Self::Plan(_) => None,
            Self::Action(action) => action.alias.as_deref(),
        }
    }
}

/// Additional candidates visible only while resolving a particular source (e.g. a template).
#[derive(Clone, Copy, Default)]
pub(crate) struct LocalActions<'a> {
    pub actions: &'a [Action],
    pub charter_id: Option<Uuid>,
}

impl<'a> LocalActions<'a> {
    fn in_charter(self, id: Uuid) -> impl Iterator<Item = &'a Action> {
        self.actions
            .iter()
            .filter(move |_| self.charter_id == Some(id))
    }
}

/// Resolve a reference string to a typed [`ReferenceTarget`] within `model`.
///
/// Accepts `#`-marked full UUIDs or prefixes of at least four hex digits, bare
/// aliases, and alias paths. UUID references cannot be path segments. Use
/// `options` to control type-prefix handling and match mode.
///
/// # Errors
///
/// Returns [`ReferenceError`] when the reference is empty, matches nothing,
/// matches ambiguously, or when a prefixed reference resolves to the wrong
/// target type.
///
/// # Examples
///
/// ```
/// use clearhead_core::{resolve_reference, ReferenceOptions, ReferenceTarget, DomainModel};
///
/// let model = DomainModel::new(); // empty model
/// let result = resolve_reference(&model, "nonexistent", &ReferenceOptions::default());
/// assert!(result.is_err());
/// ```
pub fn resolve_reference(
    model: &DomainModel,
    input: &str,
    options: &ReferenceOptions,
) -> Result<ReferenceTarget, ReferenceError> {
    resolve_reference_with_local_actions(model, input, options, LocalActions::default())
}

pub(crate) fn resolve_reference_with_local_actions(
    model: &DomainModel,
    input: &str,
    options: &ReferenceOptions,
    local: LocalActions<'_>,
) -> Result<ReferenceTarget, ReferenceError> {
    let trimmed = input.trim();
    if trimmed.is_empty() {
        return Err(ReferenceError::empty());
    }

    let (prefix, path) = parse_prefix(trimmed, options.allow_prefixes)?;
    let segments = split_segments(path)?;

    match prefix {
        Some(Prefix::Charter) => {
            if segments.len() == 1 {
                return resolve_charter_global(model, segments[0]);
            }
            let target = resolve_path(model, &segments, local)?;
            match target {
                ReferenceTarget::Charter(_) => Ok(target),
                _ => Err(ReferenceError::type_mismatch(
                    "Reference resolved to a non-charter target; use a charter alias or UUID",
                )),
            }
        }
        Some(Prefix::Plan) => {
            if segments.len() == 1 {
                return resolve_plan_global(model, segments[0]);
            }
            let target = resolve_path(model, &segments, local)?;
            match target {
                ReferenceTarget::Plan(_) => Ok(target),
                _ => Err(ReferenceError::type_mismatch(
                    "Reference resolved to a non-plan target; use a Plan UUID",
                )),
            }
        }
        Some(Prefix::Action) => {
            if segments.len() == 1 {
                return resolve_action_global(model, segments[0], local);
            }
            let target = resolve_path(model, &segments, local)?;
            match target {
                ReferenceTarget::Action(_) => Ok(target),
                _ => Err(ReferenceError::type_mismatch(
                    "Reference resolved to a non-action target; use an action alias or UUID",
                )),
            }
        }
        None => {
            if segments.len() == 1 {
                return resolve_unscoped_single(model, segments[0], local);
            }
            resolve_path(model, &segments, local)
        }
    }
}

/// Return a [`DomainModel`] containing only the specified charter and,
/// when `recursive` is `true`, all of its descendants.
///
/// Objectives are not included in the filtered result.
pub fn filter_model_for_charter(
    model: &DomainModel,
    charter_id: Uuid,
    recursive: bool,
) -> DomainModel {
    if !recursive {
        let charters = model
            .charters
            .iter()
            .filter(|c| c.id == charter_id)
            .cloned()
            .collect();
        return DomainModel {
            objectives: vec![],
            charters,
        };
    }

    let mut to_visit = vec![charter_id];
    let mut keep = std::collections::HashSet::new();

    while let Some(current) = to_visit.pop() {
        if !keep.insert(current) {
            continue;
        }
        if let Some(parent) = model.charters.iter().find(|c| c.id == current) {
            for child in model.charters.iter().filter(|c| {
                c.parent_in(&model.charters)
                    .is_some_and(|p| p.id == parent.id)
            }) {
                if !keep.contains(&child.id) {
                    to_visit.push(child.id);
                }
            }
        }
    }

    let charters = model
        .charters
        .iter()
        .filter(|c| keep.contains(&c.id))
        .cloned()
        .collect();

    DomainModel {
        objectives: vec![],
        charters,
    }
}

/// Return a [`DomainModel`] scoped to a single plan and its owning charter.
///
/// The returned charter contains only the matched plan; all other plans and
/// actions in that charter are excluded. Returns an empty model if the plan
/// is not found.
pub fn filter_model_for_plan(model: &DomainModel, plan_id: Uuid) -> DomainModel {
    for charter in &model.charters {
        if let Some(plan) = charter.plans.iter().find(|p| p.id == plan_id) {
            let mut charter_copy = charter.clone();
            charter_copy.plans = vec![plan.clone()];
            charter_copy.actions.clear();
            return DomainModel {
                objectives: vec![],
                charters: vec![charter_copy],
            };
        }
    }

    DomainModel {
        objectives: vec![],
        charters: vec![],
    }
}

/// Return a [`DomainModel`] scoped to a single action and its owning charter.
///
/// The returned charter contains only the matched action. If the action has
/// an associated plan that plan is also included; other plans are excluded.
/// Returns an empty model if the action is not found.
pub fn filter_model_for_action(model: &DomainModel, action_id: Uuid) -> DomainModel {
    for charter in &model.charters {
        if let Some(action) = charter.actions.iter().find(|a| a.id == action_id) {
            let mut charter_copy = charter.clone();
            charter_copy.actions = vec![action.clone()];
            if let Some(plan_id) = action.plan_id {
                charter_copy.plans.retain(|p| p.id == plan_id);
            } else {
                charter_copy.plans.clear();
            }
            return DomainModel {
                objectives: vec![],
                charters: vec![charter_copy],
            };
        }
    }

    DomainModel {
        objectives: vec![],
        charters: vec![],
    }
}

pub(crate) fn parse_prefix(
    input: &str,
    allow_prefixes: bool,
) -> Result<(Option<Prefix>, &str), ReferenceError> {
    if !allow_prefixes {
        return Ok((None, input));
    }

    let Some(head) = input.get(..2) else {
        return Ok((None, input));
    };

    let prefix = match head.to_ascii_lowercase().as_str() {
        "c:" => Some(Prefix::Charter),
        "p:" => Some(Prefix::Plan),
        "a:" => Some(Prefix::Action),
        _ => None,
    };

    if let Some(found) = prefix {
        let rest = input[2..].trim();
        if rest.is_empty() {
            return Err(ReferenceError::invalid_syntax(
                "Reference prefix provided without a value",
            ));
        }
        Ok((Some(found), rest))
    } else {
        Ok((None, input))
    }
}

fn split_segments(path: &str) -> Result<Vec<&str>, ReferenceError> {
    let segments: Vec<&str> = path.split('/').filter(|s| !s.is_empty()).collect();
    if segments.is_empty() {
        return Err(ReferenceError::invalid_syntax("Reference path is empty"));
    }
    for segment in &segments {
        if is_uuid_reference_syntax(segment) {
            if path.contains('/') {
                return Err(ReferenceError::invalid_syntax(
                    "A UUID reference must stand alone, not in a path",
                ));
            }
            check_uuid_reference_syntax(segment)?;
        }
    }
    Ok(segments)
}

fn resolve_unscoped_single(
    model: &DomainModel,
    segment: &str,
    local: LocalActions<'_>,
) -> Result<ReferenceTarget, ReferenceError> {
    let mut candidates: Vec<ScopedCandidate<'_>> = model
        .charters
        .iter()
        .map(ScopedCandidate::Charter)
        .collect();
    candidates.extend(
        model
            .charters
            .iter()
            .flat_map(|charter| &charter.plans)
            .map(ScopedCandidate::Plan),
    );
    candidates.extend(
        model
            .charters
            .iter()
            .flat_map(|charter| &charter.actions)
            .chain(local.actions)
            .map(ScopedCandidate::Action),
    );

    match select_reference(&candidates, segment) {
        ReferenceSelection::NotFound => Err(not_found_with_hint(
            format!("No entity matches reference '{segment}'"),
            &candidates,
            segment,
        )),
        ReferenceSelection::Unique { index, .. } => match candidates[index] {
            ScopedCandidate::Charter(charter) => Ok(ReferenceTarget::Charter(charter.id)),
            ScopedCandidate::Plan(plan) => Ok(ReferenceTarget::Plan(plan.id)),
            ScopedCandidate::Action(action) => Ok(ReferenceTarget::Action(action.id)),
        },
        ReferenceSelection::Ambiguous { .. } => Err(ReferenceError::ambiguous(format!(
            "Ambiguous reference '{}'; use a type prefix, path, or longer UUID prefix",
            segment
        ))),
    }
}

/// A not-found error, with the quoted `#` hint when `segment` is a bare UUID prefix.
fn not_found_with_hint<T: ReferenceEntity>(
    message: String,
    candidates: &[T],
    segment: &str,
) -> ReferenceError {
    match bare_uuid_hint(candidates, segment) {
        Some(hint) => ReferenceError::not_found(format!("{message}. {hint}")),
        None => ReferenceError::not_found(message),
    }
}

fn resolve_charter_global(
    model: &DomainModel,
    segment: &str,
) -> Result<ReferenceTarget, ReferenceError> {
    match select_reference(&model.charters, segment) {
        ReferenceSelection::NotFound => Err(not_found_with_hint(
            format!("No charter matches reference '{segment}'"),
            &model.charters,
            segment,
        )),
        ReferenceSelection::Unique { index, .. } => {
            Ok(ReferenceTarget::Charter(model.charters[index].id))
        }
        ReferenceSelection::Ambiguous { .. } => Err(ReferenceError::ambiguous(format!(
            "Ambiguous charter reference '{}'; use c:<alias> or c:<uuid>",
            segment
        ))),
    }
}

fn resolve_plan_global(
    model: &DomainModel,
    segment: &str,
) -> Result<ReferenceTarget, ReferenceError> {
    let candidates: Vec<&Plan> = model
        .charters
        .iter()
        .flat_map(|charter| &charter.plans)
        .collect();

    match select_reference(&candidates, segment) {
        ReferenceSelection::NotFound => Err(not_found_with_hint(
            format!("No plan matches reference '{segment}'"),
            &candidates,
            segment,
        )),
        ReferenceSelection::Unique { index, .. } => Ok(ReferenceTarget::Plan(candidates[index].id)),
        ReferenceSelection::Ambiguous { .. } => Err(ReferenceError::ambiguous(format!(
            "Ambiguous plan reference '{}'; use a longer UUID prefix",
            segment
        ))),
    }
}

fn resolve_action_global(
    model: &DomainModel,
    segment: &str,
    local: LocalActions<'_>,
) -> Result<ReferenceTarget, ReferenceError> {
    let candidates: Vec<&Action> = model
        .charters
        .iter()
        .flat_map(|charter| &charter.actions)
        .chain(local.actions)
        .collect();

    match select_reference(&candidates, segment) {
        ReferenceSelection::NotFound => Err(not_found_with_hint(
            format!("No action matches reference '{segment}'"),
            &candidates,
            segment,
        )),
        ReferenceSelection::Unique { index, .. } => {
            Ok(ReferenceTarget::Action(candidates[index].id))
        }
        ReferenceSelection::Ambiguous { .. } => Err(ReferenceError::ambiguous(format!(
            "Ambiguous action reference '{}'; use a path or longer UUID prefix",
            segment
        ))),
    }
}

fn resolve_path(
    model: &DomainModel,
    segments: &[&str],
    local: LocalActions<'_>,
) -> Result<ReferenceTarget, ReferenceError> {
    let first = segments
        .first()
        .ok_or_else(|| ReferenceError::invalid_syntax("Reference path is empty"))?;

    let mut scope =
        match select_reference_where(&model.charters, first, |charter| charter.is_root()) {
            ReferenceSelection::NotFound => {
                return Err(ReferenceError::not_found(format!(
                    "No charter matches root reference '{}'",
                    first
                )));
            }
            ReferenceSelection::Unique { index, .. } => Scope::Charter(&model.charters[index]),
            ReferenceSelection::Ambiguous { .. } => {
                return Err(ReferenceError::ambiguous(format!(
                    "Ambiguous root charter reference '{}'; use c:<alias> or c:<uuid>",
                    first
                )));
            }
        };

    for segment in &segments[1..] {
        scope = match scope {
            Scope::Charter(charter) => {
                let mut candidates: Vec<ScopedCandidate<'_>> = model
                    .charters
                    .iter()
                    .filter(|candidate| {
                        candidate
                            .parent_in(&model.charters)
                            .is_some_and(|p| p.id == charter.id)
                    })
                    .map(ScopedCandidate::Charter)
                    .collect();
                candidates.extend(charter.plans.iter().map(ScopedCandidate::Plan));
                candidates.extend(
                    charter
                        .actions
                        .iter()
                        .chain(local.in_charter(charter.id))
                        .filter(|action| action.parent_id.is_none())
                        .map(ScopedCandidate::Action),
                );

                match select_reference(&candidates, segment) {
                    ReferenceSelection::NotFound => {
                        return Err(ReferenceError::not_found(format!(
                            "No match for '{}' under charter '{}'",
                            segment, charter.title
                        )));
                    }
                    ReferenceSelection::Unique { index, .. } => match candidates[index] {
                        ScopedCandidate::Charter(child) => Scope::Charter(child),
                        ScopedCandidate::Plan(plan) => Scope::Plan(charter, plan),
                        ScopedCandidate::Action(action) => Scope::Action(charter, action),
                    },
                    ReferenceSelection::Ambiguous { .. } => {
                        return Err(ReferenceError::ambiguous(format!(
                            "Ambiguous reference '{}' under charter '{}'; use a type prefix or UUID",
                            segment, charter.title
                        )));
                    }
                }
            }
            Scope::Plan(charter, plan) => {
                let candidates: Vec<&Action> = charter
                    .actions
                    .iter()
                    .filter(|action| action.plan_id == Some(plan.id))
                    .collect();
                match select_reference(&candidates, segment) {
                    ReferenceSelection::NotFound => {
                        return Err(ReferenceError::not_found(format!(
                            "No match for '{}' under plan '{}'",
                            segment, plan.name
                        )));
                    }
                    ReferenceSelection::Unique { index, .. } => {
                        Scope::Action(charter, candidates[index])
                    }
                    ReferenceSelection::Ambiguous { .. } => {
                        return Err(ReferenceError::ambiguous(format!(
                            "Ambiguous reference '{}' under plan '{}'; use a longer path or UUID",
                            segment, plan.name
                        )));
                    }
                }
            }
            Scope::Action(charter, action) => {
                let candidates: Vec<&Action> = charter
                    .actions
                    .iter()
                    .chain(local.in_charter(charter.id))
                    .filter(|candidate| candidate.parent_id == Some(action.id))
                    .collect();
                match select_reference(&candidates, segment) {
                    ReferenceSelection::NotFound => {
                        return Err(ReferenceError::not_found(format!(
                            "No action matches '{}' under action '{}'",
                            segment, action.name
                        )));
                    }
                    ReferenceSelection::Unique { index, .. } => {
                        Scope::Action(charter, candidates[index])
                    }
                    ReferenceSelection::Ambiguous { .. } => {
                        return Err(ReferenceError::ambiguous(format!(
                            "Ambiguous action reference '{}' under action '{}'; use a UUID",
                            segment, action.name
                        )));
                    }
                }
            }
        };
    }

    match scope {
        Scope::Charter(charter) => Ok(ReferenceTarget::Charter(charter.id)),
        Scope::Plan(_, plan) => Ok(ReferenceTarget::Plan(plan.id)),
        Scope::Action(_, action) => Ok(ReferenceTarget::Action(action.id)),
    }
}

/// Resolve a reference across multiple workspaces, returning the first match.
///
/// `workspaces` should be ordered primary-first; the caller controls
/// precedence. Returns the matching workspace name alongside the target.
/// Invalid syntax and ambiguity stop resolution immediately. A type mismatch
/// is returned only if no later workspace resolves the same reference.
pub fn resolve_reference_in_workspaces(
    workspaces: &[(&str, &DomainModel)],
    input: &str,
    options: &ReferenceOptions,
) -> Result<(String, ReferenceTarget), ReferenceError> {
    let trimmed = input.trim();
    if trimmed.is_empty() {
        return Err(ReferenceError::empty());
    }
    let (_, path) = parse_prefix(trimmed, options.allow_prefixes)?;
    split_segments(path)?;

    let mut type_mismatch = None;
    for (name, model) in workspaces {
        match resolve_reference(model, trimmed, options) {
            Ok(target) => return Ok((name.to_string(), target)),
            Err(error) => match error.kind() {
                ReferenceErrorKind::Empty | ReferenceErrorKind::InvalidSyntax => return Err(error),
                ReferenceErrorKind::Ambiguous => return Err(error),
                ReferenceErrorKind::TypeMismatch => {
                    type_mismatch.get_or_insert(error);
                }
                ReferenceErrorKind::NotFound => {}
            },
        }
    }
    if let Some(error) = type_mismatch {
        return Err(error);
    }
    Err(ReferenceError::not_found(format!(
        "No match for '{}' in any workspace",
        trimmed
    )))
}

/// Whether a command argument is written as an alias path: a `/` between
/// segments, as in `work/task`. A leading or trailing `/` alone is not a path.
pub fn is_argument_path(input: &str) -> bool {
    input.trim().trim_matches('/').contains('/')
}

/// Resolve a command argument written as an alias path, such as `work/task`.
///
/// Returns `Ok(None)` for an argument that is not a path (no `/` between
/// segments), which [`select_argument_reference_where`] reads, and for a path
/// that matches nothing, so a caller may still run a search that is not
/// reference resolution. A path is resolved by
/// [`resolve_reference_in_workspaces`], through the charter hierarchy;
/// ambiguity and malformed syntax are errors. Map the target to its
/// `urn:uuid:` form to select it among a command's candidates.
pub fn resolve_argument_path(
    workspaces: &[(&str, &DomainModel)],
    input: &str,
) -> Result<Option<ReferenceTarget>, ReferenceError> {
    if !is_argument_path(input) {
        return Ok(None);
    }
    match resolve_reference_in_workspaces(workspaces, input, &ReferenceOptions::default()) {
        Ok((_, target)) => Ok(Some(target)),
        Err(error) if error.kind() == ReferenceErrorKind::NotFound => Ok(None),
        Err(error) => Err(error),
    }
}

#[cfg(test)]
mod tests;
